{ ... }:
{
  # steps of .tangled/workflows
  config.perSystem =
    { config, pkgs, ... }:
    let
      inherit (pkgs) writeShellApplication;

      runtimeEnv.UPDATE_DIR = "/workspace/update";

      mkOpenPr =
        {
          name,
          branch,
          title,
        }:
        writeShellApplication {
          inherit name;
          runtimeInputs = [ pkgs.jq ];
          runtimeEnv = runtimeEnv // {
            TANGLED_INTERACTIVE = "never";
          };
          text = ''
            branch="${branch}"
            title="${title}"

            if git diff --quiet -- pkgs/ flake.lock; then
              echo "nothing to update"
              exit 0
            fi

            TANGLED_PASSWORD="$TANGLED_APP_PASSWORD" tangled auth login thunder.meowcloud.net
            tangled auth setup-git

            git switch -C "$branch"
            git add pkgs/ flake.lock
            git -c user.name=spindle -c user.email=spindle@meowcloud.net commit -m "$title"
            git push --force "$TANGLED_REPO_URL" "HEAD:refs/heads/$branch"

            if pull=$(tangled pull view --no-patch --template json); then
              uri=$(jq -er .uri <<< "$pull")
              tangled pull resubmit "$uri" --head HEAD
              # edit fails if nothing changes
              if [[ $(jq -r .value.body.text <<< "$pull") != "$(< "$UPDATE_DIR/body.md")" ]]; then
                tangled pull edit "$uri" --body - < "$UPDATE_DIR/body.md"
              fi
            else
              tangled pull create --from "$branch" --to "$TANGLED_REPO_DEFAULT_BRANCH" \
                --title "$title" --body - < "$UPDATE_DIR/body.md"
            fi
          '';
        };
    in
    {
      packages.ci-update-packages = writeShellApplication {
        name = "ci-update-packages";
        inherit runtimeEnv;
        runtimeInputs = [
          pkgs.diffutils
          pkgs.jq
          pkgs.nix-update
        ];
        text = ''
          body="$UPDATE_DIR/body.md"
          before="$UPDATE_DIR/before.patch"
          failed="$UPDATE_DIR/failed"
          mkdir -p "$UPDATE_DIR"
          : > "$failed"
          printf 'Automated updates. Each changed package was built successfully.\n\n' > "$body"

          policies=$(nix eval --json .#packageUpdates)

          version() {
            nix eval --raw ".#packages.x86_64-linux.$1" --apply 'p: p.version or "local"'
          }

          update() {
            local updater args
            if jq -e --arg p "$1" '.[$p].script' <<< "$policies" > /dev/null; then
              updater=$(nix build --no-link --print-out-paths ".#packages.x86_64-linux.$1.autoUpdate.script") || return
              env UPDATE_NIX_ATTR_PATH="$1" "$updater"/bin/*
            else
              mapfile -t args < <(jq -r --arg p "$1" '.[$p].args[]' <<< "$policies")
              nix-update --flake --use-github-releases "$1" "''${args[@]}"
            fi
          }

          # errexit is off in here
          try() {
            local old new attempt
            old=$(version "$1") || return
            for attempt in 1 2 3; do
              update "$1" && break
              [[ $attempt == 3 ]] && return 1
              sleep 10
            done

            git diff --binary -- pkgs/ | cmp -s - "$before" && return 0
            build ".#$1" || return
            new=$(version "$1") || return
            if [[ $old == "$new" ]]; then
              echo "- $1: updated sources/dependencies" >> "$body"
            else
              echo "- $1: $old -> $new" >> "$body"
            fi
          }

          for package in $(jq -r 'to_entries[] | select(.value.skip == null) | .key' <<< "$policies"); do
            echo "== $package"
            git diff --binary -- pkgs/ > "$before"
            if ! try "$package"; then
              echo "$package failed, dropping its changes"
              git checkout -- pkgs/
              [[ ! -s $before ]] || git apply "$before"
              echo "- $package" >> "$failed"
            fi
          done

          if [[ -s $failed ]]; then
            printf '\nFailed to update, left unchanged:\n' >> "$body"
            cat "$failed" >> "$body"
          fi
        '';
      };

      packages.ci-update-flake = writeShellApplication {
        name = "ci-update-flake";
        inherit runtimeEnv;
        runtimeInputs = [
          config.packages.flake-diff
          pkgs.just
        ];
        text = ''
          body="$UPDATE_DIR/body.md"
          cp flake.lock "$UPDATE_DIR/old.lock"

          # errexit is off in here
          try() {
            local host
            nix flake update || return
            git diff --quiet -- flake.lock && return 0

            host-store just prefetch || return
            for host in server2 vps framework; do
              echo "== $host"
              build-host "$host" || return
            done
            printf '\nAll flake inputs updated, the server2, vps and framework builds passed.\n' >> "$body"
          }

          if ! try; then
            echo "flake.lock update failed, dropping it"
            git checkout -- flake.lock
            echo "- flake.lock" >> "$UPDATE_DIR/failed"
            printf '\nThe full flake.lock update failed and was left out.\n' >> "$body"
          fi

          if ! git diff --quiet -- flake.lock; then
            echo >> "$body"
            flake-diff "$UPDATE_DIR/old.lock" flake.lock >> "$body"
          fi

          # cached before the merge, comin starts building right after it
          if ! push-host vps; then
            echo "- vps cachix push" >> "$UPDATE_DIR/failed"
          fi
          cat "$body"
        '';
      };

      packages.ci-open-update-pr = mkOpenPr {
        name = "ci-open-update-pr";
        branch = "updates/scheduled";
        title = "chore(deps): update flake.lock and packages";
      };

      packages.ci-report-failed = writeShellApplication {
        name = "ci-report-failed";
        inherit runtimeEnv;
        text = ''
          if [[ -s $UPDATE_DIR/failed ]]; then
            cat "$UPDATE_DIR/failed"
            exit 1
          fi
        '';
      };

      packages.ci-update-inputs = writeShellApplication {
        name = "ci-update-inputs";
        inherit runtimeEnv;
        runtimeInputs = [ config.packages.flake-diff ];
        text = ''
          read -r -a inputs <<< "''${TANGLED_INPUT_INPUTS:-}"
          read -r -a packages <<< "''${TANGLED_INPUT_PACKAGES:-}"
          if (( ''${#inputs[@]} == 0 || ''${#packages[@]} == 0 )); then
            echo "set inputs and packages, both space separated"
            exit 1
          fi

          mkdir -p "$UPDATE_DIR"
          cp flake.lock "$UPDATE_DIR/old.lock"
          nix flake update "''${inputs[@]}"

          for package in "''${packages[@]}"; do
            echo "== $package"
            build ".#$package"
          done

          {
            printf 'Flake inputs updated by the manual workflow. Built: %s\n\n' "''${packages[*]}"
            flake-diff "$UPDATE_DIR/old.lock" flake.lock
          } > "$UPDATE_DIR/body.md"
          cat "$UPDATE_DIR/body.md"
        '';
      };

      packages.ci-open-inputs-pr = mkOpenPr {
        name = "ci-open-inputs-pr";
        branch = "updates/inputs/\${TANGLED_INPUT_INPUTS// /-}";
        title = "chore(deps): update $TANGLED_INPUT_INPUTS";
      };
    };
}
