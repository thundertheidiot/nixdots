# shared builder for the uevr entries
{ pkgs, lib }:
let
  inherit (lib) getExe;
  inherit (builtins) toJSON concatMap;

  winelib = pkgs.winepkgs.lib;

  profile = "drive_c/users/steamuser/AppData/Roaming/UnrealVRMod/SHProto-Win64-Shipping";

  sh2uevr = pkgs.fetchzip {
    url = "https://github.com/jbusfield/SH2_UEVR/releases/download/v1.0.2/SHProto-Win64-Shipping.zip";
    stripRoot = false;
    hash = "sha256-C6Vo0+ZR9LIKTZKp9MxhHj/nbAiJBQO6T7hOS8liMgo=";
  };

  injectorConfig = pkgs.writeText "UEVRInjector.dll.config" ''
    <?xml version="1.0" encoding="utf-8"?>
    <configuration>
      <configSections>
        <sectionGroup name="userSettings" type="System.Configuration.UserSettingsGroup, System.Configuration.ConfigurationManager, Version=6.0.0.0, Culture=neutral, PublicKeyToken=cc7b13ffcd2ddd51">
          <section name="UEVR.MainWindowSettings" type="System.Configuration.ClientSettingsSection, System.Configuration.ConfigurationManager, Version=6.0.0.0, Culture=neutral, PublicKeyToken=cc7b13ffcd2ddd51" allowExeDefinition="MachineToLocalUser" requirePermission="false" />
        </sectionGroup>
      </configSections>
      <userSettings>
        <UEVR.MainWindowSettings>
          <setting name="OpenVRRadio" serializeAs="String">
            <value>False</value>
          </setting>
          <setting name="OpenXRRadio" serializeAs="String">
            <value>True</value>
          </setting>
          <setting name="NullifyVRPluginsCheckbox" serializeAs="String">
            <value>True</value>
          </setting>
          <setting name="FocusGameOnInjection" serializeAs="String">
            <value>True</value>
          </setting>
          <setting name="IgnoreFutureVDWarnings" serializeAs="String">
            <value>False</value>
          </setting>
        </UEVR.MainWindowSettings>
      </userSettings>
    </configuration>
  '';

  uevr_afw =
    let
      src = pkgs.fetchzip {
        url = "https://github.com/PureDark/UEVR/releases/download/UEVR_AFW_v1.0-beta.6/UEVR-nightly_AFW_v1.0-beta.6.zip";
        hash = "sha256-tQOvgkmRSafEPEeBtvlm9RrLShnJddLTwpax6+kCJvI=";
        stripRoot = false;
      };
    in
    # auto inject uses the runtime selected here, every setting must be present
    pkgs.runCommand "uevr-afw" { nativeBuildInputs = [ pkgs.perl ]; } ''
      cp -r --no-preserve=mode ${src} $out
      cp ${injectorConfig} $out/UEVRInjector.dll.config

      # two threads hooking the same page race and leave it non executable, freezing the game
      # trap_threads: PAGE_READWRITE -> PAGE_EXECUTE_READWRITE, fixed upstream with a lock
      perl -0777 -pi -e '
        $n = s/(\xbb\x40\x00\x00\x00\x41\xbe)\x04(\x00\x00\x00)/$1\x40$2/g;
        die "safetyhook pattern: $n matches" unless $n == 1;
      ' $out/UEVRBackend.dll
    '';

  cvars = ''
    r.Shadow.CachePreshadow 1
    r.Shadow.CacheWholeSceneShadows 1

    # pacing
    r.VSync 0

    # resolution
    r.AntiAliasingMethod 2
    r.TemporalAA.Upsampling 1
    r.ScreenPercentage 67

    # fog, stays on
    r.Fog 1
    r.VolumetricFog 1
    r.VolumetricFog.GridPixelSize 16
    r.VolumetricFog.GridSizeZ 64

    # lumen
    r.Lumen.ScreenProbeGather.DownsampleFactor 32
    r.Lumen.Reflections.DownsampleFactor 2
    r.Lumen.TraceMeshSDFs.Allow 0
    r.Lumen.TranslucencyReflections.FrontLayer.Allow 0

    # shadows, sg.ShadowQuality would also lower the fog
    r.Shadow.Virtual.Enable 0
    r.Shadow.MaxResolution 1024
    r.Shadow.MaxCSMResolution 1024
    r.Shadow.RadiusThreshold 0.04
    r.ContactShadows 0

    # models, roads vanish below 0.65 view distance
    r.ViewDistanceScale 0.75
    r.StaticMeshLODDistanceScale 1.5
    r.SkeletalMeshLODBias 1
    r.Nanite.MaxPixelsPerEdge 2
    foliage.DensityScale 0.5
    foliage.LODDistanceScale 0.75

    # post processing
    r.MotionBlurQuality 0
    r.DepthOfFieldQuality 0
    r.SceneColorFringeQuality 0
    r.LensFlareQuality 0
    r.FilmGrain 0
  '';

  # the game resets cvars on load, so user_script.txt isn't enough
  cvarScript =
    text:
    pkgs.writeText "cvars.lua" ''
      local cvars = {}
      for line in ([[
      ${text}
      ]]):gmatch("[^\r\n]+") do
        local name, value = line:match("^%s*([%w%.]+) ([%d%.]+)%s*$")
        if name then cvars[name] = { value = tonumber(value), text = value } end
      end

      local elapsed = 0
      uevr.sdk.callbacks.on_pre_engine_tick(function(_, delta)
        elapsed = elapsed + delta
        if elapsed < 1 then return end
        elapsed = 0

        for name, c in pairs(cvars) do
          c.var = c.var or uevr.api:get_console_manager():find_variable(name)
          if c.var and math.abs(c.var:get_float() - c.value) > 0.001 then
            uevr.api:execute_command(name .. " " .. c.text)
            c.sets = (c.sets or 0) + 1
            if c.sets < 4 then print("[cvars] " .. name .. " -> " .. c.text) end
          end
        end
      end)
    '';

  # raw inputs, controls.lua gives them meaning
  viveBindings =
    let
      bind = action: path: { inherit action path; };
    in
    pkgs.writeText "vive_controller.json" (toJSON {
      bindings =
        concatMap
          (
            hand:
            map ({ action, path }: bind action "/user/hand/${hand}/${path}") [
              (bind "pose" "input/aim/pose")
              (bind "grippose" "input/grip/pose")
              (bind "trigger" "input/trigger")
              (bind "grip" "input/squeeze")
              (bind "touchpad" "input/trackpad")
              (bind "joystickclick" "input/trackpad/click")
              (bind "haptic" "output/haptic")
            ]
          )
          [
            "left"
            "right"
          ]
        ++ [
          (bind "systembutton" "/user/hand/left/input/menu/click")
          (bind "abuttonright" "/user/hand/right/input/menu/click")
        ];
      vector2_associations = [ ];
    });

  controls = pkgs.writeText "controls.lua" ''
    local utils = require("libs/uevr_utils")
    local ui = require("libs/ui")

    local DOUBLE_CLICK, PULSE = 0.4, 0.15
    local EDGE, EDGE_RELEASE = 20000, 14000
    local left, right, turn, lastUp, sprintUntil = nil, nil, 0, -1, -1

    local function direction(x, y)
      if math.abs(x) > math.abs(y) then return x > 0 and "right" or "left" end
      return y > 0 and "up" or "down"
    end

    -- runs before the mod, which dodges on touching the bottom of the right pad
    utils.registerOnPreInputGetStateCallback(function(_, index, state)
      if index ~= 0 or not uevr.params.vr.is_using_controllers() then return end

      local pad, now = state.Gamepad, os.clock()
      local leftClick = utils.isButtonPressed(state, XINPUT_GAMEPAD_LEFT_THUMB)
      local rightClick = utils.isButtonPressed(state, XINPUT_GAMEPAD_RIGHT_THUMB)
      local grip = utils.isButtonPressed(state, XINPUT_GAMEPAD_LEFT_SHOULDER)
      utils.unpressButton(state, XINPUT_GAMEPAD_LEFT_THUMB)
      utils.unpressButton(state, XINPUT_GAMEPAD_RIGHT_THUMB)

      -- directions latch so a sliding thumb doesn't change them
      if not rightClick then
        right = nil
      elseif not right then
        right = direction(pad.sThumbRX, pad.sThumbRY)
      end

      -- snap turn on touching the edge, once until the thumb leaves it
      local rx, ry = pad.sThumbRX, pad.sThumbRY
      if turn * rx < EDGE_RELEASE then turn = 0 end
      if turn == 0 and not rightClick and math.abs(rx) > EDGE and math.abs(rx) > math.abs(ry) then
        turn = rx > 0 and 1 or -1
      end

      -- touch still works as a stick in menus
      if rightClick or not ui.isRemapDisabled() then
        pad.sThumbRX = turn * 32767
        pad.sThumbRY = 0
      end

      if right == "down" then utils.pressButton(state, XINPUT_GAMEPAD_B) end
      if right == "up" then utils.pressButton(state, XINPUT_GAMEPAD_X) end

      if not leftClick then
        left = nil
      elseif not left then
        left = direction(pad.sThumbLX, pad.sThumbLY)
        if grip then
          left = "dpad_" .. left
        elseif left == "up" then
          if now - lastUp < DOUBLE_CLICK then
            sprintUntil = now + PULSE
            lastUp = -1
          else
            lastUp = now
          end
        end
      end

      if left and left ~= "up" then
        pad.sThumbLX = 0
        pad.sThumbLY = 0
      end

      if left == "dpad_up" then utils.pressButton(state, XINPUT_GAMEPAD_DPAD_UP) end
      if left == "dpad_down" then utils.pressButton(state, XINPUT_GAMEPAD_DPAD_DOWN) end
      if left == "left" or left == "dpad_left" then utils.pressButton(state, XINPUT_GAMEPAD_DPAD_LEFT) end
      if left == "right" or left == "dpad_right" then utils.pressButton(state, XINPUT_GAMEPAD_DPAD_RIGHT) end
      if left == "down" then utils.pressButton(state, XINPUT_GAMEPAD_Y) end

      if now < sprintUntil then utils.pressButton(state, XINPUT_GAMEPAD_LEFT_THUMB) end
    end, 100)
  '';

  modConfig = pkgs.writeText "sh2_config.json" (toJSON {
    use_snap_turn = true;
    snap_turn_angle = 30;
    interaction_control_mode = 2;
    interaction_sprint_mode = 2;
  });

  protonCachy = pkgs.winepkgs.protonGE."11-5-x86_64".override rec {
    pname = "proton-cachyos";
    version = "11.0-20261015-slr";
    src = pkgs.fetchzip {
      url = "https://github.com/CachyOS/proton-cachyos/releases/download/cachyos-${version}/proton-cachyos-${version}-x86_64_v3.tar.xz";
      hash = "sha256-USZ7wVV069xmGJdtyg6b/pdv7qqLkUkSZEyHiiVIs1o=";
    };
  };

  # steam fills this in normally, wineopenxr refuses to start without it
  vrRegistry."HKCU\\Software\\Wine\\VR" = {
    state = 1;
    openxr_vulkan_instance_extensions = "VK_KHR_external_memory_capabilities VK_KHR_get_physical_device_properties2 VK_KHR_external_semaphore_capabilities VK_KHR_external_fence_capabilities";
    openxr_vulkan_device_extensions = "VK_KHR_external_memory VK_KHR_external_semaphore VK_KHR_dedicated_allocation VK_KHR_get_memory_requirements2 VK_KHR_external_memory_fd VK_KHR_external_semaphore_fd";
    openxr_vulkan_device_vid = 4098; # 0x1002
    openxr_vulkan_device_pid = 30032; # 0x7550
  };
in
{
  name,
  proton ? protonCachy,
  extraCvars ? "",
  renderingMethod,
  resolutionScale ? "0.8",
  extraSteps ? [ ],
  registry ? { },
  gameEnv ? "",
}:
winelib.protonApp {
  inherit name proton;
  registry = vrRegistry // registry;

  steps = [
    (winelib.winetricks "dotnetdesktop6")
    (pkgs.writeShellScript "installuevrprofile" ''
      mkdir -p "$WINEPREFIX/${profile}"
      cp -r --no-preserve=mode ${sh2uevr}/* "$WINEPREFIX/${profile}/"
      install -m644 ${cvarScript (cvars + extraCvars)} "$WINEPREFIX/${profile}/scripts/cvars.lua"
      install -m644 ${controls} "$WINEPREFIX/${profile}/scripts/controls.lua"
      install -m644 ${viveBindings} "$WINEPREFIX/${profile}/_interaction_profiles_htc_vive_controller.json"
    '')
  ]
  ++ extraSteps;

  writable = [ "${profile}/config.txt" ];

  # uevr rewrites config.txt
  extraSetup = ''
    export UMU_NO_PROTON=1
    # would download the dll on every launch
    export PROTON_FSR4_UPGRADE=0

    sed -i \
      -e 's/^OpenXR_ResolutionScale=[0-9.]*/OpenXR_ResolutionScale=${resolutionScale}/' \
      -e 's/^VR_RenderingMethod=[0-9]*/VR_RenderingMethod=${toString renderingMethod}/' \
      -e 's/^VR_GhostingFix=[a-z]*/VR_GhostingFix=true/' \
      -e 's/^FrameworkConfig_MenuKey=[0-9]*/FrameworkConfig_MenuKey=123/' \
      -e 's/^FrameworkConfig_EnableL3R3Toggle=[a-z]*/FrameworkConfig_EnableL3R3Toggle=false/' \
      "$WINEPREFIX/${profile}/config.txt"

    modconfig="$WINEPREFIX/${profile}/data/sh2_config.json"
    merged="$(${getExe pkgs.jq} -s '.[0] * .[1]' "$modconfig" ${modConfig})"
    rm -f "$modconfig"
    printf '%s\n' "$merged" > "$modconfig"
  '';

  wrapper = "vrhelper game";

  # set up ts
  # https://www.nexusmods.com/silenthill2/mods/42
  command = pkgs.writeShellScript "run" ''
    ${gameEnv} "${proton}/proton" runinprefix "/mnt/1tb_nvme/games/Silent Hill 2/SHProto.exe" &
    sleep 20
    "${proton}/proton" runinprefix "${uevr_afw}/UEVRInjector.exe" --attach=SHProto-Win64-Shipping.exe
  '';
}
