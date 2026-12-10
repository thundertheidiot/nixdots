{
  config,
  lib,
  mlib,
  ...
}:
let
  cfg = config.meow.keyboard;
  inherit (mlib) mkOpt mkEnOpt;
  inherit (lib) mkIf;

  inherit (lib.types) listOf path str;
in
{
  options = {
    meow.keyboard = {
      enable = mkEnOpt "Enable keyboard configuration through kanata";
      devices = mkOpt (listOf str) [ ] {
        example = lib.options.literalExpression ''[ "/dev/input/by-id/usb-YMDK_YD60MQ-if01-event-kbd" ]'';
        description = "Devices to apply kanata to";
      };
    };
  };

  config = mkIf cfg.enable {
    services.xserver.xkb = {
      layout = "us,fi";
      variant = "colemak_dh_ortho,";
      options = "grp:win_space_toggle";
    };
    console.useXkbConfig = true;
    console.earlySetup = true;

    meow.workstation.niriKeyboardXkb = ''
      variant "colemak_dh_ortho"
    '';

    meow.home.modules = [
      {
        xdg.configFile."emacs/ewm/post/keyboard.el".text = ''
          (setf (alist-get 'keyboard ewm-input-config)
          	(cons :xkb-variants (cons "colemak_dh_ortho" (alist-get 'keyboard ewm-input-config))))
          (setopt ewm-input-config ewm-input-config)
        '';
      }
    ];

    services.kanata = {
      enable = true;

      keyboards.meow = {
        devices = cfg.devices;

        config = ''
          (defsrc
            esc
            grv  1    2    3    4    5    6    7    8    9    0    -     =    bspc
            tab  q    w    e    r    t    y    u    i    o    p    [     ]    ret
            caps a    s    d    f    g    h    j    k    l    ;    '     \
            lsft 102d z    x    c    v    b    n    m    ,    .    /     rsft
            lctl lmet lalt           spc            ralt rctl up
                                                              left down rght
          )

          (defalias
            base (layer-switch base)
            nrm (layer-switch normal)
            raise (layer-while-held raise))

          (defalias
            ;; caps word, both shifts toggle it like the sofle
            cw (caps-word-custom-toggle
                 5000
                 (a b c d e f g h i j k l m n o p q r s t u v w x y z - ; ')
                 (1 2 3 4 5 6 7 8 9 0 bspc del lsft rsft))
            lsc (switch ((or (input real rsft) (input real k))) @cw break () lsft break)
            rsc (switch ((or (input real lsft) (input real d))) @cw break () rsft break)
            esc (tap-hold-release 150 150 esc lmet)
            spc (tap-hold-release 150 150 spc (layer-while-held numpad))

            z (tap-hold-release 150 150 z (layer-while-held symbol))
            / (tap-hold-release 150 150 / (layer-while-held symbol))

            ;; ctrl+alt+a/o/w -> ä/ö/å via altgr on colemak
            aa (switch ((and (or lctl rctl) (or lalt ralt))) (unmod (lctl rctl lalt) ralt w) break () w break)
            ae (switch ((and (or lctl rctl) (or lalt ralt))) (unmod (lctl rctl lalt) ralt q) break () a break)
            oe (switch ((and (or lctl rctl) (or lalt ralt))) (unmod (lctl rctl lalt) ralt p) break () ; break)

            ;; home row mods
            a (tap-hold-release 150 150 @ae lmet)
            s (tap-hold-release 150 150 s lalt)
            d (tap-hold-release 150 150 d @lsc)
            f (tap-hold-release 150 150 f lctl)

            j (tap-hold-release 150 150 j lctl)
            k (tap-hold-release 150 150 k @rsc)
            l (tap-hold-release 150 150 l lalt)
            ; (tap-hold-release 150 150 @oe rmet))

          (defalias
            < S-,
            > S-.
            | S-\
            ^ S-6
            { S-[
            } S-]
            $ S-4
            unds S--
            ! S-1
            * S-8
            & S-7
            # S-3
            lp S-9
            rp S-0
            dqu S-'
            ~ S-grv
            + S-=
            % S-5
            @ S-2
            : S-;
            )

          (deflayer base
            esc
            grv  1    2    3    4    5    6    7    8    9    0    -     =    bspc
            tab  q    @aa  e    r    t    y    u    i    o    p    [     ]    ret
            @esc @a   @s   @d   @f   g    h    @j   @k   @l   @;   '     \
            @lsc 102d @z    x    c   v    b    n    m    ,    .    @/     @rsc
            lctl lmet lalt           @spc           @raise @base up
                                                              left down rght
          )

          (deflayer normal
            esc
            grv  1    2    3    4    5    6    7    8    9    0    -     =    bspc
            tab  q    w    e    r    t    y    u    i    o    p    [     ]    ret
            @esc a    s    d    f    g    h    j    k    l    ;    '     \
            lsft 102d z    x    c    v    b    n    m    ,    .    /     rsft
            lctl lmet lalt           spc            @raise    @base up
                                                              left down rght
          )

          (deflayer numpad
            _
            _    _    _    _    _    _    _    _    _    _    _    _     _     _
            _    _    _    _    _    _    _    7    8    9    _    _     _     _
            _    lmet lalt lsft lctl _    _    4    5    6    _    _     _
            _    spc  .    ,    _    _    _    0    1    2    3    _     _
            _    _    _              _              0    _    _
                                                              _    _    _
          )

          (deflayer symbol
            _
            _    _    _    _    _    _    _    _    _    _    _    _     _     _
            _    grv  @<   @>   -    @|   @^   @{   @}   @$   @unds _     _     _
            _    @!   @*   @/   =    @&   @#   @lp  @rp  ;    @dqu _     _
            _    _    @~   @+   [    ]    @%   @@   @:   ,    .    '    _
            _    _    _              _              _    _    _
                                                              _    _    _
          )

          (deflayer raise
            XX
            XX   XX   XX   XX   XX   XX   XX   XX   XX   XX   XX   XX    XX    XX
            XX   XX   XX   XX   XX   XX   XX   XX   XX   XX   pp   XX    XX    XX
            XX   XX   prnt XX   XX   @nrm XX   XX   XX   XX   XX   XX    XX
            XX   XX   XX   XX   XX   XX   XX   XX   XX   XX   XX   XX    XX
            XX   XX   XX             XX             XX   XX   XX
                                                              XX   XX   XX
          )

        '';
      };
    };
  };
}
