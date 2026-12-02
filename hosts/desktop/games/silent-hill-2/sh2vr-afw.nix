{ pkgs, lib, ... }:
let
  mkSh2vr = import ./common.nix { inherit pkgs lib; };
in
{
  config.environment.systemPackages = [
    # afw needs dlss, optiscaler fakes it on amd
    (mkSh2vr {
      name = "sh2vr-afw";
      renderingMethod = 3;
      resolutionScale = "1.0";
      extraCvars = ''

        # dlss
        r.FidelityFX.FSR3.Enabled 0
        r.XeSS.Enabled 0
        r.NGX.Enable 1
        r.NGX.DLSS.Enable 1
      '';
      extraSteps =
        let
          optiscaler =
            pkgs.runCommand "optiscaler"
              {
                nativeBuildInputs = [ pkgs.p7zip ];
                src = pkgs.fetchurl {
                  name = "optiscaler.7z";
                  url = "https://github.com/optiscaler/OptiScaler/releases/download/v0.9.5/Optiscaler_0.9.5-final.20261116.7z";
                  hash = "sha256-d+Ptdr7QTh+zK6y1pyeZ/xcvPaIu1SMcDPPoT+Z2FmI=";
                };
              }
              ''
                7z x -y -o$out $src
                mv $out/OptiScaler.dll $out/_nvngx.dll
                sed -i \
                  -e 's/^Dx12Upscaler=.*/Dx12Upscaler=fsr31/' \
                  -e 's/^CheckForUpdate=.*/CheckForUpdate=false/' \
                  -e 's/^Fsr4Update=.*/Fsr4Update=true/' \
                  -e '/^\[DLSS\]/,/^\[DLSSD\]/s/^Enabled=.*/Enabled=false/' \
                  -e 's/^OptiDllPath=.*/OptiDllPath=C:\\optiscaler/' \
                  $out/OptiScaler.ini
              '';

          # drivers ship this on windows
          fsr4 = pkgs.runCommand "amdxcffx64.dll" {
            src = pkgs.fetchurl {
              url = "https://loathingKernel.github.io/proton-upscalers/amdxcffx64_v4.1.1_398EA93C15D554EFB7ECE1F4CD057554.xz";
              hash = "sha256-Xem22fVHWg8mIuTLzojN5Gxokp2b0LvDU8cAVpl7t3E=";
            };
          } "xz -dc $src > $out";
        in
        [
          (pkgs.writeShellScript "installoptiscaler" ''
            mkdir -p "$WINEPREFIX/drive_c/optiscaler"
            cp -r --no-preserve=mode ${optiscaler}/* "$WINEPREFIX/drive_c/optiscaler/"
            install -m644 ${fsr4} "$WINEPREFIX/drive_c/windows/system32/amdxcffx64.dll"
          '')
        ];
      # optiscaler as nvngx, hooking dxgi instead breaks uevr
      registry = {
        "HKLM\\Software\\NVIDIA Corporation\\Global\\NGXCore".FullPath = "C:\\optiscaler";
        "HKLM\\Software\\NVIDIA Corporation\\Global"."{41FCC608-8496-4DEF-B43E-7D9BD675A6FF}" = {
          hex = "01";
        };
        "HKLM\\System\\ControlSet001\\Services\\nvlddmkm"."{41FCC608-8496-4DEF-B43E-7D9BD675A6FF}" = {
          hex = "01";
        };
      };
      gameEnv = "PROTON_FORCE_NVAPI=1 FSR4_UPGRADE=1 DXVK_CONFIG='dxgi.customVendorId=10de;dxgi.customDeviceId=2684'";
    })
  ];
}
