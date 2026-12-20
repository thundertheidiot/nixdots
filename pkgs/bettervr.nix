{
  appimageTools,
  fetchurl,
}:
appimageTools.wrapType2 rec {
  pname = "bettervr";
  version = "1.0.3";

  src = fetchurl {
    url = "https://github.com/Crementif/BotW-BetterVR/releases/download/${version}/BetterVR-${version}-linux-x64.AppImage";
    hash = "sha256-XM0Yuc3mioIseqPEG9dWiIX9uetHzFkt+4aUDnUl4Q0=";
  };

  extraPkgs = pkgs: [ pkgs.vulkan-loader ];

  passthru = { inherit src; };
  meta.mainProgram = "bettervr";
}
