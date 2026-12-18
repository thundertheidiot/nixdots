{
  appimageTools,
  fetchurl,
}:
appimageTools.wrapType2 rec {
  pname = "bettervr";
  version = "1.0.2";

  src = fetchurl {
    url = "https://github.com/Crementif/BotW-BetterVR/releases/download/${version}/BetterVR-${version}-linux-x64.AppImage";
    hash = "sha256-2L8ZNVI+k9g6AvBHl+V+JLdYBdXvI2Im9TnnSRatcgk=";
  };

  extraPkgs = pkgs: [ pkgs.vulkan-loader ];

  passthru = { inherit src; };
  meta.mainProgram = "bettervr";
}
