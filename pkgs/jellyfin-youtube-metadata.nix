{
  lib,
  buildDotnetModule,
  dotnetCorePackages,
  fetchFromGitHub,
}:
buildDotnetModule {
  pname = "jellyfin-youtube-metadata";
  version = "1.0.3.16";

  # jellyfin 12 port, upstream pr 205
  src = fetchFromGitHub {
    owner = "junkman690";
    repo = "jellyfin-youtube-metadata-plugin";
    rev = "82201d2b6a9c304bafaf6df2655993d76ff4a329";
    hash = "sha256-vF/PKFomPFhz3ZzMKuTsLjgnnVU8eEGyw2qdvrPkdek=";
  };

  # movies only, the series parts rename seasons and renumber episodes in every library
  postPatch = ''
    cd Jellyfin.Plugin.YoutubeMetadata
    rm EpisodeIndexer.cs \
      Providers/LocalMetadata/YoutubeLocal{Episode,Season,Series,SeriesImage}Provider.cs \
      Providers/YoutubeDL/YTDL{Episode,Series,SeriesImage}Provider.cs
    cd ..
  '';

  projectFile = "Jellyfin.Plugin.YoutubeMetadata/Jellyfin.Plugin.YoutubeMetadata.csproj";
  nugetDeps = ./jellyfin-youtube-metadata-deps.json;
  dotnet-sdk = dotnetCorePackages.sdk_10_0;
  dotnet-runtime = null;
  executables = [ ];

  # jellyfin wants the dlls at the root, and ships its own copy of the rest
  postInstall = ''
    mv $out/lib/$pname/{Jellyfin.Plugin.YoutubeMetadata,NYoutubeDLP,System.IO.Abstractions}.dll $out/
    rm -r $out/lib
  '';

  passthru.autoUpdate.skip = "Pinned to an unmerged pull request.";

  meta = {
    description = "YouTube metadata plugin for Jellyfin, trimmed to movies";
    homepage = "https://github.com/ankenyr/jellyfin-youtube-metadata-plugin";
    platforms = lib.platforms.linux;
  };
}
