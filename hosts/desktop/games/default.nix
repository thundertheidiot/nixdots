{ pkgs, ... }:
let
  winepkgs = pkgs.winepkgs;
  winelib = winepkgs.lib;

  gamescope = winelib.wrappers.gamescope {
    extraArgs = [
      "-W"
      "2560"
      "-H"
      "1440"
      "-w"
      "2560"
      "-h"
      "1440"
      "-r"
      "144"
      "-f"
      "--force-composition"
      "--force-grab-cursor"
    ];
  };
in
{
  imports = [
    ./silent-hill-2/sh2vr.nix
    ./silent-hill-2/sh2vr-afw.nix
    ./botw-bettervr.nix
  ];

  config.environment.systemPackages = [
    (winelib.protonApp {
      name = "beatsaber";
      proton = winepkgs.protonGE."10-34";
      steps = [
        ''
          wine reg add "HKLM\\SOFTWARE\\Khronos\\OpenXR\\1" /v ActiveRuntime /t REG_SZ /d "C:\\openxr\\wineopenxr64.json" /f
        ''
      ];
      extraSetup = ''
        export OXR_NO_TEXTURE_SOURCE_ALPHA=1
      '';
      wrapper = "vrhelper game";
      command = ''"$HOME/BSManager/BSInstances/Beat Saber/Beat Saber.exe"'';
    })
    (winelib.protonApp {
      name = "fnafhw";
      extraSetup = ''
        cd "$HOME/Games/fnafhw/FNAFVRHelpWanted"
      '';
      proton = winepkgs.protonGE."10-34";
      wrapper = "vrhelper game";
      command = ''"$HOME/Games/fnafhw/FNAFVRHelpWanted/freddys.exe"'';
    })
    (winelib.protonApp {
      name = "the-joy-of-creation";
      proton = winepkgs.protonGE."11-5-x86_64";
      extraSetup = ''
        cd "$HOME/Games/the-joy-of-creation-story-mode/The Joy of Creation Story Mode"
      '';
      command = ''"$HOME/Games/the-joy-of-creation-story-mode/The Joy of Creation Story Mode/TJoC_SM.exe"'';
    })
    (winelib.protonApp {
      name = "aw2";
      proton = winepkgs.protonGE."11-5-x86_64";
      wrapper = gamescope;
      extraSetup = ''
        cd "/mnt/1tb_nvme/games/Alan Wake 2"
      '';
      command = ''"/mnt/1tb_nvme/games/Alan Wake 2/AlanWake2.exe"'';
    })
    (winelib.protonApp {
      name = "playrooms";
      proton = winepkgs.protonGE."11-5-x86_64";
      extraSetup = ''
        cd "$HOME/Games/playrooms/Playrooms"
      '';
      wrapper = gamescope;
      command = ''"$HOME/Games/playrooms/Playrooms/Playrooms.exe"'';
    })
  ];
}
# wine reg add "HKCU\\Software\\Wine\\VR" /v openvr_vulkan_instance_extensions /t REG_SZ /d "VK_KHR_external_memory_capabilities VK_KHR_get_physical_device_properties2 VK_KHR_external_semaphore_capabilities" /f
# wine reg add "HKCU\\Software\\Wine\\VR" /v openxr_vulkan_device_extensions /t REG_SZ /d "VK_KHR_external_memory VK_KHR_external_semaphore VK_KHR_dedicated_allocation VK_KHR_get_memory_requirements2 VK_KHR_external_memory_fd VK_KHR_external_semaphore_fd" /f
# wine reg add "HKCU\\Software\\Wine\\VR" /v openxr_vulkan_instance_extensions /t REG_SZ /d "VK_KHR_external_memory_capabilities VK_KHR_get_physical_device_properties2 VK_KHR_external_semaphore_capabilities" /f
