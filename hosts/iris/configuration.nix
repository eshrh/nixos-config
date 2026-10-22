{
  config,
  pkgs,
  lib,
  ...
}: {
  imports = [./hardware-configuration.nix];

  boot.initrd.luks.devices."luks-4e59cf21-e428-4754-8178-4630e943a4d0".device = "/dev/disk/by-uuid/4e59cf21-e428-4754-8178-4630e943a4d0";
  boot.kernelPackages = pkgs.linuxPackages_latest;

  services.fwupd.enable = true;
  systemd.timers.fwupd-refresh.enable = false;

  services.pipewire.wireplumber.extraConfig."51-freedsp-volume-limit" = {
    "monitor.alsa.rules" = [
      {
        matches = [
          {
            "device.name" = "~alsa_card.usb-MOONDROP_FreeDSP_Mini_.*";
          }
        ];
        actions.update-props = {
          # Avoid the FreeDSP's unreliable hardware volume control.
          "api.alsa.soft-mixer" = true;
        };
      }
      {
        matches = [
          {
            "node.name" = "~alsa_output.usb-MOONDROP_FreeDSP_Mini_.*";
          }
        ];
        actions.update-props = {
          "channelmix.max-volume" = 0.4;
        };
      }
    ];
  };

  networking.hostName = "iris";

  console.keyMap = "dvorak";
  services.xserver.xkb = {
    layout = "us";
    variant = "dvorak";
  };

  services.xserver.extraConfig = ''
    Section "InputClass"
      Identifier "AULA SC580X cursor speed"
      # Bluetooth name and 2.4 GHz USB receiver name.
      MatchProduct "AULA-SC580X|llTECH Wireless-Receiver"
      MatchIsPointer "on"
      MatchDriver "libinput"
      # Scale motion by 0.6875 at every speed: 800 DPI feels like 550 DPI.
      Option "AccelProfile" "custom"
      Option "AccelStepMotion" "1.0"
      Option "AccelPointsMotion" "0.0 0.6875"
    EndSection
  '';

  system.stateVersion = "26.05";

  services.udev.extraRules = ''
    RUN+="${pkgs.coreutils}/bin/chgrp video /sys/class/backlight/intel_backlight/brightness"
    RUN+="${pkgs.coreutils}/bin/chmod g+w /sys/class/backlight/intel_backlight/brightness"

    # moondrop freedsp mini
    KERNEL=="hidraw*", ATTRS{idVendor}=="35d8", ATTRS{idProduct}=="98d4", MODE="0666", TAG+="uaccess"
  '';

  hardware.bluetooth = {
    enable = true;
    powerOnBoot = true;
  };
}
