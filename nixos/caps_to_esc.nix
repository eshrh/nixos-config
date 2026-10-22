{
  config,
  pkgs,
  lib,
  ...
}: {
  environment.systemPackages = [
    pkgs.interception-tools
  ];
  services.interception-tools = let
    dfkConfig = pkgs.writeText "dual-function-keys.yaml" ''
      MAPPINGS:
        - KEY: KEY_CAPSLOCK
          TAP: KEY_ESC
          HOLD: KEY_LEFTCTRL
    '';
    # Some NKRO interfaces have Caps Lock but no physical Left Ctrl.
    # Add both output keys to the cloned virtual keyboard's capabilities.
    dfkOutputConfig = pkgs.writeText "dual-function-keys-output.yaml" ''
      EVENTS:
        EV_KEY: [KEY_ESC, KEY_LEFTCTRL]
    '';
  in {
    enable = true;
    plugins = lib.mkForce [
      pkgs.interception-tools-plugins.dual-function-keys
    ];
    udevmonConfig = ''
      # Match Caps Lock regardless of device name or connection mode.
      # udevmon excludes its virtual output devices to avoid processing loops.
      - JOB: "${pkgs.interception-tools}/bin/intercept -g $DEVNODE | ${pkgs.interception-tools-plugins.dual-function-keys}/bin/dual-function-keys -c ${dfkConfig} | ${pkgs.interception-tools}/bin/uinput -d $DEVNODE -c ${dfkOutputConfig}"
        DEVICE:
          EVENTS:
            EV_KEY: [KEY_CAPSLOCK]
    '';
  };
}
