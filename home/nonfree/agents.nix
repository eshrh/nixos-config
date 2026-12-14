{pkgs}: let
  codexVersion = "0.170.0";
  codexReleases = {
    "x86_64-linux" = {
      target = "x86_64-unknown-linux-musl";
      hash = "sha256-p3/4e+e6gJ1xVygnCnj1zjUn3AdSlBbR74kpuQuEdes=";
    };
    "aarch64-linux" = {
      target = "aarch64-unknown-linux-musl";
      hash = "sha256-P34a44xP4nMi4IK4VejuyTbQj6U41itxwH4qU/NOiEc=";
    };
  };
  codexRelease = codexReleases.${pkgs.stdenv.hostPlatform.system};
  claudeLatest =
    (pkgs.claude-code.override {
      manifest = {
        version = "2.1.322";
        platforms = {
          "linux-x64" = {
            binary = "claude";
            checksum = "bfb3703ad5380242328459bc62ada4bde8ae7ba57c6e1eeadb9c00e08874c478";
          };
          "linux-arm64" = {
            binary = "claude";
            checksum = "f220ca50ea4f3222043ff83cc224a1262e0196e9897acc0871efa94235b0c1fd";
          };
        };
      };
    }).overrideAttrs (oldAttrs: {
      # Anthropic switched from a zstd-compressed payload to a raw executable
      # before the pinned nixpkgs recipe learned about the new format.
      installPhase =
        builtins.replaceStrings
        ["unzstd -q $src -o $out/bin/claude\nchmod 755 $out/bin/claude"]
        ["install -m755 $src $out/bin/claude"]
        oldAttrs.installPhase;
    });
  codexLatest = pkgs.stdenvNoCC.mkDerivation {
    pname = "codex";
    version = codexVersion;

    src = pkgs.fetchurl {
      url = "https://github.com/openai/codex/releases/download/rust-v${codexVersion}/codex-package-${codexRelease.target}.tar.gz";
      inherit (codexRelease) hash;
    };

    dontUnpack = true;
    installPhase = ''
      runHook preInstall
      mkdir -p "$out"
      tar -xzf "$src" -C "$out"
      runHook postInstall
    '';

    doInstallCheck = pkgs.stdenv.buildPlatform.canExecute pkgs.stdenv.hostPlatform;
    installCheckPhase = ''
      "$out/bin/codex" --version | grep -F "codex-cli ${codexVersion}"
    '';

    meta = {
      description = "Lightweight coding agent that runs in your terminal";
      homepage = "https://github.com/openai/codex";
      license = pkgs.lib.licenses.asl20;
      mainProgram = "codex";
      platforms = builtins.attrNames codexReleases;
    };
  };
in {
  inherit claudeLatest codexLatest;
}
