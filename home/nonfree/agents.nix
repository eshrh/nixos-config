{pkgs}: let
  codexVersion = "0.159.2";
  codexReleases = {
    "x86_64-linux" = {
      target = "x86_64-unknown-linux-musl";
      hash = "sha256-ni0ppxO5RHiyQN7C8Q4RMkzQX6123EPnxjm9+KEzems=";
    };
    "aarch64-linux" = {
      target = "aarch64-unknown-linux-musl";
      hash = "sha256-BaUkpGPK334+Isf5I1OcDQt0w+eLH18fq1LlDm+zMS8=";
    };
  };
  codexRelease = codexReleases.${pkgs.stdenv.hostPlatform.system};
  claudeLatest =
    (pkgs.claude-code.override {
      manifest = {
        version = "2.1.283";
        platforms = {
          "linux-x64" = {
            binary = "claude";
            checksum = "1859583ce32920595c61ef868bee52e1b1594f7486db209935e01f1e5e804ae2";
          };
          "linux-arm64" = {
            binary = "claude";
            checksum = "346d294f0103d6fc0de11ac953579b5c62dfa90698a4cfc486b6f927c615e697";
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
