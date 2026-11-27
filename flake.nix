{
  description = "shenix: a shell where every pipeline step is a Nix derivation";

  inputs = {
    nixpkgs.url = "https://channels.nixos.org/nixos-unstable/nixexprs.tar.xz";
    flake-parts.url = "git+https://github.com/hercules-ci/flake-parts?shallow=1";
    flake-parts.inputs.nixpkgs-lib.follows = "nixpkgs";
    haskell-flake.url = "git+https://github.com/srid/haskell-flake?shallow=1";
  };

  outputs = inputs@{ flake-parts, ... }:
    flake-parts.lib.mkFlake { inherit inputs; } {
      systems = [ "x86_64-linux" "aarch64-linux" ];
      imports = [ inputs.haskell-flake.flakeModule ];

      perSystem = { self', pkgs, config, ... }:
        let
          hp = config.haskellProjects.default.outputs.finalPackages;
          src = ./.;
          lintCheck = name: tool: script:
            pkgs.runCommand name { nativeBuildInputs = [ tool ]; } ''
              cd ${src}
              ${script}
              touch $out
            '';
        in
        {
          haskellProjects.default = {
            devShell = {
              tools = hp: {
                inherit (hp) hlint fourmolu;
                haskell-language-server = null;
                ghcid = null;
              };
              hlsCheck.enable = false;
              mkShellArgs.nativeBuildInputs = [ pkgs.nixVersions.latest pkgs.nix-output-monitor ];
            };
            autoWire = [ "devShells" "checks" ];
          };

          # The shell drives the pinned Nix and nom by default (SHENIX_NIX and
          # SHENIX_NOM override them), so the derivation JSON format always matches.
          packages.default = pkgs.symlinkJoin {
            name = "shenix";
            paths = [ hp.shenix ];
            nativeBuildInputs = [ pkgs.makeWrapper ];
            postBuild = ''
              wrapProgram $out/bin/shenix \
                --set-default SHENIX_NIX ${pkgs.nixVersions.latest}/bin/nix \
                --set-default SHENIX_NOM ${pkgs.nix-output-monitor}/bin/nom
            '';
            meta.mainProgram = "shenix";
          };

          # A linkFarm of tools for testing SHENIX_PATH mode.
          packages.test-tools = pkgs.linkFarm "shenix-test-tools" (
            map (n: { name = "bin/${n}"; path = "${pkgs.coreutils}/bin/${n}"; })
              [ "cp" "mkdir" "chmod" "tr" "cat" "wc" "touch" "sort" ]
            ++ [{ name = "bin/bash"; path = "${pkgs.bash}/bin/bash"; }]
          );

          checks = {
            build = self'.packages.default;
            hlint = lintCheck "hlint" hp.hlint "hlint app src test";
            fourmolu = lintCheck "fourmolu" hp.fourmolu
              "fourmolu --mode check app src test";
          };
        };
    };
}
