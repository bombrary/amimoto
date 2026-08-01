{
  description = "amimoto — ネットワーク図エディタ (Elm)";

  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/nixpkgs-unstable";
    flake-utils.url = "github:numtide/flake-utils";
  };

  outputs = { self, nixpkgs, flake-utils }:
    flake-utils.lib.eachDefaultSystem (system:
      let
        pkgs = nixpkgs.legacyPackages.${system};

        # `nix run` で起動する開発サーバー。
        # elm-live が src/ を監視して再ビルド・ライブリロードし、
        # --open でブラウザを開く。プロジェクトルートで実行すること。
        dev = pkgs.writeShellApplication {
          name = "amimoto-dev";
          runtimeInputs = [
            pkgs.elmPackages.elm
            pkgs.elmPackages.elm-live
          ];
          text = ''
            if [ ! -f elm.json ]; then
              echo "amimoto-dev: elm.json が見つからない。プロジェクトルートで実行してね。" >&2
              exit 1
            fi
            mkdir -p dist
            cp index.html dist/
            exec elm-live src/Main.elm --dir=dist --open -- --output=dist/elm.js
          '';
        };
      in
      {
        devShells.default = pkgs.mkShell {
          packages = with pkgs; [
            elmPackages.elm
            elmPackages.elm-format
            elmPackages.elm-test
            elmPackages.elm-live
            nodejs_22
          ];
        };

        packages.amimoto-dev = dev;

        apps.default = {
          type = "app";
          program = "${dev}/bin/amimoto-dev";
        };
      });
}
