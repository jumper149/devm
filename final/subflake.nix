{ self, nixpkgs }:
let
  system = "x86_64-linux";
  pkgs = import nixpkgs { inherit system; overlays = [ self.subflakes.setup.overlays.default ]; };
  devmControlFor = pkgs':
    pkgs'.stdenvNoCC.mkDerivation {
      name = "devm-control";
      src = ../scripts;
      dontUnpack = true;
      installPhase = ''
        mkdir -p $out/bin
        install -m755 $src/devm-control $out/bin/devm-control
      '';
      nativeBuildInputs = [ pkgs'.makeWrapper ];
      postFixup = ''
        wrapProgram $out/bin/devm-control \
          --prefix PATH : ${pkgs'.lib.makeBinPath [ pkgs'.curl pkgs'.jq ]}
      '';
    };
  overlay = final: prev: {
    devm-server = self.subflakes.server.packages.${final.stdenv.hostPlatform.system}.default;
    devm-control = devmControlFor final;
  };
in
{

  packages.${system} = {
    default = pkgs.writeScriptBin "devm-server-full" ''
      #!${pkgs.bash}/bin/bash
      ${self.subflakes.server.packages.${system}.default}/bin/devm-server
    '';

    devm-control = devmControlFor pkgs;
  };

  overlays.default = overlay;

  nixosModules.default = import ./module.nix { inherit self overlay; };

}
