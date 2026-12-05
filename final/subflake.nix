{ self, nixpkgs }:
let
  system = "x86_64-linux";
  pkgs = import nixpkgs { inherit system; overlays = [ self.subflakes.setup.overlays.default ]; };
in
{

  packages.${system} = {
    default = pkgs.writeScriptBin "devm-server-full" ''
      #!${pkgs.bash}/bin/bash
      ${self.subflakes.server.packages.${system}.default}/bin/devm-server
    '';

    devm-control = pkgs.stdenvNoCC.mkDerivation {
      name = "devm-control";
      src = ../scripts;
      dontUnpack = true;
      installPhase = ''
        mkdir -p $out/bin
        install -m755 $src/devm-control $out/bin/devm-control
      '';
      nativeBuildInputs = [ pkgs.makeWrapper ];
      postFixup = ''
        wrapProgram $out/bin/devm-control \
          --prefix PATH : ${pkgs.lib.makeBinPath [ pkgs.curl pkgs.jq ]}
      '';
    };
  };

  overlays.default = final: prev: {
    devm-server = self.subflakes.server.packages.${final.stdenv.hostPlatform.system}.default;
    devm-control = self.subflakes.final.packages.${final.stdenv.hostPlatform.system}.devm-control;
  };

  nixosModules.default = import ./module.nix { inherit self; };

}
