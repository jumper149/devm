{ self, nixpkgs }:
let
  system = "x86_64-linux";
  pkgs = import nixpkgs { inherit system; overlays = [ self.subflakes.setup.overlays.default ]; };
  mkWrappedScript = pkgs': name: runtimeInputs:
    pkgs'.stdenvNoCC.mkDerivation {
      inherit name;
      src = ../scripts;
      dontUnpack = true;
      installPhase = ''
        mkdir -p $out/bin
        install -m755 $src/${name} $out/bin/${name}
      '';
      nativeBuildInputs = [ pkgs'.makeWrapper ];
      postFixup = ''
        wrapProgram $out/bin/${name} \
          --prefix PATH : ${pkgs'.lib.makeBinPath runtimeInputs}
      '';
    };
  devmControlFor = pkgs': mkWrappedScript pkgs' "devm-control" [ pkgs'.curl pkgs'.jq ];
  devmSshFor = pkgs': mkWrappedScript pkgs' "devm-ssh" [ pkgs'.openssh ];
  devmScpFor = pkgs': mkWrappedScript pkgs' "devm-scp" [ pkgs'.openssh ];
  overlay = final: prev: {
    devm-server = self.subflakes.server.packages.${final.stdenv.hostPlatform.system}.default;
    devm-control = devmControlFor final;
    devm-ssh = devmSshFor final;
    devm-scp = devmScpFor final;
  };
in
{

  packages.${system} = {
    default = pkgs.writeScriptBin "devm-server-full" ''
      #!${pkgs.bash}/bin/bash
      ${self.subflakes.server.packages.${system}.default}/bin/devm-server
    '';

    devm-control = devmControlFor pkgs;
    devm-ssh = devmSshFor pkgs;
    devm-scp = devmScpFor pkgs;
  };

  overlays.default = overlay;

  nixosModules.default = import ./module.nix { inherit self overlay; };

}
