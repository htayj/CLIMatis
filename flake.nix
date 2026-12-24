{
  description = "CLIM3 development environment";

  inputs.nixpkgs.url = "github:NixOS/nixpkgs/3ec636362e1816bc2f0888fa0fa2c69f1bc9e504";

  outputs =
    { nixpkgs, ... }:
    let
      systems = [
        "x86_64-linux"
        "aarch64-linux"
      ];
      forAllSystems = f: nixpkgs.lib.genAttrs systems (system: f nixpkgs.legacyPackages.${system});
      lispDependencies =
        ps: with ps; [
          alexandria
          bordeaux-threads
          cffi
          check-it
          cl-fad
          cl-vectors
          clx
          fiveam
          zpb-ttf
          zpng
        ];
    in
    {
      devShells = forAllSystems (pkgs: {
        default = pkgs.mkShell {
          packages = [
            (pkgs.sbcl.withPackages lispDependencies)
            pkgs.coreutils
            pkgs.fontconfig
            pkgs.git
            pkgs.grim
            pkgs.sway
            pkgs.util-linux
            pkgs.wtype
          ];
          LANG = "C.UTF-8";
          CLIM3_DEVSHELL = "1";
          CLIM3_SDL3_LIBRARY = "${pkgs.sdl3}/lib/libSDL3.so.0";
          CLIM3_FONT_PATH = "${pkgs.freefont_ttf}/share/fonts/truetype";
        };
      });
    };
}
