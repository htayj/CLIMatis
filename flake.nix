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
      # This library decodes JPEG files with (safety 0), so that a malformed file
      # could overwrite memory or make it loop.
      withSafeDecoder =
        sbcl:
        sbcl.withOverrides (
          _: super: {
            cl-jpeg = super.cl-jpeg.overrideLispAttrs (_: {
              postPatch = "sed -i 's/(safety 0)/(safety 1)/' jpeg.lisp";
            });
          }
        );
      lispDependencies =
        ps: with ps; [
          alexandria
          bordeaux-threads
          cffi
          check-it
          cl-fad
          cl-jpeg
          cl-vectors
          clx
          fiveam
          flexi-streams
          skippy
          zpb-ttf
          zpng
        ];
    in
    {
      devShells = forAllSystems (pkgs: {
        # The pinned CCL has no aarch64-linux kernel. Let ASDF compile
        # the sources with CCL, including the patched JPEG decoder.
        ${if pkgs.stdenv.hostPlatform.system == "x86_64-linux" then "ccl" else null} =
          let
            ps = (withSafeDecoder pkgs.ccl).pkgs;
            dependencies = lispDependencies ps ++ [
              ps.closer-mop
              ps.trivial-garbage
              ps.trivial-gray-streams
            ];
            sources = pkgs.lib.unique (map (p: p.src) (pkgs.lib.closePropagation dependencies));
          in
          pkgs.mkShell {
            packages = [ pkgs.ccl pkgs.fontconfig ];
            LANG = "C.UTF-8";
            CL_SOURCE_REGISTRY = pkgs.lib.concatMapStrings (src: "${src}//:") sources;
            CLIM3_ICU_LIBRARY = "${pkgs.icu}/lib/libicuuc.so.${pkgs.lib.versions.major pkgs.icu.version}";
            CLIM3_FONT_PATH = "${pkgs.freefont_ttf}/share/fonts/truetype";
            CLIM3_TEST_CJK_FONT = "${pkgs.noto-fonts-cjk-sans}/share/fonts/opentype/noto-cjk/NotoSansCJK-VF.otf.ttc";
          };
        default = pkgs.mkShell {
          packages = [
            ((withSafeDecoder pkgs.sbcl).withPackages lispDependencies)
            pkgs.coreutils
            pkgs.fontconfig
            pkgs.git
            pkgs.grim
            pkgs.poppler-utils
            pkgs.sway
            pkgs.util-linux
            pkgs.wtype
          ]
          # There is no release for other systems.
          ++ pkgs.lib.optional (pkgs.stdenv.hostPlatform.system == "x86_64-linux") (
            pkgs.callPackage ./nix/mallet.nix { }
          );
          LANG = "C.UTF-8";
          CLIM3_DEVSHELL = "1";
          CLIM3_SDL3_LIBRARY = "${pkgs.sdl3}/lib/libSDL3.so.0";
          CLIM3_FONT_PATH = "${pkgs.freefont_ttf}/share/fonts/truetype";
          # Only for the tests of the reader for font files.
          CLIM3_TEST_CJK_FONT = "${pkgs.noto-fonts-cjk-sans}/share/fonts/opentype/noto-cjk/NotoSansCJK-VF.otf.ttc";
        };
      });
    };
}
