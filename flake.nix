# SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
# SPDX-License-Identifier: MulanPSL-2.0
{
  description = "Flake for AnserCore project";

  inputs = {
    flake-parts.url = "github:hercules-ci/flake-parts";
    nixpkgs.url = "github:NixOS/nixpkgs/nixos-unstable";

    devshell.url = "github:numtide/devshell";
    git-hooks-nix.url = "github:cachix/git-hooks.nix";
    treefmt-nix.url = "github:numtide/treefmt-nix";
  };

  outputs = inputs @ {flake-parts, ...}:
    flake-parts.lib.mkFlake {inherit inputs;} {
      imports = [
        # To import an internal flake module: ./other.nix
        # To import an external flake module:
        #   1. Add foo to inputs
        #   2. Add foo as a parameter to the outputs function
        #   3. Add here: foo.flakeModule
        inputs.devshell.flakeModule
        inputs.git-hooks-nix.flakeModule
        inputs.treefmt-nix.flakeModule
      ];
      systems = ["x86_64-linux" "aarch64-linux" "aarch64-darwin" "x86_64-darwin"];
      perSystem = {
        config,
        self',
        inputs',
        pkgs,
        system,
        ...
      }: rec {
        _module.args.pkgs = import inputs.nixpkgs {
          inherit system;
          config = {
            allowUnfree = true;
          };
        };

        # Per-system attributes can be defined here. The self' and inputs'
        # module parameters provide easy access to attributes of the same
        # system.

        # Equivalent to  inputs'.nixpkgs.legacyPackages.hello;
        packages.default = pkgs.hello;

        devshells.default = {
          name = "ansercore-devshell";

          imports = [
            "${inputs.devshell}/extra/language/c.nix"
          ];

          devshell.motd = ''
            {bold}$(${pkgs.figlet}/bin/figlet -f doom -E AnserCore){reset}
            {202}🔨 Welcome to ansercore-devshell{reset}
            $(menu)

            $(recipes)
          '';

          devshell.startup.pre-commit.text = config.pre-commit.installationScript;

          packages = [
            # Common
            pkgs.just
            pkgs.reuse
            pkgs.zsh
            (pkgs.python3.withPackages (ps: with ps; [sphinx myst-parser furo kconfiglib tkinter west]))

            # Digital Design Toolchain
            ##
            pkgs.surfer
            pkgs.verilator

            # C/C++ Toolchain
            pkgs.bear
            pkgs.clang-tools
            pkgs.cmake
            pkgs.meson
            pkgs.ninja
            pkgs.gdb
            pkgs.gnumake
            pkgs.llvm

            ## Set low priority for GNU toolchain to avoid conflicts with clang
            ## on `cc` `c++` `ld` `ar` etc. link targets in the devshell.
            (pkgs.lib.setPrio 20 pkgs.gcc)

            ## Expose GCC LTO helper tools not provided in Nix gcc-wrapper.
            (pkgs.writeShellScriptBin "gcc-ar" ''
              export PATH="${pkgs.gcc.bintools.bintools_bin}/bin:$PATH"
              exec "${pkgs.gcc.cc}/bin/gcc-ar" "$@"
            '')
            (pkgs.writeShellScriptBin "gcc-nm" ''
              export PATH="${pkgs.gcc.bintools.bintools_bin}/bin:$PATH"
              exec "${pkgs.gcc.cc}/bin/gcc-nm" "$@"
            '')
            (pkgs.writeShellScriptBin "gcc-ranlib" ''
              export PATH="${pkgs.gcc.bintools.bintools_bin}/bin:$PATH"
              exec "${pkgs.gcc.cc}/bin/gcc-ranlib" "$@"
            '')

            # Chisel & Scala Toolchain
            pkgs.circt
            pkgs.espresso
            (pkgs.mill.override {jre = pkgs.temurin-jre-bin-17;})
            pkgs.metals
            pkgs.scalafmt
            pkgs.scalafix
            pkgs.verible
          ];

          language.c = {
            compiler = pkgs.clang;
            includes = [
              pkgs.zlib
            ];
            libraries = [
              pkgs.zlib
            ];
          };

          commands = [
            {
              name = "docs-build";
              help = "build docs";
              command = "sphinx-build --nitpicky --fail-on-warning docs docs/_build/html";
              category = "docs";
            }
            {
              name = "recipes";
              help = "list Justfile recipes";
              command = ''
                printf '\033[1m[just <recipe>]\033[0m\n\n'
                just --justfile "$PRJ_ROOT/Justfile" --list --unsorted --list-heading "" --list-prefix "  "
              '';
            }
          ];

          env = [
            {
              # Set Kconfig TUI to monochrome theme for better visibility
              name = "MENUCONFIG_STYLE";
              value = "monochrome";
            }
            {
              name = "CPLUS_INCLUDE_PATH";
              prefix = "$DEVSHELL_DIR/include";
            }
            {
              name = "PATH";
              prefix = "$PRJ_ROOT/install/bin";
            }
          ];
        };

        pre-commit = {
          settings = {
            package = pkgs.prek;
            hooks = {
              # pre-commit built-in hooks
              check-yaml.enable = true;
              end-of-file-fixer.enable = true;
              gitlint.enable = true;
              mixed-line-endings.enable = true;
              trim-trailing-whitespace.enable = true;

              cpp-extension = {
                enable = true;
                language = "fail";
                files = "^rtl-sim/.*[.](cc|cxx|c[+][+]|C)$";
                entry = "Use .cpp for C++ implementation files under rtl-sim.";
              };

              hpp-extension = {
                enable = true;
                language = "fail";
                files = "^rtl-sim/.*[.](h|hh|hxx|h[+][+]|H)$";
                entry = "Use .hpp for C++ header files under rtl-sim.";
              };

              clang-tidy-check = let
                # Generate rtl-sim's default autoconf.h for standalone clang-tidy checks.
                defaults = pkgs.runCommand "rtlsim-default-config" {} ''
                  mkdir -p "$out"
                  ${pkgs.python3Packages.kconfiglib}/bin/genconfig --header-path "$out/autoconf.h" ${./Kconfig}
                '';
              in {
                enable = true;
                name = "clang-tidy-check";
                language = "system";
                files = "^rtl-sim/.*[.](cpp|hpp)$";
                excludes = [
                  "^rtl-sim/platform/verilator/verilator[.]cpp$" # Needs generated VTop.h.
                  "^rtl-sim/service/difftest/ref/rviss[.]cpp$" # Needs installed RVISS headers, including rviss/autoconf.h.
                ];
                entry = ''sh -c 'exec ${pkgs.clang-tools}/bin/clang-tidy --quiet "$@" -- -Irtl-sim -I${defaults}' --'';
              };

              # prek runs `uv python find --python-preference managed` for pygrep hooks; provide uv, python3, and UV_LIBC=gnu
              # via a setup-hook so uv skips ELF libc probing in the Nix sandbox.
              #
              # Replace it by prek's built-in deny-pattern hook after https://github.com/cachix/git-hooks.nix/pull/713 merged.
              no-cjk-code-check = {
                enable = true;
                name = "no-cjk-code-check";
                language = "pygrep";
                extraPackages = [
                  pkgs.uv
                  pkgs.python3
                  (pkgs.writeTextDir "nix-support/setup-hook" "export UV_LIBC=gnu\n")
                ];
                types = ["text"];
                excludes = ["^LICENSE$" "^LICENSES/" "[.](md|rst)$"];
                entry = builtins.concatStringsSep "|" [
                  ''\xe3\x80[\x80-\xbf]'' # U+3000-U+303F: CJK Symbols and Punctuation
                  ''\xe3[\x81-\x83][\x80-\xbf]'' # U+3040-U+30FF: Hiragana and Katakana
                  ''\xe3[\x90-\xbf][\x80-\xbf]|\xe4[\x80-\xb6][\x80-\xbf]'' # U+3400-U+4DBF: CJK Unified Ideographs Extension A
                  ''\xe4[\xb8-\xbf][\x80-\xbf]|[\xe5-\xe9][\x80-\xbf]{2}'' # U+4E00-U+9FFF: CJK Unified Ideographs
                  ''\xea[\xb0-\xbf][\x80-\xbf]|[\xeb-\xec][\x80-\xbf]{2}|\xed[\x80-\x9f][\x80-\xbf]'' # U+AC00-U+D7FF: Hangul Syllables and Jamo Extended-B
                  ''\xef[\xa4-\xab][\x80-\xbf]'' # U+F900-U+FAFF: CJK Compatibility Ideographs
                  ''\xef[\xbc-\xbe][\x80-\xbf]|\xef\xbf[\x80-\xaf]'' # U+FF00-U+FFEF: Halfwidth and Fullwidth Forms
                  ''\xf0[\xa0-\xb2][\x80-\xbf]{2}'' # U+20000-U+32FFF: CJK Extensions B-I and Compatibility Supplement
                ];
              };

              reuse = {
                enable = true;
                excludes = ["flake.lock"];
              };

              treefmt = {
                enable = true;
                # Applied to the whole `pre-commit-run` sandbox to improve CI
                # log visibility: TERM=dumb disables prek progress bars (whose
                # repeated lines in `nix flake check`), while PREK_COLOR=always
                # preserves colored Passed/Failed output.
                extraPackages = [
                  (pkgs.writeTextDir "nix-support/setup-hook" ''
                    export TERM=dumb
                    export PREK_COLOR=always
                  '')
                ];
              };
            };
          };
        };

        treefmt = {
          programs.alejandra.enable = true;
          programs.autocorrect.enable = true;
          programs.clang-format.enable = true;
          programs.mdformat.enable = true;
          programs.scalafmt = {
            enable = true;
            includes = ["*.scala" "*.mill"];
          };

          settings.formatter.sphinx-lint = {
            command = "${pkgs.sphinx-lint}/bin/sphinx-lint";
            options = ["--enable=default-role"];
            includes = ["*.rst"];
          };

          settings.excludes = ["LICENSES/*" "LICENSE"];
        };
      };

      flake = {
        # The usual flake attributes can be defined here, including system-
        # agnostic ones like nixosModule and system-enumerating ones, although
        # those are more easily expressed in perSystem.
      };
    };
}
