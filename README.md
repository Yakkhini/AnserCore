# AnserCore

## Development

### Nix Setup and Dependencies

This project uses the [Nix ecosystem](https://wiki.nixos.org/wiki/Nix_ecosystem) to manage toolchains and dependencies. If you do not have Nix installed (or lack root privileges), you can set up a portable Nix installation with [nix-user-chroot](https://github.com/nix-community/nix-user-chroot). We strongly recommend reading the upstream [nix-user-chroot README](https://github.com/nix-community/nix-user-chroot#readme) for full setup and troubleshooting instructions.

Set up a portable Nix installation:

```sh
# Install nix-user-chroot (or download a static binary from its releases page:
# https://github.com/nix-community/nix-user-chroot#download-static-binaries).
cargo install nix-user-chroot

# In this example, Nix is installed under ./.nix in the AnserCore project root.
# Feel free to install it in any other directory you prefer.
cd /path/to/AnserCore
mkdir -m 0755 ./.nix
nix-user-chroot ./.nix bash -c "curl -L https://nixos.org/nix/install | bash"

# Enter the chroot shell.
nix-user-chroot ./.nix bash -l
```

Once Nix is installed (or if you already have Nix available), enter the development shell:

```sh
# Enable flakes via CLI flags, or add `experimental-features = nix-command flakes`
# to your nix.conf and run `nix develop` directly.
nix --extra-experimental-features "nix-command flakes" develop
```

Entering the devshell prints all available commands and `just` recipes; run `menu`, `recipes`, or `just --list` at any time to view them again.

### Quick Start

Inside the development shell, run:

```sh
# Configure the project and build dependencies under install/.
just setup

# Build and run the AnserCore RTL simulator.
just core-sim
```

Note that `just setup` is **required** before the first build or simulation run; rerun it if you run into dependency or configuration issues.

Use `just menuconfig` to change build options, processor settings, the SoC address map, or the RTL simulator.
Run `just compile` to generate RTL and build the simulator together. Use `just sim-build` to reuse existing RTL if the hardware settings and simulation top have not changed.

## Acknowledgements

AnserCore is a processor core derived directly from the Kunminghu microarchitecture of [XiangShan](https://github.com/OpenXiangShan/XiangShan), through a combination of design simplification, module rewrites, and partial code reuse. We use the same technology stack as XiangShan. We are deeply grateful to the XiangShan Project and its contributors for making such a high-quality, high-performance processor design openly available for us to study and build upon.

AnserCore is under heavy development. We are still in the process of reviewing and documenting the provenance of our codebase, distinguishing between code inherited from upstream projects, code adapted from existing implementations, and code written independently by our contributors. As a result, some copyright notices and attributions may still be incomplete or inaccurate.

**For those studying, using, or redistributing AnserCore**, please be aware that our copyright notices apply only to our own contributions and do not supersede the original copyright notices of XiangShan or any other upstream projects. You must respect the original copyright holders' rights and comply with the applicable upstream licenses.

We also perform preliminary automated license, copyright, and code similarity checks in our CI pipeline. The results are provided for reference and may not capture all instances of upstream code reuse.

We especially welcome feedback from contributors to XiangShan and other upstream projects. If you identify any missing or incorrect attribution, licensing issues, or other concerns, please feel free to [open an issue](https://github.com/Yakkhini/AnserCore/issues).

## LICENSE

All source code in this repository is licensed under Mulan PSL v2.

```
Copyright (c) 2026 ECOS Team <ecos-all@ict.ac.cn>
AnserCore is licensed under Mulan PSL v2.
You can use this software according to the terms and conditions of the Mulan PSL v2.
You may obtain a copy of Mulan PSL v2 at:
         http://license.coscl.org.cn/MulanPSL2
THIS SOFTWARE IS PROVIDED ON AN "AS IS" BASIS, WITHOUT WARRANTIES OF ANY KIND,
EITHER EXPRESS OR IMPLIED, INCLUDING BUT NOT LIMITED TO NON-INFRINGEMENT,
MERCHANTABILITY OR FIT FOR A PARTICULAR PURPOSE.
See the Mulan PSL v2 for more details.
```
