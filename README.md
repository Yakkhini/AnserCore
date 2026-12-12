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
# Fetch and build dependencies (e.g., DRAMsim3) under install/, then configure via menuconfig.
just setup

# Build and run the AnserCore RTL simulator.
just core-sim
```

Note that `just setup` is **required** before the first build or simulation run; rerun it if you run into dependency or configuration issues.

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
