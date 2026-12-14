"""Build the browser compiler without embedding local toolchain paths."""

import os
import subprocess
import sys

from lib import rust_flags


def main() -> int:
    env = dict(os.environ)
    cargo = rust_flags.cargo_options(env, rust_flags.remap_paths())
    command = ["wasm-pack", "build", *sys.argv[1:]]
    if cargo:
        command.extend(["--", *cargo])
    return subprocess.run(command, env=env, check=False).returncode


if __name__ == "__main__":
    sys.exit(main())
