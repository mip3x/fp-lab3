"""Check that the CLI emits output while its stdin is still open."""

import select
import subprocess
import sys


def main():
    with subprocess.Popen(
        [sys.argv[1], "--linear", "--newton", "-n", "3", "--step", "0.5"],
        stdin=subprocess.PIPE,
        stdout=subprocess.PIPE,
        text=True,
    ) as process:
        try:
            process.stdin.write("0;0\n1;1\n")
            process.stdin.flush()
            ready, _, _ = select.select([process.stdout], [], [], 5)
            if not ready:
                raise RuntimeError("no linear output before EOF")
            if process.stdout.readline().strip() != "linear: 0.0 0.0":
                raise RuntimeError("unexpected first linear point")
            rest, _ = process.communicate("2;4\n", timeout=5)
            lines = rest.splitlines()
            for expected in ("linear: 1.5 2.5", "newton: 1.5 2.25", "newton: 2.0 4.0"):
                if lines.count(expected) != 1:
                    raise RuntimeError(f"expected exactly once: {expected}")
            if process.returncode != 0:
                raise RuntimeError(f"CLI exited with {process.returncode}")
        finally:
            if process.poll() is None:
                process.kill()


if __name__ == "__main__":
    main()
