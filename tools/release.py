"""Build and test a native release archive with a pinned Shen/JIT distribution."""
import hashlib
import os
from pathlib import Path
import re
import shutil
from subprocess import check_output, run
import sys

# https://github.com/tizoc/shen-jit/releases/tag/v0.19
HOST = "0.19"
SHA256 = {
    "linux-x86_64-static": "a62a5c2f0fbff71708e4538c628669e4394e1169baa47fd8486eede7cfbaba6c",
    "linux-arm64-static": "a5e573197f6b0ef778276876ba63cf7b033bb82c0f3bd07530bfc7f1b4fac2da",
    "macos-arm64": "180ce3e6f0ba4e92337969700d7705331dbd0eed4a347cbeee2bb2f0a04c9207",
    "windows-x86_64": "de74341110558ed4403a4c592848d4be0370255271de21a3e0a90ab195f488af",
}
platform = sys.argv[1]
digest = SHA256[platform]
windows = platform.startswith("windows-")
suffix = ".exe" if windows else ""
name = f"shen-jit-{HOST}-{platform}"
deps = Path(".deps")
deps.mkdir(exist_ok=True)
asset = deps / (name + (".zip" if windows else ".tar.gz"))
if not asset.exists():
    run(["gh", "release", "download", f"v{HOST}", "--repo", "tizoc/shen-jit",
         "--pattern", asset.name, "--dir", deps], check=True)
if hashlib.sha256(asset.read_bytes()).hexdigest() != digest:
    sys.exit(f"SHA-256 mismatch: {asset}")
shutil.unpack_archive(asset, deps)
host = deps / name
jit = host / ("shen-jit" + suffix)
exe = Path("build") / ("shen-compose" + suffix)
exe.parent.mkdir(exist_ok=True)

run([jit, "script", "tests/test-composition.shen"], check=True)
run([jit, "build", "shen-compose.shenmod", "--closed", "-o", exe], check=True)
run([sys.executable, "tests/cli.py", exe], check=True)
if platform.endswith("-static"):
    headers = check_output(["readelf", "-l", "-d", exe], text=True)
    if "INTERP" in headers or "NEEDED" in headers:
        sys.exit("expected a static Linux executable")

version = check_output([exe, "--version"], text=True).strip().split()[1]
if not re.fullmatch(r"[0-9]+\.[0-9]+\.[0-9]+", version):
    sys.exit("unexpected version")
if os.getenv("GITHUB_REF_TYPE") == "tag" and os.getenv("GITHUB_REF_NAME") != "v" + version:
    sys.exit("tag does not match shen-compose --version")
package = exe.parent / f"shen-compose-{version}-{platform}"
package.mkdir(exist_ok=True)
for path in [exe, Path("README.md"), Path("CHANGELOG.md"), Path("LICENSE"), Path("DIRECTIVES.md")]:
    shutil.copy2(path, package)
shutil.copy2(host / "LICENSE.txt", package / "LICENSE-shen-jit.txt")
for dep in ["shen-kernel", "sljit", "xxhash"]:
    shutil.copy2(host / f"LICENSE-{dep}.txt", package)
Path("dist").mkdir(exist_ok=True)
print(shutil.make_archive("dist/" + package.name, "zip" if windows else "gztar",
                          package.parent, package.name))
