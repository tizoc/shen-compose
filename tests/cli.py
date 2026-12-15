"""Run a built executable outside its checkout."""
from pathlib import Path
from subprocess import run
import sys
from tempfile import TemporaryDirectory

exe = Path(sys.argv[1]).resolve()


def cli(*args, error=None):
    proc = run([exe, *args], cwd=root, capture_output=True, text=True)
    log = proc.stdout + proc.stderr
    if error is None:
        assert proc.returncode == 0, (args, log)
    else:
        assert proc.returncode != 0 and error in log, (args, error, log)
    return log


with TemporaryDirectory(prefix="compose test ") as tmp:
    root = Path(tmp)
    for directory in ["base", "common", "port", "out", "new out"]:
        (root / directory).mkdir()
    source = root / "base/lib.shen"
    source.write_bytes(b"(define f X -> X)\n")
    (root / "base/notice.txt").write_bytes(b"Text\n")
    (root / "common/manifest.shen").write_text('(features "first" "second")')
    (root / "common/first.shen").write_text(
        '(target "lib.shen")\n(override f)\n(define f X -> shared)\n'
        '(add-file "other.shen")\n(package example [] (define g -> 1))')
    second = root / "common/second.shen"
    second.write_text('(target "lib.shen")\n(insert-after h f)\n(define h -> (f 1))')
    (root / "port/manifest.shen").write_text('(features "adapt")')
    adapt = root / "port/adapt.shen"
    adapt.write_text('(target "lib.shen")\n(replace-expressions f (match shared) (with native))\n'
                     '(target "other.shen")\n(override g)\n(define g -> 2)')
    project = root / "compose.shen"
    project.write_bytes(b'(source "base")\n(files "lib.shen" "notice.txt")\n(layer "common")\n'
                        b'(layer "port")\n(output "out")\n(reindent)\n')
    assert "shen-compose " in cli("--version")
    assert "--config" in cli("--help")
    listing = cli("--list")
    assert listing.index("first.shen") < listing.index("second.shen") < listing.index("adapt.shen")
    out = root / "out/lib.shen"
    assert not out.exists()
    cli()
    expected = b"(define f X -> native)\n(define h -> (f 1))\n"
    assert out.read_bytes() == expected
    assert b"(define g -> 2)" in (root / "out/other.shen").read_bytes()
    assert (root / "out/notice.txt").read_bytes() == b"Text\n"
    cli("--check", "--inventory", "notice.txt", "lib.shen", "--", "lib.shen", "other.shen", "notice.txt")
    cli("--inventory", "lib.shen", "notice.txt", "extra", "--", error="unlisted inputs")
    cli("--inventory", "lib.shen", "notice.txt", "--", "old", error="unexpected outputs")
    cli("--output", "base", error="output must differ")
    cli("--layer", "port", "--layer", "common", error="unknown destination")
    cli("--check", "--list", error="repeated option")
    cli("--bad", error="unknown option")
    cli("--file", "../outside", error="invalid or repeated name")
    cli("--source", "base", "--file", "lib.shen", "--layer", "common",
        "--layer", "port", "--output", "new out", "--reindent")
    assert (root / "new out/lib.shen").read_bytes() == expected
    assert source.read_bytes() == b"(define f X -> X)\n"
    out.write_bytes(b"local\n")
    cli("--check", error="out of date")
    assert out.read_bytes() == b"local\n"
    project.write_bytes(project.read_bytes().replace(b"\n", b"\r\n"))
    cli("--config", "compose.shen")
    assert out.read_bytes() == expected.replace(b"\n", b"\r\n")
    cli("--check")
    out.write_bytes(b"untouched")
    adapt.write_text('(target "other.shen") (override absent) (define absent -> 1)')
    cli(error="missing target")
    assert out.read_bytes() == b"untouched"
    second.write_text('(target "lib.shen") (override f) (define f X -> duplicate)')
    cli(error="repeated edit")
    assert out.read_bytes() == b"untouched"
    (root / "common/manifest.shen").write_text('(features "../outside")')
    cli(error="invalid or repeated name")
    # Compare against the input after both layers, before reindenting.
    (root / "common/manifest.shen").write_text('(features "first" "second")')
    source.write_bytes(b"(define f X -> X)\n(define keep -> 42)\n(define gone -> 0)\n")
    second.write_text('(target "lib.shen") (insert-after h f) (define h -> (f 1))')
    adapt.write_text('(target "lib.shen") (override f) (define f X  -> X)\n'
                     '(move-after keep h) (remove gone)\n'
                     '(target "other.shen") (override g) (define g -> 2)')
    project.write_text('(source "base") (files "lib.shen" "notice.txt") (layer "common") '
                       '(layer "port") (output "new out") (reindent)')
    cli("--only-changed")
    fragment = root / "new out/lib.shen"
    assert fragment.read_text().strip() == "(define h -> (f 1))"
    assert b"(define g -> 2)" in (root / "new out/other.shen").read_bytes()
    assert not (root / "new out/notice.txt").exists()
    project.write_text(project.read_text() + ' (only-changed)')
    cli("--check", "--inventory", "lib.shen", "notice.txt", "--", "lib.shen", "other.shen")
    fragment.write_text("stale")
    cli("--check", error="out of date")

    source.write_bytes(b"(package example [f] (define keep -> 42) (define f X -> X))\n")
    adapt.write_text('(target "lib.shen") (exports [f helper]) (wrap f)\n'
                     '(define f X -> (helper (f/original X)))')
    args = ("--source", "base", "--file", "lib.shen", "--layer", "port", "--output", "out")
    cli(*args, "--only-changed")
    wrapped = out.read_text()
    assert "(package example [f helper]" in wrapped and "keep" not in wrapped
    assert "(define f/original X -> X)" in wrapped and "(define f X -> (helper" in wrapped
    adapt.write_text('(target "lib.shen") (override f) (define f X -> X)')
    cli(*args, "--only-changed", "--reindent")
    assert out.read_text().split() == ["(package", "example", "[f]", ")"]
    cli(*args)
    assert "keep" in out.read_text()
print("CLI tests passed.")
