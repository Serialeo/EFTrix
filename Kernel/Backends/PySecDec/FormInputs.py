"""Reuse FORM output when two sector inputs are identical within a build."""
from collections import defaultdict
from hashlib import file_digest
from pathlib import Path
import re
import shlex
import sys


def form_sectors(package):
    """Return FORM sector numbers and their identical inputs within one package."""
    directory = package / "codegen"
    inputs = {}
    by_size = defaultdict(list)
    for path in directory.glob("sector*.h"):
        match = re.fullmatch(r"sector(\d+)\.h", path.name)
        if not match:
            continue
        sector = int(match[1])
        inputs[sector] = path
        # The contour template takes additional sector-specific inputs.
        if not (directory / f"contour_deformation_sector{sector}.h").exists():
            by_size[path.stat().st_size].append(sector)

    aliases = {}
    for sectors in by_size.values():
        if len(sectors) < 2:
            continue
        by_digest = defaultdict(list)
        for sector in sorted(sectors):
            header = inputs[sector]
            with header.open("rb") as stream:
                digest = file_digest(stream, "sha256").digest()
            candidates = by_digest[digest]
            for other in candidates:
                if same_contents(header, inputs[other]):
                    aliases[sector] = other
                    break
            else:
                candidates.append(sector)
    return sorted(inputs), aliases


def same_contents(left, right):
    with left.open("rb") as first, right.open("rb") as second:
        for chunk in iter(lambda: first.read(1024 * 1024), b""):
            if chunk != second.read(len(chunk)):
                return False
        return second.read(1) == b""


def shared_form_rules(aliases, exporter):
    module = shlex.quote(str(Path(__file__).resolve()))
    export = shlex.quote(str(exporter))
    rules = []
    for sector, other in sorted(aliases.items()):
        current = f"codegen/sector{sector}"
        original = f"codegen/sector{other}"
        rules.append(
            f"\n{current}.done: {original}.done {current}.h\n"
            f"\t$(PYTHON) {module} {original}.info {current}.info {sector}\n"
            f"\t$(PYTHON) {export} {current}.info ./\n"
            "\ttouch $@\n"
        )
    return "".join(rules)


def copy_sector_info(original, destination, sector):
    contents = original.read_bytes()
    info, count = re.subn(rb"(?m)^@sector=[0-9]+$", f"@sector={sector}".encode(), contents, count=1)
    if not count:
        raise ValueError(f"Missing sector number in {original}")
    destination.write_bytes(info)


if __name__ == "__main__":
    copy_sector_info(Path(sys.argv[1]), Path(sys.argv[2]), int(sys.argv[3]))
