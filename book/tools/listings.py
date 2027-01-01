"""Keeps the book's code in sync with the code that is actually compiled and tested.

* \\listing{FILE}{ITEMS} (or \\wholelisting) displays some of the top-level definitions of a source file. This script copies them
  into listings/FILE-ITEMS.ml. ITEMS is a list of names separated by '+', or 'all' for the whole file.

* Each paragraph inside of an api environment must appear somewhere in the library's source code, ignoring
  differences in whitespace.

Run from the book directory. Exits with an error if anything is missing."""
import re
import sys
from pathlib import Path

ROOT = Path("..")
ALIASES = {
    "hello": "examples/book/hello/main.ml",
    "lantern-main": "examples/lantern/main.ml",
    "sketch-interface": "examples/sketch/Sketch.mli",
}
SEARCH = ["lib/kit", "examples/book/lessons", "examples/lantern", "examples/pilot", "examples/sketch", "demo", "test/examples"]
KEYWORDS = r"(?:let rec|let|and|type|module|exception|open)"
errors = []


def find_source(name):
    if name in ALIASES:
        return ROOT / ALIASES[name]
    found = [path for d in SEARCH if (path := ROOT / d / f"{name}.ml").exists()]
    if len(found) != 1:
        errors.append(f"{name}: expected one source file, found {len(found)}")
        return None
    return found[0]


def split_items(source):
    """Splits a file into its top-level definitions: a list of pairs of a name and some lines"""
    items, current, pending = [], None, []
    for line in source.splitlines():
        start = re.match(KEYWORDS + r"\s+([\w']+|\(\))", line)
        if start:
            current = (start.group(1), pending + [line])
            items.append(current)
            pending = []
        elif line.startswith("(* "):
            # An ordinary comment goes with whatever comes after it
            current = None
            pending = [line]
        elif current is not None:
            current[1].append(line)
        elif line.strip() and pending:
            pending.append(line)
    return [(name, "\n".join(lines).rstrip()) for name, lines in items]


def extract(file, names):
    path = find_source(file)
    if path is None:
        return None
    source = path.read_text()
    if names == "all":
        return source.rstrip()
    items = split_items(source)
    pieces = []
    for name in names.split("+"):
        found = [text for item, text in items if item == name]
        if len(found) != 1:
            errors.append(f"{path}: expected one definition of {name}, found {len(found)}")
        else:
            # Section headings in the source aren't useful in the book
            pieces.append(re.sub(r"^\(\* [^\n]* \*\)\n+", "", found[0]))
    return "\n\n".join(pieces)


def squash(text):
    return re.sub(r"\s+", " ", re.sub(r"\(\*.*?\*\)", "", text, flags=re.S)).strip()


library = " ".join(squash(p.read_text()) for p in sorted((ROOT / "lib").rglob("*.ml*")) if p.is_file())
directory = Path("listings")
directory.mkdir(exist_ok=True)
wanted = set()
for chapter in sorted(Path(".").rglob("*.tex")):
    text = re.sub(r"(?m)^%.*$", "", chapter.read_text())
    for file, names in re.findall(r"\\(?:whole)?listing(?:\[[^]]*\])?\{([^}]*)\}\{([^}]*)\}", text):
        if "#" in file:
            continue
        code = extract(file, names)
        if code is not None:
            target = directory / f"{file}-{names}.ml"
            wanted.add(target)
            if not target.exists() or target.read_text() != code + "\n":
                target.write_text(code + "\n")
            for line in code.splitlines():
                if len(line) > 96:
                    errors.append(f"{file}-{names}: line is too long: {line}")
    for body in re.findall(r"\\begin\{api\}(?:\[[^]]*\])?\n(.*?)\\end\{api\}", text, re.S):
        for paragraph in re.split(r"\n\s*\n", body):
            if squash(paragraph) and squash(paragraph) not in library:
                errors.append(f"{chapter}: not in the library: {squash(paragraph)}")
for stale in set(directory.glob("*.ml")) - wanted:
    stale.unlink()
for error in errors:
    print(error, file=sys.stderr)
print(f"{len(wanted)} listings")
sys.exit(1 if errors else 0)
