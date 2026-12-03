#!/usr/bin/env python3
"""
Generate a synthetic redo project shaped like a large executable build:
many objects, each depending on a handful of sources, where some of the
sources are themselves generated. The result is used to measure how long
redo takes to decide that nothing needs to be rebuilt.

usage: gen.py DIR [OBJECTS] [SOURCES] [GENERATED] [DEPS_PER_OBJECT]
"""
import os
import random
import sys

DEFAULT_GEN_DO = """\
# Generate a source from its model.
redo-ifchange "$2.model"
cat "$2.model" > "$3"
"""

DEFAULT_O_DO = """\
# "Compile" an object: depend on the sources listed for it.
redo-ifchange "$2.deps"
xargs redo-ifchange < "$2.deps"
echo "$2" > "$3"
"""

ALL_DO = """\
# "Link" the executable: depend on every object.
redo-ifchange objects.txt
xargs redo-ifchange < objects.txt
"""

CLEAN_DO = """\
rm -f obj/*.o gen/*.gen
"""


def write(path, contents):
    with open(path, "w") as f:
        f.write(contents)


def main():
    if len(sys.argv) < 2:
        sys.stderr.write(__doc__)
        sys.exit(1)
    root = sys.argv[1]
    num_objects = int(sys.argv[2]) if len(sys.argv) > 2 else 1400
    num_sources = int(sys.argv[3]) if len(sys.argv) > 3 else 2500
    num_generated = int(sys.argv[4]) if len(sys.argv) > 4 else 500
    deps_per_object = int(sys.argv[5]) if len(sys.argv) > 5 else 18

    rng = random.Random(1)
    for d in ("src", "gen", "obj"):
        os.makedirs(os.path.join(root, d), exist_ok=True)

    sources = []
    for i in range(num_sources):
        name = "src/s%05d.h" % i
        write(os.path.join(root, name), "source %d\n" % i)
        sources.append(name)
    for i in range(num_generated):
        write(os.path.join(root, "gen/g%05d.model" % i), "model %d\n" % i)
        sources.append("gen/g%05d.gen" % i)

    objects = []
    for i in range(num_objects):
        name = "obj/o%05d" % i
        deps = rng.sample(sources, min(deps_per_object, len(sources)))
        write(os.path.join(root, name + ".deps"), "".join("../%s\n" % d for d in deps))
        objects.append(name + ".o")

    write(os.path.join(root, "objects.txt"), "".join(o + "\n" for o in objects))
    write(os.path.join(root, "gen/default.gen.do"), DEFAULT_GEN_DO)
    write(os.path.join(root, "obj/default.o.do"), DEFAULT_O_DO)
    write(os.path.join(root, "all.do"), ALL_DO)
    write(os.path.join(root, "clean.do"), CLEAN_DO)


if __name__ == "__main__":
    main()
