#!/bin/sh
#
# Time redo on a synthetic project (see gen.py). Uses whichever redo is
# first on the PATH. The project is built once, then each no-op check is
# timed a few times.
#
# usage: run.sh [DIR] [gen.py arguments...]
#
set -e
here=$(cd "$(dirname "$0")" && pwd)
dir=${1:-/tmp/redo-benchmark}
[ $# -gt 0 ] && shift
runs=${RUNS:-3}

now() { perl -MTime::HiRes=time -e 'printf "%.3f\n", time'; }
report() { perl -e 'printf "%-34s %7.3f s\n", $ARGV[0], $ARGV[2] - $ARGV[1]' "$@"; }
timeit() {
  label=$1; shift
  # The command is one string, run by its own shell so that it can redirect.
  i=0
  while [ $i -lt "$runs" ]; do
    start=$(now)
    sh -c "$1" > /dev/null 2>&1
    end=$(now)
    report "$label" "$start" "$end"
    i=$((i + 1))
  done
}

redo --version | head -1

if [ ! -f "$dir/all.do" ]; then
  mkdir -p "$dir"
  python3 "$here/gen.py" "$dir" "$@"
fi
cd "$dir"

start=$(now)
redo all > /dev/null 2>&1
end=$(now)
report "first redo all" "$start" "$end"

timeit "no-op redo-ifchange all" "redo-ifchange all"
timeit "no-op redo-ifchange objects" "xargs redo-ifchange < objects.txt"
timeit "no-op redo-ood objects" "xargs redo-ood < objects.txt"
timeit "no-op redo-ifchange -j8 objects" "xargs redo-ifchange -j8 < objects.txt"
timeit "empty redo-ifchange" "redo-ifchange"
