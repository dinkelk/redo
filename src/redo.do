# Dependencies:
source=`ls *.hs`
csource=`ls *.c`
redo-ifchange $source $csource

#PROFILE="-prof -fprof-auto -rtsopts"
PROFILE=
ROOT=`pwd`/..

# Compile Main.hs to temporary filename $3
# The runtime's timer is turned off (-V0). redo has no use for it, and starting it
# is a noticeable part of the time it takes redo to start.
# Use -fPIC because CI links with dynamic objects and C objects must be PIC.
stack --allow-different-user ghc -- -O2 -fPIC -v1 -Wall -with-rtsopts=-V0 $PROFILE -o $3 Main.hs $csource 1>&2
