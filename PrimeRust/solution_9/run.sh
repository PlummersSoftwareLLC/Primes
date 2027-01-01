#!/bin/sh
set -eu
if [ "$#" -gt 0 ]; then
    exec ./rob-p-batched-sieve "$@"
fi
./rob-p-batched-sieve
exec ./rob-p-batched-sieve --threads auto
