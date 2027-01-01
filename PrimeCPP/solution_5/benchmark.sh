#!/bin/bash

cd "$(dirname "$0")" || exit 1
if [[ ${1:-} == dummy ]]; then
    shift
fi
exec ./primes_array.exe --performance "$@"
