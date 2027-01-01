#!/bin/sh
set -eu
CXX=${CXX:-g++}
case "$("$CXX" -dumpmachine)" in
    x86_64-*) ISA=-mno-avx512f ;;
    aarch64-*) ISA= ;;
    *) echo "unsupported target architecture" >&2; exit 1 ;;
esac
# Keep observer separately compiled and do not enable LTO.
"$CXX" -std=c++20 -O3 -Wall -Wextra -Wpedantic -Werror -fno-lto -fno-tree-vectorize ${ISA} -fconstexpr-ops-limit=300000000 -pthread -c PrimeProduct.cpp -o PrimeProduct.o
"$CXX" -std=c++20 -O3 -Wall -Wextra -Wpedantic -Werror -fno-lto -fno-tree-vectorize ${ISA} -fconstexpr-ops-limit=300000000 -pthread -c observer.cpp -o observer.o
"$CXX" -pthread -fno-lto -static-libstdc++ -static-libgcc PrimeProduct.o observer.o -o PrimeProduct
