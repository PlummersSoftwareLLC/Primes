#!/usr/bin/env bash
# Checks sieve.mu and its ROM without Interim. README.md says what each check is.
#
# Usage: verify.sh              all the checks
#        verify.sh contralto    the ROM of the solution, in ContrAlto 2
#        verify.sh mu           sieve.mu assembled by Xerox's own microassembler, and its ROM in ContrAlto 2
#        verify.sh manual       listing.txt, with the fields of the Alto Hardware Manual, against the ROM
#        verify.sh listing      writes listing.txt again, to the standard output
set -euo pipefail
cd "$(dirname "${BASH_SOURCE[0]}")/.."
docker build -q -t alto-microcode-primes:verify . > /dev/null
docker build -q -t alto-microcode-verify -f verify/verify.Dockerfile . > /dev/null
docker run --rm alto-microcode-verify "$@"
