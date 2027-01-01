#!/usr/bin/env bash
# Runs in the image of verify.Dockerfile. README.md says what each check is.
set -euo pipefail

readonly CONTRALTO_ROM=/contralto/ContraltoLib/ROM

verify() {
  python3 /verify/verify.py "$@"
}

in_contralto() {
  dotnet /runner/RunInContrAlto.dll "$@"
}

run_sieve() {
  in_contralto sieve "$1" "$1.memory"
  verify memory "$1.memory"
}

put_on_disk() {
  par -rw -i "$1" "$(basename "$1")." mu.dsk > par.log 2>&1 || { cat par.log; exit 1; }
}

check_contralto() {
  echo "The ROM of the solution, in ContrAlto 2"
  verify adapt /rom ours
  run_sieve ours
}

check_mu() {
  echo "sieve.mu, assembled by Xerox's Mu on the Alto of ContrAlto 2"
  python3 /verify/sieve_for_mu.py /sieve/sieve.mu | tr '\n' '\r' > Sieve.mu
  cp /contralto/Contralto/Disks/nonprog.dsk mu.dsk
  put_on_disk /xerox/Mu.run
  put_on_disk /xerox/AltoConsts23.mu
  put_on_disk Sieve.mu
  in_contralto type "${CONTRALTO_ROM}" mu.dsk "Mu Sieve.mu"
  par -e Sieve.mb. Sieve.mb mu.dsk > par.log 2>&1 || { echo "Mu did not assemble it"; exit 1; }
  verify compare /rom Sieve.mb
  echo "The ROM that Mu made, in ContrAlto 2"
  verify burn Sieve.mb mu
  run_sieve mu
}

check_manual() {
  echo "The fields of the manual: listing.txt against the ROM of the solution"
  verify list /rom /sieve/sieve.mu > listing.txt
  diff /verify/listing.txt listing.txt
  echo "$(($(wc -l < listing.txt) - 1)) microinstructions, the same in both"
}

mkdir -p /tmp/checks
cd /tmp/checks
case "${1:-all}" in
  contralto) check_contralto ;;
  mu) check_mu ;;
  manual) check_manual ;;
  listing) verify list /rom /sieve/sieve.mu ;;
  all) check_contralto; check_mu; check_manual ;;
  *) echo "Usage: verify.sh [contralto | mu | manual | listing]"; exit 2 ;;
esac
