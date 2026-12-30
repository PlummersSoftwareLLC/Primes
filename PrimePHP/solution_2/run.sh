#!/bin/sh
set -e

if [ "$#" -gt 0 ]; then
    exec php "$@"
fi

php /opt/app/PrimePHP.php
exec php /opt/app/parallel.php "$(nproc)"
