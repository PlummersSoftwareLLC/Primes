FROM racket/racket:9.3

WORKDIR /opt/app
COPY primes.rkt ./
# the minimal image has no "raco make", so call the compilation manager directly
RUN racket -l racket/base -l compiler/cm -e '(managed-compile-zo "primes.rkt")'

ENTRYPOINT ["racket", "primes.rkt"]
