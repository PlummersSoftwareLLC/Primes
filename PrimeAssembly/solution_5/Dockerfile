FROM debian:trixie-slim AS build

RUN apt-get update && apt-get install -y --no-install-recommends \
    nasm gcc libc6-dev make \
    && rm -rf /var/lib/apt/lists/*

WORKDIR /app
COPY Makefile main.asm sieve.asm verify.c ./
RUN make -j2 && make test

FROM debian:trixie-slim

WORKDIR /app
COPY --from=build /app/sieve ./sieve
COPY run ./run

ENTRYPOINT ["/app/run"]
