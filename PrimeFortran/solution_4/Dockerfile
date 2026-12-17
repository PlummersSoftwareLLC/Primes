FROM debian:trixie-slim AS build

RUN apt-get update && apt-get install -y --no-install-recommends \
    gfortran make libc6-dev \
    && rm -rf /var/lib/apt/lists/*

WORKDIR /app
COPY Makefile main.f90 sieve.f90 verify.f90 ./
RUN make -j2 && make test

FROM debian:trixie-slim

RUN apt-get update && apt-get install -y --no-install-recommends \
    libgfortran5 libgomp1 \
    && rm -rf /var/lib/apt/lists/*

WORKDIR /app
COPY --from=build /app/sieve ./sieve
COPY run ./run

ENTRYPOINT ["/app/run"]
