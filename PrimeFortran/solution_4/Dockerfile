FROM ubuntu:24.04

RUN apt-get update && apt-get -y install --no-install-recommends make gfortran \
    && apt-get clean \
    && rm -rf /var/lib/apt/lists/*

WORKDIR /opt/app
COPY Makefile ./
COPY src/*.f90 ./src/
COPY tools/*.f90 ./tools/

RUN make all

ENTRYPOINT [ "./primes" ]
