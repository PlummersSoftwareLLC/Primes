FROM ubuntu:24.04

RUN apt-get update && apt-get -y install make gfortran \
    && apt-get clean \
    && rm -rf /var/lib/apt/lists/*

WORKDIR /opt/app
COPY Makefile *.f08 ./
COPY fanch84103/*.f90 ./fanch84103/

RUN make all

ENTRYPOINT [ "make", "run" ]
