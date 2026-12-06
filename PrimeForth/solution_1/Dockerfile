FROM alpine:3.24 AS build

ARG GFORTH_VERSION=1.0.2
ARG GFORTH_SHA256=4e7573845cdf3af71df6103040ec9e54eddf71adbb744a51e75bc0d644ddbd7e

RUN apk add --no-cache build-base m4 libtool libffi-dev

WORKDIR /tmp
ADD https://www.complang.tuwien.ac.at/forth/gforth/gforth-${GFORTH_VERSION}.tar.xz gforth.tar.xz
RUN echo "${GFORTH_SHA256}  gforth.tar.xz" | sha256sum -c - \
    && tar xJf gforth.tar.xz

WORKDIR /tmp/gforth-${GFORTH_VERSION}
RUN ./configure --prefix=/usr/local \
    && make \
    && make install

FROM alpine:3.24

RUN apk add --no-cache libltdl libffi

COPY --from=build /usr/local /usr/local

WORKDIR /opt/app

COPY prime-bitarray.fs prime-bytearray.fs run.sh ./

ENTRYPOINT [ "sh", "run.sh" ]
