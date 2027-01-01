FROM ubuntu:24.04 AS build

ARG DEBIAN_FRONTEND=noninteractive
SHELL ["/bin/bash", "-o", "pipefail", "-c"]

RUN apt-get update && apt-get install -y --no-install-recommends \
    gcc \
    libc6-dev \
    python3 \
    python3-venv \
    && apt-get clean \
    && rm -rf /var/lib/apt/lists/*

WORKDIR /app

# Pin the compiler. Mojo makes breaking language changes between releases, and
# an unpinned install has broken this build repeatedly.
RUN python3 -m venv /opt/venv \
    && /opt/venv/bin/pip install --no-cache-dir mojo==1.3.0

ENV PATH="/opt/venv/bin:${PATH}"

COPY primesieve.mojo primesieve_wheel.mojo ./

RUN mojo build primesieve.mojo -o primesieve \
    && mojo build primesieve_wheel.mojo -o primesieve_wheel \
    && ./primesieve_wheel --validate

# The binaries need only some small libraries of the toolchain.
RUN mkdir lib \
    && ldd primesieve primesieve_wheel \
    | awk '$3 ~ "^/opt/venv/" { print $3 }' | sort -u \
    | xargs -I{} cp {} lib/

FROM ubuntu:24.04

WORKDIR /app

COPY --from=build /app/primesieve /app/primesieve_wheel ./
COPY --from=build /app/lib ./lib
COPY run.sh ./

ENV LD_LIBRARY_PATH=/app/lib

ENTRYPOINT ["./run.sh"]
