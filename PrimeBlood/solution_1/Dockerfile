FROM ubuntu:24.04 AS base
RUN apt-get update \
    && apt-get install -y --no-install-recommends clang libc6-dev \
    && rm -rf /var/lib/apt/lists/*
ENV BLOOD_TOOLCHAIN=local BLOOD_JOBS=4 BLOOD_THREADS=4 BLOOD_OBJ_CACHE=0

FROM base AS bootstrap
RUN apt-get update \
    && apt-get install -y --no-install-recommends ca-certificates curl jq \
    && rm -rf /var/lib/apt/lists/*

# Omit upstream test modules to reduce memory during self-compilation.
# The pinned source tree includes Blood's own seed manifest and SHA-256 verifier.
WORKDIR /source
RUN curl -fsSL --retry 3 https://codeload.github.com/anomalyco/blood/tar.gz/refs/tags/v0.0.26 -o source.tar.gz \
    && echo '9f8c3d6cc20dab58c10172449c97c37328db9f6a08522da2ee43ab48b96d862b  source.tar.gz' | sha256sum -c - \
    && tar -xzf source.tar.gz --strip-components=1 --exclude='*_tests.blood' \
    && sh tools/stage-bootstrap-ws.sh /compiler
ARG TARGETARCH
RUN case "$TARGETARCH" in \
      amd64) platform=linux-x86_64 ;; \
      arm64) platform=linux-arm64 ;; \
      *) exit 1 ;; \
    esac && BLOOD_SEED_DIR=/seed bash .github/release/seed.sh "$platform"

# Use the v0.0.25 seed only for the compiler. Read std from source in both steps.
WORKDIR /compiler
ENV BLOOD_STD_STORE=0 MALLOC_ARENA_MAX=2
RUN mkdir /opt/blood \
    && BLOOD_RT_NOCACHE=1 /seed/blood --self-profile build --opt 0 blood.drive.main -o /opt/blood/blood \
    && /opt/blood/blood --version
RUN /opt/blood/blood build --std-store /opt/blood/std-store

FROM base AS build
COPY --from=bootstrap /opt/blood /opt/blood
ENV PATH="/opt/blood:${PATH}" BLOOD_STD_STORE=/opt/blood/std-store
WORKDIR /solution
COPY package.blood ./
COPY src/ ./src/
RUN blood test --engine native && blood build --release -o /primeblood

FROM ubuntu:24.04
COPY --from=build /primeblood /usr/local/bin/primeblood
ENTRYPOINT ["/usr/local/bin/primeblood"]
