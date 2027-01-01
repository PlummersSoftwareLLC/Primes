FROM ubuntu:24.04 AS build

RUN apt-get update && apt-get install -y --no-install-recommends \
    ca-certificates curl git xz-utils && rm -rf /var/lib/apt/lists/*

RUN set -eu; \
    case "$(dpkg --print-architecture)" in \
        amd64) arch=x86_64; sha=02aa270f183da276e5b5920b1dac44a63f1a49e55050ebde3aecc9eb82f93239 ;; \
        arm64) arch=aarch64; sha=958ed7d1e00d0ea76590d27666efbf7a932281b3d7ba0c6b01b0ff26498f667f ;; \
        *) exit 1 ;; \
    esac; \
    curl -fsSL --retry 3 "https://ziglang.org/download/0.15.2/zig-${arch}-linux-0.15.2.tar.xz" -o /tmp/zig.tar.xz; \
    echo "$sha  /tmp/zig.tar.xz" | sha256sum -c -; \
    mkdir /opt/zig; \
    tar -xJf /tmp/zig.tar.xz -C /opt/zig --strip-components=1; \
    rm /tmp/zig.tar.xz

ENV PATH="/opt/zig:/koru/zig-out/bin:${PATH}" KORU_STDLIB=/koru/koru_std KORU_ZIG=/opt/zig/zig
WORKDIR /koru
RUN git init -q && git fetch --depth 1 https://github.com/korulang/koru.git bca98d7beb6c356bbff3d38cb55957bfdac521c3 \
    && git checkout -q --detach FETCH_HEAD && zig build && koruc --build-info

WORKDIR /work
COPY faithful.k .
RUN koruc build faithful.k -OReleaseFast

FROM ubuntu:24.04
COPY --from=build /work/a.out /usr/local/bin/sieve
ENTRYPOINT ["/usr/local/bin/sieve"]
CMD ["1000000"]
