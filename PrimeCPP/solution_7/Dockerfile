FROM gcc:14.4.0-trixie@sha256:5a07fd96b737548c7e4a006560bbec0b7b9ee49903d23b25d0241def7d372567 AS build
WORKDIR /opt/app
COPY PrimeProduct.cpp observer.cpp dynamic-affinity.hpp entry-topology.hpp build.sh ./
RUN sh build.sh

FROM debian:trixie-slim@sha256:faa19aad47c2bab02ff384beff2e98af8a452d6a089015a639b502e123d48979
COPY --from=build /opt/app/PrimeProduct /usr/local/bin/PrimeProduct
USER 65534:65534
ENTRYPOINT ["/usr/local/bin/PrimeProduct"]
