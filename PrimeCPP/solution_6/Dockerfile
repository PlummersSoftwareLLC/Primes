FROM gcc:15-bookworm AS build

WORKDIR /opt/app
RUN git clone --filter=blob:none --sparse https://github.com/j6c-001/L01Q.git /opt/l01q \
    && git -C /opt/l01q sparse-checkout set include \
    && git -C /opt/l01q checkout f3e0764
COPY PrimeL01Q.cpp .
RUN g++ -O3 -march=native -std=c++23 -Wall -Wextra -Wpedantic \
    -static-libstdc++ -static-libgcc \
    -I/opt/l01q/include -pthread PrimeL01Q.cpp -o PrimeL01Q

FROM debian:bookworm-slim
WORKDIR /opt/app
COPY --from=build /opt/app/PrimeL01Q /opt/app/PrimeL01Q
ENTRYPOINT ["./PrimeL01Q"]
