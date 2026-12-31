FROM gcc:15-bookworm AS build

WORKDIR /opt/app
RUN git clone https://github.com/j6c-001/L0.git /opt/l0 \
    && git -C /opt/l0 checkout 5ef58dc
COPY PrimeL0.cpp .
RUN g++ -O3 -march=native -std=c++23 -Wall -Wextra -Wpedantic \
    -static-libstdc++ -static-libgcc \
    -I/opt/l0/include -pthread PrimeL0.cpp -o PrimeL0

FROM debian:bookworm-slim
WORKDIR /opt/app
COPY --from=build /opt/app/PrimeL0 /opt/app/PrimeL0
ENTRYPOINT ["./PrimeL0"]
