FROM rust:1.99-slim-trixie AS build
WORKDIR /app
COPY . .
RUN cargo test --locked --offline && cargo build --release --locked --offline

FROM debian:trixie-slim
WORKDIR /app
COPY --from=build /app/target/release/rob-p-batched-sieve .
COPY run.sh .
ENTRYPOINT ["./run.sh"]
