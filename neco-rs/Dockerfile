FROM docker.io/library/rust:1.100.1-slim-bookworm AS compiler
WORKDIR /felis
COPY Cargo.toml Cargo.lock ./
COPY neco-rs/ neco-rs/
RUN cargo build --frozen --release -p neco-rs

FROM docker.io/library/debian:trixie-slim
WORKDIR /felis
COPY --from=compiler /felis/target/release/neco-rs /usr/local/bin/
COPY std/ std/
ENTRYPOINT ["neco-rs"]
