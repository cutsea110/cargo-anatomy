# syntax=docker/dockerfile:1

# Stage 1: build
# Use the slim Debian image. Buildx will pull the correct variant for the
# requested architecture so multi-arch images still work.
FROM rust:1.99-slim-trixie AS builder

WORKDIR /app

# Cache dependencies
COPY Cargo.toml Cargo.lock ./
COPY cargo-anatomy/Cargo.toml cargo-anatomy/Cargo.toml
# Prefetch dependencies so later stages can leverage Docker layer caching.
# Stub sources let Cargo auto-discover targets before the real code is copied.
RUN mkdir -p cargo-anatomy/src \
    && touch cargo-anatomy/src/lib.rs cargo-anatomy/src/main.rs \
    && cargo fetch --locked --manifest-path cargo-anatomy/Cargo.toml
COPY . .
RUN cargo install --locked --path cargo-anatomy --root /usr/local \
    && strip /usr/local/bin/cargo-anatomy \
    && cp "$(rustup which cargo)" /usr/local/bin/cargo
# Cargo needs rustc to resolve dependencies and cargo-anatomy asks it for the
# host cfg values. Keep the toolchain layout so rustc finds its libraries, and
# add zlib, which the compiler libraries need and the runtime image lacks.
RUN toolchain="$(dirname "$(dirname "$(rustup which rustc)")")" \
    && mkdir -p /opt/rustc/bin /opt/rustc/lib \
    && cp "$toolchain/bin/rustc" /opt/rustc/bin/ \
    && cp -a "$toolchain"/lib/*.so* /opt/rustc/lib/ \
    && cp -L "$(ldconfig -p | awk '$1 == "libz.so.1" { print $NF; exit }')" /opt/rustc/lib/

# Stage 2: package
FROM gcr.io/distroless/cc-debian13 AS runtime
COPY --from=builder /usr/local/bin/cargo-anatomy /usr/local/bin/
COPY --from=builder /usr/local/bin/cargo /usr/local/bin/
COPY --from=builder /opt/rustc /usr/local/rustc
ENV CARGO=/usr/local/bin/cargo
ENV RUSTC=/usr/local/rustc/bin/rustc
WORKDIR /work
ENTRYPOINT ["/usr/local/bin/cargo-anatomy"]
