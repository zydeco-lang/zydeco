FROM rust:latest
# Node 24 runs the WebAssembly host in end-to-end tests; wasm32-wasip1 links standalone WASI modules.
COPY --from=node:24-bookworm-slim /usr/local/bin/node /usr/local/bin/node
RUN rustup target add wasm32-wasip1 \
    && apt-get update \
    && apt-get install -y --no-install-recommends binutils \
    && rm -rf /var/lib/apt/lists/*

WORKDIR /usr/src/zydeco
COPY . .

RUN cargo build --release
RUN cargo test-all --release
RUN cargo test-doc-all --release

ENV PATH="/usr/src/zydeco/target/release:$PATH"
