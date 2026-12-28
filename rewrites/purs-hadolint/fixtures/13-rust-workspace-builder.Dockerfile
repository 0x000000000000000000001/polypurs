# Multi-stage Rust workspace with platform flags and copy-root check
FROM --platform=$BUILDPLATFORM rust:1.79-bookworm AS planner
WORKDIR /build
RUN cargo --version

FROM --platform=$TARGETPLATFORM rust:1.79-bookworm AS redundant-plat
WORKDIR /build
COPY Cargo.toml Cargo.lock /build/

FROM --platform=linux/amd64 debian:12-slim AS hardcoded-plat
WORKDIR /srv
COPY --from=planner / /
COPY --from=planner /build/Cargo.toml /srv/Cargo.toml

USER 1000
CMD ["/bin/true"]
