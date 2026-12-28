# syntax=docker/dockerfile:1.7
# Production Debian multi-stage API service (clean best practices)
ARG DEBIAN_VERSION=12-slim
ARG GO_VERSION=1.22.5

FROM golang:${GO_VERSION}-bookworm AS builder
SHELL ["/bin/bash", "-o", "pipefail", "-c"]
WORKDIR /src/api

LABEL org.opencontainers.image.title="billing-api" \
      org.opencontainers.image.version="2.4.1" \
      org.opencontainers.image.vendor="acme-cloud" \
      org.opencontainers.image.source="https://github.com/acme/billing-api"

ENV CGO_ENABLED=0 \
    GOOS=linux \
    GOARCH=amd64 \
    GOPROXY=https://proxy.golang.org,direct

RUN apt-get update && apt-get install -y --no-install-recommends \
        ca-certificates=20230311 \
        git=1:2.39.2-1.1 \
        make=4.3-4.1 \
    && rm -rf /var/lib/apt/lists/*

COPY go.mod go.sum /src/api/
RUN go mod download && go mod verify

COPY cmd/ /src/api/cmd/
COPY internal/ /src/api/internal/
COPY pkg/ /src/api/pkg/

RUN go build -trimpath -ldflags="-s -w" -o /out/billing-api ./cmd/billing-api \
    && sha256sum /out/billing-api | tee /out/billing-api.sha256

FROM debian:${DEBIAN_VERSION} AS runtime-base
SHELL ["/bin/bash", "-o", "pipefail", "-c"]
WORKDIR /opt/billing

RUN apt-get update && apt-get install -y --no-install-recommends \
        ca-certificates=20230311 \
        tzdata=2024a-0+deb12u1 \
        curl=7.88.1-10+deb12u5 \
    && rm -rf /var/lib/apt/lists/* \
    && groupadd -g 10001 billing \
    && useradd -l -u 10001 -g billing -s /usr/sbin/nologin -M billing

FROM runtime-base AS production
WORKDIR /opt/billing

LABEL com.acme.service="billing-api" \
      com.acme.tier="backend" \
      com.acme.owner="platform-eng"

COPY --from=builder --chown=10001:10001 /out/billing-api /opt/billing/billing-api
COPY --from=builder --chown=10001:10001 /out/billing-api.sha256 /opt/billing/billing-api.sha256
COPY --chown=10001:10001 config/prod.yaml /opt/billing/config/prod.yaml

ENV APP_ENV=production \
    LOG_FORMAT=json \
    HTTP_ADDR=:8080 \
    METRICS_ADDR=:9090

EXPOSE 8080/tcp 9090/tcp
VOLUME ["/var/log/billing"]
STOPSIGNAL SIGTERM
HEALTHCHECK --interval=30s --timeout=5s --start-period=10s --retries=3 \
    CMD ["curl", "-fsS", "http://127.0.0.1:8080/healthz"]

USER 10001:10001
ENTRYPOINT ["/opt/billing/billing-api"]
CMD ["--config", "/opt/billing/config/prod.yaml"]
