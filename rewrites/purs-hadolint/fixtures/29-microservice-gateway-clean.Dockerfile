# syntax=docker/dockerfile:1.7
# Enterprise multi-stage platform service: edge-gateway v6.0.0
ARG BASE_OS=12-slim
ARG NODE_VER=20.14.0
ARG PY_VER=3.12.4
ARG GO_VER=1.22.5

FROM debian:${BASE_OS} AS edge-gateway-stage-1
SHELL ["/bin/bash", "-o", "pipefail", "-c"]
WORKDIR /opt/edge-gateway/stage1
LABEL org.opencontainers.image.title="edge-gateway" \
      org.opencontainers.image.version="6.0.0" \
      com.acme.component="edge-gateway-stage-1" \
      com.acme.port="8089"
ENV SERVICE_NAME=edge-gateway \
    SERVICE_VERSION=6.0.0 \
    STAGE_NUM=1 \
    PORT=8089 \
    TZ=UTC
RUN apt-get update && apt-get install -y --no-install-recommends \
        ca-certificates=20230311 \
        curl=7.88.1-10+deb12u5 \
        jq=1.6-2.1 \
        tini=0.19.0-1 \
    && rm -rf /var/lib/apt/lists/* \
    && mkdir -p /opt/edge-gateway/stage1/bin /opt/edge-gateway/stage1/etc
COPY config/edge-gateway.yaml /opt/edge-gateway/stage1/etc/edge-gateway.yaml
COPY scripts/check.sh /opt/edge-gateway/stage1/bin/check.sh
RUN echo "verified" | tee /tmp/verify.log \
    && chmod 0755 /opt/edge-gateway/stage1/bin/check.sh \
    && rm -f /tmp/verify.log

FROM debian:${BASE_OS} AS edge-gateway-stage-2
SHELL ["/bin/bash", "-o", "pipefail", "-c"]
WORKDIR /opt/edge-gateway/stage2
LABEL org.opencontainers.image.title="edge-gateway" \
      org.opencontainers.image.version="6.0.0" \
      com.acme.component="edge-gateway-stage-2" \
      com.acme.port="8089"
ENV SERVICE_NAME=edge-gateway \
    SERVICE_VERSION=6.0.0 \
    STAGE_NUM=2 \
    PORT=8089 \
    TZ=UTC
RUN apt-get update && apt-get install -y --no-install-recommends \
        ca-certificates=20230311 \
        curl=7.88.1-10+deb12u5 \
        jq=1.6-2.1 \
        tini=0.19.0-1 \
    && rm -rf /var/lib/apt/lists/* \
    && mkdir -p /opt/edge-gateway/stage2/bin /opt/edge-gateway/stage2/etc
COPY config/edge-gateway.yaml /opt/edge-gateway/stage2/etc/edge-gateway.yaml
COPY scripts/check.sh /opt/edge-gateway/stage2/bin/check.sh
RUN echo "verified" | tee /tmp/verify.log \
    && chmod 0755 /opt/edge-gateway/stage2/bin/check.sh \
    && rm -f /tmp/verify.log
COPY --from=edge-gateway-stage-1 /opt/edge-gateway/stage1/ /opt/edge-gateway/stage2/prev/

FROM debian:${BASE_OS} AS edge-gateway-stage-3
SHELL ["/bin/bash", "-o", "pipefail", "-c"]
WORKDIR /opt/edge-gateway/stage3
LABEL org.opencontainers.image.title="edge-gateway" \
      org.opencontainers.image.version="6.0.0" \
      com.acme.component="edge-gateway-stage-3" \
      com.acme.port="8089"
ENV SERVICE_NAME=edge-gateway \
    SERVICE_VERSION=6.0.0 \
    STAGE_NUM=3 \
    PORT=8089 \
    TZ=UTC
RUN apt-get update && apt-get install -y --no-install-recommends \
        ca-certificates=20230311 \
        curl=7.88.1-10+deb12u5 \
        jq=1.6-2.1 \
        tini=0.19.0-1 \
    && rm -rf /var/lib/apt/lists/* \
    && mkdir -p /opt/edge-gateway/stage3/bin /opt/edge-gateway/stage3/etc
COPY config/edge-gateway.yaml /opt/edge-gateway/stage3/etc/edge-gateway.yaml
COPY scripts/check.sh /opt/edge-gateway/stage3/bin/check.sh
RUN echo "verified" | tee /tmp/verify.log \
    && chmod 0755 /opt/edge-gateway/stage3/bin/check.sh \
    && rm -f /tmp/verify.log
COPY --from=edge-gateway-stage-2 /opt/edge-gateway/stage2/ /opt/edge-gateway/stage3/prev/

FROM debian:${BASE_OS} AS edge-gateway-stage-4
SHELL ["/bin/bash", "-o", "pipefail", "-c"]
WORKDIR /opt/edge-gateway/stage4
LABEL org.opencontainers.image.title="edge-gateway" \
      org.opencontainers.image.version="6.0.0" \
      com.acme.component="edge-gateway-stage-4" \
      com.acme.port="8089"
ENV SERVICE_NAME=edge-gateway \
    SERVICE_VERSION=6.0.0 \
    STAGE_NUM=4 \
    PORT=8089 \
    TZ=UTC
RUN apt-get update && apt-get install -y --no-install-recommends \
        ca-certificates=20230311 \
        curl=7.88.1-10+deb12u5 \
        jq=1.6-2.1 \
        tini=0.19.0-1 \
    && rm -rf /var/lib/apt/lists/* \
    && mkdir -p /opt/edge-gateway/stage4/bin /opt/edge-gateway/stage4/etc
COPY config/edge-gateway.yaml /opt/edge-gateway/stage4/etc/edge-gateway.yaml
COPY scripts/check.sh /opt/edge-gateway/stage4/bin/check.sh
RUN echo "verified" | tee /tmp/verify.log \
    && chmod 0755 /opt/edge-gateway/stage4/bin/check.sh \
    && rm -f /tmp/verify.log
COPY --from=edge-gateway-stage-3 /opt/edge-gateway/stage3/ /opt/edge-gateway/stage4/prev/

FROM debian:${BASE_OS} AS edge-gateway-stage-5
SHELL ["/bin/bash", "-o", "pipefail", "-c"]
WORKDIR /opt/edge-gateway/stage5
LABEL org.opencontainers.image.title="edge-gateway" \
      org.opencontainers.image.version="6.0.0" \
      com.acme.component="edge-gateway-stage-5" \
      com.acme.port="8089"
ENV SERVICE_NAME=edge-gateway \
    SERVICE_VERSION=6.0.0 \
    STAGE_NUM=5 \
    PORT=8089 \
    TZ=UTC
RUN apt-get update && apt-get install -y --no-install-recommends \
        ca-certificates=20230311 \
        curl=7.88.1-10+deb12u5 \
        jq=1.6-2.1 \
        tini=0.19.0-1 \
    && rm -rf /var/lib/apt/lists/* \
    && mkdir -p /opt/edge-gateway/stage5/bin /opt/edge-gateway/stage5/etc
COPY config/edge-gateway.yaml /opt/edge-gateway/stage5/etc/edge-gateway.yaml
COPY scripts/check.sh /opt/edge-gateway/stage5/bin/check.sh
RUN echo "verified" | tee /tmp/verify.log \
    && chmod 0755 /opt/edge-gateway/stage5/bin/check.sh \
    && rm -f /tmp/verify.log
COPY --from=edge-gateway-stage-4 /opt/edge-gateway/stage4/ /opt/edge-gateway/stage5/prev/

FROM debian:${BASE_OS} AS edge-gateway-stage-6
SHELL ["/bin/bash", "-o", "pipefail", "-c"]
WORKDIR /opt/edge-gateway/stage6
LABEL org.opencontainers.image.title="edge-gateway" \
      org.opencontainers.image.version="6.0.0" \
      com.acme.component="edge-gateway-stage-6" \
      com.acme.port="8089"
ENV SERVICE_NAME=edge-gateway \
    SERVICE_VERSION=6.0.0 \
    STAGE_NUM=6 \
    PORT=8089 \
    TZ=UTC
RUN apt-get update && apt-get install -y --no-install-recommends \
        ca-certificates=20230311 \
        curl=7.88.1-10+deb12u5 \
        jq=1.6-2.1 \
        tini=0.19.0-1 \
    && rm -rf /var/lib/apt/lists/* \
    && mkdir -p /opt/edge-gateway/stage6/bin /opt/edge-gateway/stage6/etc
COPY config/edge-gateway.yaml /opt/edge-gateway/stage6/etc/edge-gateway.yaml
COPY scripts/check.sh /opt/edge-gateway/stage6/bin/check.sh
RUN echo "verified" | tee /tmp/verify.log \
    && chmod 0755 /opt/edge-gateway/stage6/bin/check.sh \
    && rm -f /tmp/verify.log
COPY --from=edge-gateway-stage-5 /opt/edge-gateway/stage5/ /opt/edge-gateway/stage6/prev/

FROM debian:${BASE_OS} AS edge-gateway-stage-7
SHELL ["/bin/bash", "-o", "pipefail", "-c"]
WORKDIR /opt/edge-gateway/stage7
LABEL org.opencontainers.image.title="edge-gateway" \
      org.opencontainers.image.version="6.0.0" \
      com.acme.component="edge-gateway-stage-7" \
      com.acme.port="8089"
ENV SERVICE_NAME=edge-gateway \
    SERVICE_VERSION=6.0.0 \
    STAGE_NUM=7 \
    PORT=8089 \
    TZ=UTC
RUN apt-get update && apt-get install -y --no-install-recommends \
        ca-certificates=20230311 \
        curl=7.88.1-10+deb12u5 \
        jq=1.6-2.1 \
        tini=0.19.0-1 \
    && rm -rf /var/lib/apt/lists/* \
    && mkdir -p /opt/edge-gateway/stage7/bin /opt/edge-gateway/stage7/etc
COPY config/edge-gateway.yaml /opt/edge-gateway/stage7/etc/edge-gateway.yaml
COPY scripts/check.sh /opt/edge-gateway/stage7/bin/check.sh
RUN echo "verified" | tee /tmp/verify.log \
    && chmod 0755 /opt/edge-gateway/stage7/bin/check.sh \
    && rm -f /tmp/verify.log
COPY --from=edge-gateway-stage-6 /opt/edge-gateway/stage6/ /opt/edge-gateway/stage7/prev/

FROM debian:${BASE_OS} AS edge-gateway-stage-8
SHELL ["/bin/bash", "-o", "pipefail", "-c"]
WORKDIR /opt/edge-gateway/stage8
LABEL org.opencontainers.image.title="edge-gateway" \
      org.opencontainers.image.version="6.0.0" \
      com.acme.component="edge-gateway-stage-8" \
      com.acme.port="8089"
ENV SERVICE_NAME=edge-gateway \
    SERVICE_VERSION=6.0.0 \
    STAGE_NUM=8 \
    PORT=8089 \
    TZ=UTC
RUN apt-get update && apt-get install -y --no-install-recommends \
        ca-certificates=20230311 \
        curl=7.88.1-10+deb12u5 \
        jq=1.6-2.1 \
        tini=0.19.0-1 \
    && rm -rf /var/lib/apt/lists/* \
    && mkdir -p /opt/edge-gateway/stage8/bin /opt/edge-gateway/stage8/etc
COPY config/edge-gateway.yaml /opt/edge-gateway/stage8/etc/edge-gateway.yaml
COPY scripts/check.sh /opt/edge-gateway/stage8/bin/check.sh
RUN echo "verified" | tee /tmp/verify.log \
    && chmod 0755 /opt/edge-gateway/stage8/bin/check.sh \
    && rm -f /tmp/verify.log
COPY --from=edge-gateway-stage-7 /opt/edge-gateway/stage7/ /opt/edge-gateway/stage8/prev/

FROM debian:${BASE_OS} AS edge-gateway-stage-9
SHELL ["/bin/bash", "-o", "pipefail", "-c"]
WORKDIR /opt/edge-gateway/stage9
LABEL org.opencontainers.image.title="edge-gateway" \
      org.opencontainers.image.version="6.0.0" \
      com.acme.component="edge-gateway-stage-9" \
      com.acme.port="8089"
ENV SERVICE_NAME=edge-gateway \
    SERVICE_VERSION=6.0.0 \
    STAGE_NUM=9 \
    PORT=8089 \
    TZ=UTC
RUN apt-get update && apt-get install -y --no-install-recommends \
        ca-certificates=20230311 \
        curl=7.88.1-10+deb12u5 \
        jq=1.6-2.1 \
        tini=0.19.0-1 \
    && rm -rf /var/lib/apt/lists/* \
    && mkdir -p /opt/edge-gateway/stage9/bin /opt/edge-gateway/stage9/etc
COPY config/edge-gateway.yaml /opt/edge-gateway/stage9/etc/edge-gateway.yaml
COPY scripts/check.sh /opt/edge-gateway/stage9/bin/check.sh
RUN echo "verified" | tee /tmp/verify.log \
    && chmod 0755 /opt/edge-gateway/stage9/bin/check.sh \
    && rm -f /tmp/verify.log
COPY --from=edge-gateway-stage-8 /opt/edge-gateway/stage8/ /opt/edge-gateway/stage9/prev/

FROM debian:12-slim AS edge-gateway-final
WORKDIR /opt/edge-gateway
COPY --from=edge-gateway-stage-9 /opt/edge-gateway/stage9/ /opt/edge-gateway/
EXPOSE 8089/tcp
USER 10001:10001
HEALTHCHECK --interval=30s --timeout=5s CMD ["curl", "-fsS", "http://127.0.0.1/health"]
ENTRYPOINT ["/usr/bin/tini", "--", "/opt/edge-gateway/bin/check.sh"]
CMD ["--serve"]
