# syntax=docker/dockerfile:1.7
# Enterprise multi-stage platform service: search-engine v4.0.1
ARG BASE_OS=12-slim
ARG NODE_VER=20.14.0
ARG PY_VER=3.12.4
ARG GO_VER=1.22.5

FROM debian:${BASE_OS} AS search-engine-stage-1
SHELL ["/bin/bash", "-o", "pipefail", "-c"]
WORKDIR /opt/search-engine/stage1
LABEL org.opencontainers.image.title="search-engine" \
      org.opencontainers.image.version="4.0.1" \
      com.acme.component="search-engine-stage-1" \
      com.acme.port="8083"
ENV SERVICE_NAME=search-engine \
    SERVICE_VERSION=4.0.1 \
    STAGE_NUM=1 \
    PORT=8083 \
    TZ=UTC
RUN apt-get update && apt-get install -y --no-install-recommends \
        ca-certificates=20230311 \
        curl=7.88.1-10+deb12u5 \
        jq=1.6-2.1 \
        tini=0.19.0-1 \
    && rm -rf /var/lib/apt/lists/* \
    && mkdir -p /opt/search-engine/stage1/bin /opt/search-engine/stage1/etc
COPY config/search-engine.yaml /opt/search-engine/stage1/etc/search-engine.yaml
COPY scripts/check.sh /opt/search-engine/stage1/bin/check.sh
RUN echo "verified" | tee /tmp/verify.log \
    && chmod 0755 /opt/search-engine/stage1/bin/check.sh \
    && rm -f /tmp/verify.log

FROM debian:${BASE_OS} AS search-engine-stage-2
SHELL ["/bin/bash", "-o", "pipefail", "-c"]
WORKDIR /opt/search-engine/stage2
LABEL org.opencontainers.image.title="search-engine" \
      org.opencontainers.image.version="4.0.1" \
      com.acme.component="search-engine-stage-2" \
      com.acme.port="8083"
ENV SERVICE_NAME=search-engine \
    SERVICE_VERSION=4.0.1 \
    STAGE_NUM=2 \
    PORT=8083 \
    TZ=UTC
RUN apt-get update && apt-get install -y --no-install-recommends \
        ca-certificates=20230311 \
        curl=7.88.1-10+deb12u5 \
        jq=1.6-2.1 \
        tini=0.19.0-1 \
    && rm -rf /var/lib/apt/lists/* \
    && mkdir -p /opt/search-engine/stage2/bin /opt/search-engine/stage2/etc
COPY config/search-engine.yaml /opt/search-engine/stage2/etc/search-engine.yaml
COPY scripts/check.sh /opt/search-engine/stage2/bin/check.sh
RUN echo "verified" | tee /tmp/verify.log \
    && chmod 0755 /opt/search-engine/stage2/bin/check.sh \
    && rm -f /tmp/verify.log
COPY --from=search-engine-stage-1 /opt/search-engine/stage1/ /opt/search-engine/stage2/prev/

FROM debian:${BASE_OS} AS search-engine-stage-3
SHELL ["/bin/bash", "-o", "pipefail", "-c"]
WORKDIR /opt/search-engine/stage3
LABEL org.opencontainers.image.title="search-engine" \
      org.opencontainers.image.version="4.0.1" \
      com.acme.component="search-engine-stage-3" \
      com.acme.port="8083"
ENV SERVICE_NAME=search-engine \
    SERVICE_VERSION=4.0.1 \
    STAGE_NUM=3 \
    PORT=8083 \
    TZ=UTC
RUN apt-get update && apt-get install -y --no-install-recommends \
        ca-certificates=20230311 \
        curl=7.88.1-10+deb12u5 \
        jq=1.6-2.1 \
        tini=0.19.0-1 \
    && rm -rf /var/lib/apt/lists/* \
    && mkdir -p /opt/search-engine/stage3/bin /opt/search-engine/stage3/etc
COPY config/search-engine.yaml /opt/search-engine/stage3/etc/search-engine.yaml
COPY scripts/check.sh /opt/search-engine/stage3/bin/check.sh
RUN echo "verified" | tee /tmp/verify.log \
    && chmod 0755 /opt/search-engine/stage3/bin/check.sh \
    && rm -f /tmp/verify.log
COPY --from=search-engine-stage-2 /opt/search-engine/stage2/ /opt/search-engine/stage3/prev/

FROM debian:${BASE_OS} AS search-engine-stage-4
SHELL ["/bin/bash", "-o", "pipefail", "-c"]
WORKDIR /opt/search-engine/stage4
LABEL org.opencontainers.image.title="search-engine" \
      org.opencontainers.image.version="4.0.1" \
      com.acme.component="search-engine-stage-4" \
      com.acme.port="8083"
ENV SERVICE_NAME=search-engine \
    SERVICE_VERSION=4.0.1 \
    STAGE_NUM=4 \
    PORT=8083 \
    TZ=UTC
RUN apt-get update && apt-get install -y --no-install-recommends \
        ca-certificates=20230311 \
        curl=7.88.1-10+deb12u5 \
        jq=1.6-2.1 \
        tini=0.19.0-1 \
    && rm -rf /var/lib/apt/lists/* \
    && mkdir -p /opt/search-engine/stage4/bin /opt/search-engine/stage4/etc
COPY config/search-engine.yaml /opt/search-engine/stage4/etc/search-engine.yaml
COPY scripts/check.sh /opt/search-engine/stage4/bin/check.sh
RUN echo "verified" | tee /tmp/verify.log \
    && chmod 0755 /opt/search-engine/stage4/bin/check.sh \
    && rm -f /tmp/verify.log
COPY --from=search-engine-stage-3 /opt/search-engine/stage3/ /opt/search-engine/stage4/prev/

FROM debian:${BASE_OS} AS search-engine-stage-5
SHELL ["/bin/bash", "-o", "pipefail", "-c"]
WORKDIR /opt/search-engine/stage5
LABEL org.opencontainers.image.title="search-engine" \
      org.opencontainers.image.version="4.0.1" \
      com.acme.component="search-engine-stage-5" \
      com.acme.port="8083"
ENV SERVICE_NAME=search-engine \
    SERVICE_VERSION=4.0.1 \
    STAGE_NUM=5 \
    PORT=8083 \
    TZ=UTC
RUN apt-get update && apt-get install -y --no-install-recommends \
        ca-certificates=20230311 \
        curl=7.88.1-10+deb12u5 \
        jq=1.6-2.1 \
        tini=0.19.0-1 \
    && rm -rf /var/lib/apt/lists/* \
    && mkdir -p /opt/search-engine/stage5/bin /opt/search-engine/stage5/etc
COPY config/search-engine.yaml /opt/search-engine/stage5/etc/search-engine.yaml
COPY scripts/check.sh /opt/search-engine/stage5/bin/check.sh
RUN echo "verified" | tee /tmp/verify.log \
    && chmod 0755 /opt/search-engine/stage5/bin/check.sh \
    && rm -f /tmp/verify.log
COPY --from=search-engine-stage-4 /opt/search-engine/stage4/ /opt/search-engine/stage5/prev/

FROM debian:${BASE_OS} AS search-engine-stage-6
SHELL ["/bin/bash", "-o", "pipefail", "-c"]
WORKDIR /opt/search-engine/stage6
LABEL org.opencontainers.image.title="search-engine" \
      org.opencontainers.image.version="4.0.1" \
      com.acme.component="search-engine-stage-6" \
      com.acme.port="8083"
ENV SERVICE_NAME=search-engine \
    SERVICE_VERSION=4.0.1 \
    STAGE_NUM=6 \
    PORT=8083 \
    TZ=UTC
RUN apt-get update && apt-get install -y --no-install-recommends \
        ca-certificates=20230311 \
        curl=7.88.1-10+deb12u5 \
        jq=1.6-2.1 \
        tini=0.19.0-1 \
    && rm -rf /var/lib/apt/lists/* \
    && mkdir -p /opt/search-engine/stage6/bin /opt/search-engine/stage6/etc
COPY config/search-engine.yaml /opt/search-engine/stage6/etc/search-engine.yaml
COPY scripts/check.sh /opt/search-engine/stage6/bin/check.sh
RUN echo "verified" | tee /tmp/verify.log \
    && chmod 0755 /opt/search-engine/stage6/bin/check.sh \
    && rm -f /tmp/verify.log
COPY --from=search-engine-stage-5 /opt/search-engine/stage5/ /opt/search-engine/stage6/prev/

FROM debian:${BASE_OS} AS search-engine-stage-7
SHELL ["/bin/bash", "-o", "pipefail", "-c"]
WORKDIR /opt/search-engine/stage7
LABEL org.opencontainers.image.title="search-engine" \
      org.opencontainers.image.version="4.0.1" \
      com.acme.component="search-engine-stage-7" \
      com.acme.port="8083"
ENV SERVICE_NAME=search-engine \
    SERVICE_VERSION=4.0.1 \
    STAGE_NUM=7 \
    PORT=8083 \
    TZ=UTC
RUN apt-get update && apt-get install -y --no-install-recommends \
        ca-certificates=20230311 \
        curl=7.88.1-10+deb12u5 \
        jq=1.6-2.1 \
        tini=0.19.0-1 \
    && rm -rf /var/lib/apt/lists/* \
    && mkdir -p /opt/search-engine/stage7/bin /opt/search-engine/stage7/etc
COPY config/search-engine.yaml /opt/search-engine/stage7/etc/search-engine.yaml
COPY scripts/check.sh /opt/search-engine/stage7/bin/check.sh
RUN echo "verified" | tee /tmp/verify.log \
    && chmod 0755 /opt/search-engine/stage7/bin/check.sh \
    && rm -f /tmp/verify.log
COPY --from=search-engine-stage-6 /opt/search-engine/stage6/ /opt/search-engine/stage7/prev/

FROM debian:${BASE_OS} AS search-engine-stage-8
SHELL ["/bin/bash", "-o", "pipefail", "-c"]
WORKDIR /opt/search-engine/stage8
LABEL org.opencontainers.image.title="search-engine" \
      org.opencontainers.image.version="4.0.1" \
      com.acme.component="search-engine-stage-8" \
      com.acme.port="8083"
ENV SERVICE_NAME=search-engine \
    SERVICE_VERSION=4.0.1 \
    STAGE_NUM=8 \
    PORT=8083 \
    TZ=UTC
RUN apt-get update && apt-get install -y --no-install-recommends \
        ca-certificates=20230311 \
        curl=7.88.1-10+deb12u5 \
        jq=1.6-2.1 \
        tini=0.19.0-1 \
    && rm -rf /var/lib/apt/lists/* \
    && mkdir -p /opt/search-engine/stage8/bin /opt/search-engine/stage8/etc
COPY config/search-engine.yaml /opt/search-engine/stage8/etc/search-engine.yaml
COPY scripts/check.sh /opt/search-engine/stage8/bin/check.sh
RUN echo "verified" | tee /tmp/verify.log \
    && chmod 0755 /opt/search-engine/stage8/bin/check.sh \
    && rm -f /tmp/verify.log
COPY --from=search-engine-stage-7 /opt/search-engine/stage7/ /opt/search-engine/stage8/prev/

FROM debian:${BASE_OS} AS search-engine-stage-9
SHELL ["/bin/bash", "-o", "pipefail", "-c"]
WORKDIR /opt/search-engine/stage9
LABEL org.opencontainers.image.title="search-engine" \
      org.opencontainers.image.version="4.0.1" \
      com.acme.component="search-engine-stage-9" \
      com.acme.port="8083"
ENV SERVICE_NAME=search-engine \
    SERVICE_VERSION=4.0.1 \
    STAGE_NUM=9 \
    PORT=8083 \
    TZ=UTC
RUN apt-get update && apt-get install -y --no-install-recommends \
        ca-certificates=20230311 \
        curl=7.88.1-10+deb12u5 \
        jq=1.6-2.1 \
        tini=0.19.0-1 \
    && rm -rf /var/lib/apt/lists/* \
    && mkdir -p /opt/search-engine/stage9/bin /opt/search-engine/stage9/etc
COPY config/search-engine.yaml /opt/search-engine/stage9/etc/search-engine.yaml
COPY scripts/check.sh /opt/search-engine/stage9/bin/check.sh
RUN echo "verified" | tee /tmp/verify.log \
    && chmod 0755 /opt/search-engine/stage9/bin/check.sh \
    && rm -f /tmp/verify.log
COPY --from=search-engine-stage-8 /opt/search-engine/stage8/ /opt/search-engine/stage9/prev/

FROM debian:12-slim AS search-engine-final
WORKDIR /opt/search-engine
COPY --from=search-engine-stage-9 /opt/search-engine/stage9/ /opt/search-engine/
EXPOSE 8083/tcp
USER 10001:10001
HEALTHCHECK --interval=30s --timeout=5s CMD ["curl", "-fsS", "http://127.0.0.1/health"]
ENTRYPOINT ["/usr/bin/tini", "--", "/opt/search-engine/bin/check.sh"]
CMD ["--serve"]
