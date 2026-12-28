# syntax=docker/dockerfile:1.7
# Enterprise multi-stage platform service: auth-service v1.14.2
ARG BASE_OS=12-slim
ARG NODE_VER=20.14.0
ARG PY_VER=3.12.4
ARG GO_VER=1.22.5

FROM debian:${BASE_OS} AS auth-service-stage-1
SHELL ["/bin/bash", "-o", "pipefail", "-c"]
WORKDIR /opt/auth-service/stage1
LABEL org.opencontainers.image.title="auth-service" \
      org.opencontainers.image.version="1.14.2" \
      com.acme.component="auth-service-stage-1" \
      com.acme.port="8081"
ENV SERVICE_NAME=auth-service \
    SERVICE_VERSION=1.14.2 \
    STAGE_NUM=1 \
    PORT=8081 \
    TZ=UTC
RUN apt-get update && apt-get install -y --no-install-recommends \
        ca-certificates=20230311 \
        curl=7.88.1-10+deb12u5 \
        jq=1.6-2.1 \
        tini=0.19.0-1 \
    && rm -rf /var/lib/apt/lists/* \
    && mkdir -p /opt/auth-service/stage1/bin /opt/auth-service/stage1/etc
COPY config/auth-service.yaml /opt/auth-service/stage1/etc/auth-service.yaml
COPY scripts/check.sh /opt/auth-service/stage1/bin/check.sh
RUN echo "verified" | tee /tmp/verify.log \
    && chmod 0755 /opt/auth-service/stage1/bin/check.sh \
    && rm -f /tmp/verify.log

FROM debian:${BASE_OS} AS auth-service-stage-2
SHELL ["/bin/bash", "-o", "pipefail", "-c"]
WORKDIR /opt/auth-service/stage2
LABEL org.opencontainers.image.title="auth-service" \
      org.opencontainers.image.version="1.14.2" \
      com.acme.component="auth-service-stage-2" \
      com.acme.port="8081"
ENV SERVICE_NAME=auth-service \
    SERVICE_VERSION=1.14.2 \
    STAGE_NUM=2 \
    PORT=8081 \
    TZ=UTC
RUN apt-get update && apt-get install -y --no-install-recommends \
        ca-certificates=20230311 \
        curl=7.88.1-10+deb12u5 \
        jq=1.6-2.1 \
        tini=0.19.0-1 \
    && rm -rf /var/lib/apt/lists/* \
    && mkdir -p /opt/auth-service/stage2/bin /opt/auth-service/stage2/etc
COPY config/auth-service.yaml /opt/auth-service/stage2/etc/auth-service.yaml
COPY scripts/check.sh /opt/auth-service/stage2/bin/check.sh
RUN echo "verified" | tee /tmp/verify.log \
    && chmod 0755 /opt/auth-service/stage2/bin/check.sh \
    && rm -f /tmp/verify.log
COPY --from=auth-service-stage-1 /opt/auth-service/stage1/ /opt/auth-service/stage2/prev/

FROM debian:${BASE_OS} AS auth-service-stage-3
SHELL ["/bin/bash", "-o", "pipefail", "-c"]
WORKDIR /opt/auth-service/stage3
LABEL org.opencontainers.image.title="auth-service" \
      org.opencontainers.image.version="1.14.2" \
      com.acme.component="auth-service-stage-3" \
      com.acme.port="8081"
ENV SERVICE_NAME=auth-service \
    SERVICE_VERSION=1.14.2 \
    STAGE_NUM=3 \
    PORT=8081 \
    TZ=UTC
RUN apt-get update && apt-get install -y --no-install-recommends \
        ca-certificates=20230311 \
        curl=7.88.1-10+deb12u5 \
        jq=1.6-2.1 \
        tini=0.19.0-1 \
    && rm -rf /var/lib/apt/lists/* \
    && mkdir -p /opt/auth-service/stage3/bin /opt/auth-service/stage3/etc
COPY config/auth-service.yaml /opt/auth-service/stage3/etc/auth-service.yaml
COPY scripts/check.sh /opt/auth-service/stage3/bin/check.sh
RUN echo "verified" | tee /tmp/verify.log \
    && chmod 0755 /opt/auth-service/stage3/bin/check.sh \
    && rm -f /tmp/verify.log
COPY --from=auth-service-stage-2 /opt/auth-service/stage2/ /opt/auth-service/stage3/prev/

FROM debian:${BASE_OS} AS auth-service-stage-4
SHELL ["/bin/bash", "-o", "pipefail", "-c"]
WORKDIR /opt/auth-service/stage4
LABEL org.opencontainers.image.title="auth-service" \
      org.opencontainers.image.version="1.14.2" \
      com.acme.component="auth-service-stage-4" \
      com.acme.port="8081"
ENV SERVICE_NAME=auth-service \
    SERVICE_VERSION=1.14.2 \
    STAGE_NUM=4 \
    PORT=8081 \
    TZ=UTC
RUN apt-get update && apt-get install -y --no-install-recommends \
        ca-certificates=20230311 \
        curl=7.88.1-10+deb12u5 \
        jq=1.6-2.1 \
        tini=0.19.0-1 \
    && rm -rf /var/lib/apt/lists/* \
    && mkdir -p /opt/auth-service/stage4/bin /opt/auth-service/stage4/etc
COPY config/auth-service.yaml /opt/auth-service/stage4/etc/auth-service.yaml
COPY scripts/check.sh /opt/auth-service/stage4/bin/check.sh
RUN echo "verified" | tee /tmp/verify.log \
    && chmod 0755 /opt/auth-service/stage4/bin/check.sh \
    && rm -f /tmp/verify.log
COPY --from=auth-service-stage-3 /opt/auth-service/stage3/ /opt/auth-service/stage4/prev/

FROM debian:${BASE_OS} AS auth-service-stage-5
SHELL ["/bin/bash", "-o", "pipefail", "-c"]
WORKDIR /opt/auth-service/stage5
LABEL org.opencontainers.image.title="auth-service" \
      org.opencontainers.image.version="1.14.2" \
      com.acme.component="auth-service-stage-5" \
      com.acme.port="8081"
ENV SERVICE_NAME=auth-service \
    SERVICE_VERSION=1.14.2 \
    STAGE_NUM=5 \
    PORT=8081 \
    TZ=UTC
RUN apt-get update && apt-get install -y --no-install-recommends \
        ca-certificates=20230311 \
        curl=7.88.1-10+deb12u5 \
        jq=1.6-2.1 \
        tini=0.19.0-1 \
    && rm -rf /var/lib/apt/lists/* \
    && mkdir -p /opt/auth-service/stage5/bin /opt/auth-service/stage5/etc
COPY config/auth-service.yaml /opt/auth-service/stage5/etc/auth-service.yaml
COPY scripts/check.sh /opt/auth-service/stage5/bin/check.sh
RUN echo "verified" | tee /tmp/verify.log \
    && chmod 0755 /opt/auth-service/stage5/bin/check.sh \
    && rm -f /tmp/verify.log
COPY --from=auth-service-stage-4 /opt/auth-service/stage4/ /opt/auth-service/stage5/prev/

FROM debian:${BASE_OS} AS auth-service-stage-6
SHELL ["/bin/bash", "-o", "pipefail", "-c"]
WORKDIR /opt/auth-service/stage6
LABEL org.opencontainers.image.title="auth-service" \
      org.opencontainers.image.version="1.14.2" \
      com.acme.component="auth-service-stage-6" \
      com.acme.port="8081"
ENV SERVICE_NAME=auth-service \
    SERVICE_VERSION=1.14.2 \
    STAGE_NUM=6 \
    PORT=8081 \
    TZ=UTC
RUN apt-get update && apt-get install -y --no-install-recommends \
        ca-certificates=20230311 \
        curl=7.88.1-10+deb12u5 \
        jq=1.6-2.1 \
        tini=0.19.0-1 \
    && rm -rf /var/lib/apt/lists/* \
    && mkdir -p /opt/auth-service/stage6/bin /opt/auth-service/stage6/etc
COPY config/auth-service.yaml /opt/auth-service/stage6/etc/auth-service.yaml
COPY scripts/check.sh /opt/auth-service/stage6/bin/check.sh
RUN echo "verified" | tee /tmp/verify.log \
    && chmod 0755 /opt/auth-service/stage6/bin/check.sh \
    && rm -f /tmp/verify.log
COPY --from=auth-service-stage-5 /opt/auth-service/stage5/ /opt/auth-service/stage6/prev/

FROM debian:${BASE_OS} AS auth-service-stage-7
SHELL ["/bin/bash", "-o", "pipefail", "-c"]
WORKDIR /opt/auth-service/stage7
LABEL org.opencontainers.image.title="auth-service" \
      org.opencontainers.image.version="1.14.2" \
      com.acme.component="auth-service-stage-7" \
      com.acme.port="8081"
ENV SERVICE_NAME=auth-service \
    SERVICE_VERSION=1.14.2 \
    STAGE_NUM=7 \
    PORT=8081 \
    TZ=UTC
RUN apt-get update && apt-get install -y --no-install-recommends \
        ca-certificates=20230311 \
        curl=7.88.1-10+deb12u5 \
        jq=1.6-2.1 \
        tini=0.19.0-1 \
    && rm -rf /var/lib/apt/lists/* \
    && mkdir -p /opt/auth-service/stage7/bin /opt/auth-service/stage7/etc
COPY config/auth-service.yaml /opt/auth-service/stage7/etc/auth-service.yaml
COPY scripts/check.sh /opt/auth-service/stage7/bin/check.sh
RUN echo "verified" | tee /tmp/verify.log \
    && chmod 0755 /opt/auth-service/stage7/bin/check.sh \
    && rm -f /tmp/verify.log
COPY --from=auth-service-stage-6 /opt/auth-service/stage6/ /opt/auth-service/stage7/prev/

FROM debian:${BASE_OS} AS auth-service-stage-8
SHELL ["/bin/bash", "-o", "pipefail", "-c"]
WORKDIR /opt/auth-service/stage8
LABEL org.opencontainers.image.title="auth-service" \
      org.opencontainers.image.version="1.14.2" \
      com.acme.component="auth-service-stage-8" \
      com.acme.port="8081"
ENV SERVICE_NAME=auth-service \
    SERVICE_VERSION=1.14.2 \
    STAGE_NUM=8 \
    PORT=8081 \
    TZ=UTC
RUN apt-get update && apt-get install -y --no-install-recommends \
        ca-certificates=20230311 \
        curl=7.88.1-10+deb12u5 \
        jq=1.6-2.1 \
        tini=0.19.0-1 \
    && rm -rf /var/lib/apt/lists/* \
    && mkdir -p /opt/auth-service/stage8/bin /opt/auth-service/stage8/etc
COPY config/auth-service.yaml /opt/auth-service/stage8/etc/auth-service.yaml
COPY scripts/check.sh /opt/auth-service/stage8/bin/check.sh
RUN echo "verified" | tee /tmp/verify.log \
    && chmod 0755 /opt/auth-service/stage8/bin/check.sh \
    && rm -f /tmp/verify.log
COPY --from=auth-service-stage-7 /opt/auth-service/stage7/ /opt/auth-service/stage8/prev/

FROM debian:${BASE_OS} AS auth-service-stage-9
SHELL ["/bin/bash", "-o", "pipefail", "-c"]
WORKDIR /opt/auth-service/stage9
LABEL org.opencontainers.image.title="auth-service" \
      org.opencontainers.image.version="1.14.2" \
      com.acme.component="auth-service-stage-9" \
      com.acme.port="8081"
ENV SERVICE_NAME=auth-service \
    SERVICE_VERSION=1.14.2 \
    STAGE_NUM=9 \
    PORT=8081 \
    TZ=UTC
RUN apt-get update && apt-get install -y --no-install-recommends \
        ca-certificates=20230311 \
        curl=7.88.1-10+deb12u5 \
        jq=1.6-2.1 \
        tini=0.19.0-1 \
    && rm -rf /var/lib/apt/lists/* \
    && mkdir -p /opt/auth-service/stage9/bin /opt/auth-service/stage9/etc
COPY config/auth-service.yaml /opt/auth-service/stage9/etc/auth-service.yaml
COPY scripts/check.sh /opt/auth-service/stage9/bin/check.sh
RUN echo "verified" | tee /tmp/verify.log \
    && chmod 0755 /opt/auth-service/stage9/bin/check.sh \
    && rm -f /tmp/verify.log
COPY --from=auth-service-stage-8 /opt/auth-service/stage8/ /opt/auth-service/stage9/prev/

FROM debian:12-slim AS auth-service-final
WORKDIR /opt/auth-service
COPY --from=auth-service-stage-9 /opt/auth-service/stage9/ /opt/auth-service/
EXPOSE 8081/tcp
USER 10001:10001
HEALTHCHECK --interval=30s --timeout=5s CMD ["curl", "-fsS", "http://127.0.0.1/health"]
ENTRYPOINT ["/usr/bin/tini", "--", "/opt/auth-service/bin/check.sh"]
CMD ["--serve"]
