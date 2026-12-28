# syntax=docker/dockerfile:1.7
# Enterprise multi-stage platform service: cron-scheduler v0.19.2
ARG BASE_OS=12-slim
ARG NODE_VER=20.14.0
ARG PY_VER=3.12.4
ARG GO_VER=1.22.5

FROM debian:${BASE_OS} AS cron-scheduler-stage-1
SHELL ["/bin/bash", "-o", "pipefail", "-c"]
WORKDIR /opt/cron-scheduler/stage1
LABEL org.opencontainers.image.title="cron-scheduler" \
      org.opencontainers.image.version="0.19.2" \
      com.acme.component="cron-scheduler-stage-1" \
      com.acme.port="8090"
ENV SERVICE_NAME=cron-scheduler \
    SERVICE_VERSION=0.19.2 \
    STAGE_NUM=1 \
    PORT=8090 \
    TZ=UTC
RUN apt-get update && apt-get install curl jq
RUN cd /tmp && echo "stage 1 prep"
COPY a.conf b.conf /opt/cron-scheduler/stage1
COPY scripts/run.sh /opt/cron-scheduler/stage1/run.sh

FROM debian:${BASE_OS} AS cron-scheduler-stage-2
SHELL ["/bin/bash", "-o", "pipefail", "-c"]
WORKDIR /opt/cron-scheduler/stage2
LABEL org.opencontainers.image.title="cron-scheduler" \
      org.opencontainers.image.version="0.19.2" \
      com.acme.component="cron-scheduler-stage-2" \
      com.acme.port="8090"
ENV SERVICE_NAME=cron-scheduler \
    SERVICE_VERSION=0.19.2 \
    STAGE_NUM=2 \
    PORT=8090 \
    TZ=UTC
RUN pip install --no-cache-dir requests==2.32.3 flask
RUN npm install lodash
RUN wget https://example.com/pkg.tar.gz -O /tmp/pkg.tar.gz
COPY scripts/run.sh /opt/cron-scheduler/stage2/run.sh
COPY --from=cron-scheduler-stage-1 /opt/cron-scheduler/stage1/ /opt/cron-scheduler/stage2/prev/

FROM debian:${BASE_OS} AS cron-scheduler-stage-3
SHELL ["/bin/bash", "-o", "pipefail", "-c"]
WORKDIR /opt/cron-scheduler/stage3
LABEL org.opencontainers.image.title="cron-scheduler" \
      org.opencontainers.image.version="0.19.2" \
      com.acme.component="cron-scheduler-stage-3" \
      com.acme.port="8090"
ENV SERVICE_NAME=cron-scheduler \
    SERVICE_VERSION=0.19.2 \
    STAGE_NUM=3 \
    PORT=8090 \
    TZ=UTC
RUN apk add --no-cache curl
RUN yarn install --frozen-lockfile
RUN gem install rake
COPY scripts/run.sh /opt/cron-scheduler/stage3/run.sh
COPY --from=cron-scheduler-stage-2 /opt/cron-scheduler/stage2/ /opt/cron-scheduler/stage3/prev/

FROM debian:${BASE_OS} AS cron-scheduler-stage-4
SHELL ["/bin/bash", "-o", "pipefail", "-c"]
WORKDIR /opt/cron-scheduler/stage4
LABEL org.opencontainers.image.title="cron-scheduler" \
      org.opencontainers.image.version="0.19.2" \
      com.acme.component="cron-scheduler-stage-4" \
      com.acme.port="8090"
ENV SERVICE_NAME=cron-scheduler \
    SERVICE_VERSION=0.19.2 \
    STAGE_NUM=4 \
    PORT=8090 \
    TZ=UTC
RUN composer require symfony/http-foundation
RUN pecl install igbinary
RUN go install github.com/acme/tool
COPY scripts/run.sh /opt/cron-scheduler/stage4/run.sh
COPY --from=cron-scheduler-stage-3 /opt/cron-scheduler/stage3/ /opt/cron-scheduler/stage4/prev/

FROM debian:${BASE_OS} AS cron-scheduler-stage-5
SHELL ["/bin/bash", "-o", "pipefail", "-c"]
WORKDIR /opt/cron-scheduler/stage5
LABEL org.opencontainers.image.title="cron-scheduler" \
      org.opencontainers.image.version="0.19.2" \
      com.acme.component="cron-scheduler-stage-5" \
      com.acme.port="8090"
ENV SERVICE_NAME=cron-scheduler \
    SERVICE_VERSION=0.19.2 \
    STAGE_NUM=5 \
    PORT=8090 \
    TZ=UTC
RUN apt-get update && apt-get install curl jq
RUN cd /tmp && echo "stage 1 prep"
COPY a.conf b.conf /opt/cron-scheduler/stage1
COPY scripts/run.sh /opt/cron-scheduler/stage5/run.sh
COPY --from=cron-scheduler-stage-4 /opt/cron-scheduler/stage4/ /opt/cron-scheduler/stage5/prev/

FROM debian:${BASE_OS} AS cron-scheduler-stage-6
SHELL ["/bin/bash", "-o", "pipefail", "-c"]
WORKDIR /opt/cron-scheduler/stage6
LABEL org.opencontainers.image.title="cron-scheduler" \
      org.opencontainers.image.version="0.19.2" \
      com.acme.component="cron-scheduler-stage-6" \
      com.acme.port="8090"
ENV SERVICE_NAME=cron-scheduler \
    SERVICE_VERSION=0.19.2 \
    STAGE_NUM=6 \
    PORT=8090 \
    TZ=UTC
RUN pip install --no-cache-dir requests==2.32.3 flask
RUN npm install lodash
RUN wget https://example.com/pkg.tar.gz -O /tmp/pkg.tar.gz
COPY scripts/run.sh /opt/cron-scheduler/stage6/run.sh
COPY --from=cron-scheduler-stage-5 /opt/cron-scheduler/stage5/ /opt/cron-scheduler/stage6/prev/

FROM debian:${BASE_OS} AS cron-scheduler-stage-7
SHELL ["/bin/bash", "-o", "pipefail", "-c"]
WORKDIR /opt/cron-scheduler/stage7
LABEL org.opencontainers.image.title="cron-scheduler" \
      org.opencontainers.image.version="0.19.2" \
      com.acme.component="cron-scheduler-stage-7" \
      com.acme.port="8090"
ENV SERVICE_NAME=cron-scheduler \
    SERVICE_VERSION=0.19.2 \
    STAGE_NUM=7 \
    PORT=8090 \
    TZ=UTC
RUN apk add --no-cache curl
RUN yarn install --frozen-lockfile
RUN gem install rake
COPY scripts/run.sh /opt/cron-scheduler/stage7/run.sh
COPY --from=cron-scheduler-stage-6 /opt/cron-scheduler/stage6/ /opt/cron-scheduler/stage7/prev/

FROM debian:${BASE_OS} AS cron-scheduler-stage-8
SHELL ["/bin/bash", "-o", "pipefail", "-c"]
WORKDIR /opt/cron-scheduler/stage8
LABEL org.opencontainers.image.title="cron-scheduler" \
      org.opencontainers.image.version="0.19.2" \
      com.acme.component="cron-scheduler-stage-8" \
      com.acme.port="8090"
ENV SERVICE_NAME=cron-scheduler \
    SERVICE_VERSION=0.19.2 \
    STAGE_NUM=8 \
    PORT=8090 \
    TZ=UTC
RUN composer require symfony/http-foundation
RUN pecl install igbinary
RUN go install github.com/acme/tool
COPY scripts/run.sh /opt/cron-scheduler/stage8/run.sh
COPY --from=cron-scheduler-stage-7 /opt/cron-scheduler/stage7/ /opt/cron-scheduler/stage8/prev/

FROM debian:${BASE_OS} AS cron-scheduler-stage-9
SHELL ["/bin/bash", "-o", "pipefail", "-c"]
WORKDIR /opt/cron-scheduler/stage9
LABEL org.opencontainers.image.title="cron-scheduler" \
      org.opencontainers.image.version="0.19.2" \
      com.acme.component="cron-scheduler-stage-9" \
      com.acme.port="8090"
ENV SERVICE_NAME=cron-scheduler \
    SERVICE_VERSION=0.19.2 \
    STAGE_NUM=9 \
    PORT=8090 \
    TZ=UTC
RUN apt-get update && apt-get install curl jq
RUN cd /tmp && echo "stage 1 prep"
COPY a.conf b.conf /opt/cron-scheduler/stage1
COPY scripts/run.sh /opt/cron-scheduler/stage9/run.sh
COPY --from=cron-scheduler-stage-8 /opt/cron-scheduler/stage8/ /opt/cron-scheduler/stage9/prev/

FROM debian:12-slim AS cron-scheduler-final
WORKDIR /opt/cron-scheduler
COPY --from=cron-scheduler-stage-9 /opt/cron-scheduler/stage9/ /opt/cron-scheduler/
EXPOSE 8090/tcp
USER root
CMD /opt/cron-scheduler/run.sh --port 8090
