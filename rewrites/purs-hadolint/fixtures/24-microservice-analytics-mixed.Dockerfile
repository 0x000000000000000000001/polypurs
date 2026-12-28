# syntax=docker/dockerfile:1.7
# Enterprise multi-stage platform service: analytics-etl v2.9.4
ARG BASE_OS=12-slim
ARG NODE_VER=20.14.0
ARG PY_VER=3.12.4
ARG GO_VER=1.22.5

FROM debian:${BASE_OS} AS analytics-etl-stage-1
SHELL ["/bin/bash", "-o", "pipefail", "-c"]
WORKDIR /opt/analytics-etl/stage1
LABEL org.opencontainers.image.title="analytics-etl" \
      org.opencontainers.image.version="2.9.4" \
      com.acme.component="analytics-etl-stage-1" \
      com.acme.port="8084"
ENV SERVICE_NAME=analytics-etl \
    SERVICE_VERSION=2.9.4 \
    STAGE_NUM=1 \
    PORT=8084 \
    TZ=UTC
RUN apt-get update && apt-get install curl jq
RUN cd /tmp && echo "stage 1 prep"
COPY a.conf b.conf /opt/analytics-etl/stage1
COPY scripts/run.sh /opt/analytics-etl/stage1/run.sh

FROM debian:${BASE_OS} AS analytics-etl-stage-2
SHELL ["/bin/bash", "-o", "pipefail", "-c"]
WORKDIR /opt/analytics-etl/stage2
LABEL org.opencontainers.image.title="analytics-etl" \
      org.opencontainers.image.version="2.9.4" \
      com.acme.component="analytics-etl-stage-2" \
      com.acme.port="8084"
ENV SERVICE_NAME=analytics-etl \
    SERVICE_VERSION=2.9.4 \
    STAGE_NUM=2 \
    PORT=8084 \
    TZ=UTC
RUN pip install --no-cache-dir requests==2.32.3 flask
RUN npm install lodash
RUN wget https://example.com/pkg.tar.gz -O /tmp/pkg.tar.gz
COPY scripts/run.sh /opt/analytics-etl/stage2/run.sh
COPY --from=analytics-etl-stage-1 /opt/analytics-etl/stage1/ /opt/analytics-etl/stage2/prev/

FROM debian:${BASE_OS} AS analytics-etl-stage-3
SHELL ["/bin/bash", "-o", "pipefail", "-c"]
WORKDIR /opt/analytics-etl/stage3
LABEL org.opencontainers.image.title="analytics-etl" \
      org.opencontainers.image.version="2.9.4" \
      com.acme.component="analytics-etl-stage-3" \
      com.acme.port="8084"
ENV SERVICE_NAME=analytics-etl \
    SERVICE_VERSION=2.9.4 \
    STAGE_NUM=3 \
    PORT=8084 \
    TZ=UTC
RUN apk add --no-cache curl
RUN yarn install --frozen-lockfile
RUN gem install rake
COPY scripts/run.sh /opt/analytics-etl/stage3/run.sh
COPY --from=analytics-etl-stage-2 /opt/analytics-etl/stage2/ /opt/analytics-etl/stage3/prev/

FROM debian:${BASE_OS} AS analytics-etl-stage-4
SHELL ["/bin/bash", "-o", "pipefail", "-c"]
WORKDIR /opt/analytics-etl/stage4
LABEL org.opencontainers.image.title="analytics-etl" \
      org.opencontainers.image.version="2.9.4" \
      com.acme.component="analytics-etl-stage-4" \
      com.acme.port="8084"
ENV SERVICE_NAME=analytics-etl \
    SERVICE_VERSION=2.9.4 \
    STAGE_NUM=4 \
    PORT=8084 \
    TZ=UTC
RUN composer require symfony/http-foundation
RUN pecl install igbinary
RUN go install github.com/acme/tool
COPY scripts/run.sh /opt/analytics-etl/stage4/run.sh
COPY --from=analytics-etl-stage-3 /opt/analytics-etl/stage3/ /opt/analytics-etl/stage4/prev/

FROM debian:${BASE_OS} AS analytics-etl-stage-5
SHELL ["/bin/bash", "-o", "pipefail", "-c"]
WORKDIR /opt/analytics-etl/stage5
LABEL org.opencontainers.image.title="analytics-etl" \
      org.opencontainers.image.version="2.9.4" \
      com.acme.component="analytics-etl-stage-5" \
      com.acme.port="8084"
ENV SERVICE_NAME=analytics-etl \
    SERVICE_VERSION=2.9.4 \
    STAGE_NUM=5 \
    PORT=8084 \
    TZ=UTC
RUN apt-get update && apt-get install curl jq
RUN cd /tmp && echo "stage 1 prep"
COPY a.conf b.conf /opt/analytics-etl/stage1
COPY scripts/run.sh /opt/analytics-etl/stage5/run.sh
COPY --from=analytics-etl-stage-4 /opt/analytics-etl/stage4/ /opt/analytics-etl/stage5/prev/

FROM debian:${BASE_OS} AS analytics-etl-stage-6
SHELL ["/bin/bash", "-o", "pipefail", "-c"]
WORKDIR /opt/analytics-etl/stage6
LABEL org.opencontainers.image.title="analytics-etl" \
      org.opencontainers.image.version="2.9.4" \
      com.acme.component="analytics-etl-stage-6" \
      com.acme.port="8084"
ENV SERVICE_NAME=analytics-etl \
    SERVICE_VERSION=2.9.4 \
    STAGE_NUM=6 \
    PORT=8084 \
    TZ=UTC
RUN pip install --no-cache-dir requests==2.32.3 flask
RUN npm install lodash
RUN wget https://example.com/pkg.tar.gz -O /tmp/pkg.tar.gz
COPY scripts/run.sh /opt/analytics-etl/stage6/run.sh
COPY --from=analytics-etl-stage-5 /opt/analytics-etl/stage5/ /opt/analytics-etl/stage6/prev/

FROM debian:${BASE_OS} AS analytics-etl-stage-7
SHELL ["/bin/bash", "-o", "pipefail", "-c"]
WORKDIR /opt/analytics-etl/stage7
LABEL org.opencontainers.image.title="analytics-etl" \
      org.opencontainers.image.version="2.9.4" \
      com.acme.component="analytics-etl-stage-7" \
      com.acme.port="8084"
ENV SERVICE_NAME=analytics-etl \
    SERVICE_VERSION=2.9.4 \
    STAGE_NUM=7 \
    PORT=8084 \
    TZ=UTC
RUN apk add --no-cache curl
RUN yarn install --frozen-lockfile
RUN gem install rake
COPY scripts/run.sh /opt/analytics-etl/stage7/run.sh
COPY --from=analytics-etl-stage-6 /opt/analytics-etl/stage6/ /opt/analytics-etl/stage7/prev/

FROM debian:${BASE_OS} AS analytics-etl-stage-8
SHELL ["/bin/bash", "-o", "pipefail", "-c"]
WORKDIR /opt/analytics-etl/stage8
LABEL org.opencontainers.image.title="analytics-etl" \
      org.opencontainers.image.version="2.9.4" \
      com.acme.component="analytics-etl-stage-8" \
      com.acme.port="8084"
ENV SERVICE_NAME=analytics-etl \
    SERVICE_VERSION=2.9.4 \
    STAGE_NUM=8 \
    PORT=8084 \
    TZ=UTC
RUN composer require symfony/http-foundation
RUN pecl install igbinary
RUN go install github.com/acme/tool
COPY scripts/run.sh /opt/analytics-etl/stage8/run.sh
COPY --from=analytics-etl-stage-7 /opt/analytics-etl/stage7/ /opt/analytics-etl/stage8/prev/

FROM debian:${BASE_OS} AS analytics-etl-stage-9
SHELL ["/bin/bash", "-o", "pipefail", "-c"]
WORKDIR /opt/analytics-etl/stage9
LABEL org.opencontainers.image.title="analytics-etl" \
      org.opencontainers.image.version="2.9.4" \
      com.acme.component="analytics-etl-stage-9" \
      com.acme.port="8084"
ENV SERVICE_NAME=analytics-etl \
    SERVICE_VERSION=2.9.4 \
    STAGE_NUM=9 \
    PORT=8084 \
    TZ=UTC
RUN apt-get update && apt-get install curl jq
RUN cd /tmp && echo "stage 1 prep"
COPY a.conf b.conf /opt/analytics-etl/stage1
COPY scripts/run.sh /opt/analytics-etl/stage9/run.sh
COPY --from=analytics-etl-stage-8 /opt/analytics-etl/stage8/ /opt/analytics-etl/stage9/prev/

FROM debian:12-slim AS analytics-etl-final
WORKDIR /opt/analytics-etl
COPY --from=analytics-etl-stage-9 /opt/analytics-etl/stage9/ /opt/analytics-etl/
EXPOSE 8084/tcp
USER root
CMD /opt/analytics-etl/run.sh --port 8084
