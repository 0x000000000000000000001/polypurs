# syntax=docker/dockerfile:1.7
# Enterprise multi-stage platform service: inventory-sync v1.11.6
ARG BASE_OS=12-slim
ARG NODE_VER=20.14.0
ARG PY_VER=3.12.4
ARG GO_VER=1.22.5

FROM debian:${BASE_OS} AS inventory-sync-stage-1
SHELL ["/bin/bash", "-o", "pipefail", "-c"]
WORKDIR /opt/inventory-sync/stage1
LABEL org.opencontainers.image.title="inventory-sync" \
      org.opencontainers.image.version="1.11.6" \
      com.acme.component="inventory-sync-stage-1" \
      com.acme.port="8088"
ENV SERVICE_NAME=inventory-sync \
    SERVICE_VERSION=1.11.6 \
    STAGE_NUM=1 \
    PORT=8088 \
    TZ=UTC
RUN apt-get update && apt-get install curl jq
RUN cd /tmp && echo "stage 1 prep"
COPY a.conf b.conf /opt/inventory-sync/stage1
COPY scripts/run.sh /opt/inventory-sync/stage1/run.sh

FROM debian:${BASE_OS} AS inventory-sync-stage-2
SHELL ["/bin/bash", "-o", "pipefail", "-c"]
WORKDIR /opt/inventory-sync/stage2
LABEL org.opencontainers.image.title="inventory-sync" \
      org.opencontainers.image.version="1.11.6" \
      com.acme.component="inventory-sync-stage-2" \
      com.acme.port="8088"
ENV SERVICE_NAME=inventory-sync \
    SERVICE_VERSION=1.11.6 \
    STAGE_NUM=2 \
    PORT=8088 \
    TZ=UTC
RUN pip install --no-cache-dir requests==2.32.3 flask
RUN npm install lodash
RUN wget https://example.com/pkg.tar.gz -O /tmp/pkg.tar.gz
COPY scripts/run.sh /opt/inventory-sync/stage2/run.sh
COPY --from=inventory-sync-stage-1 /opt/inventory-sync/stage1/ /opt/inventory-sync/stage2/prev/

FROM debian:${BASE_OS} AS inventory-sync-stage-3
SHELL ["/bin/bash", "-o", "pipefail", "-c"]
WORKDIR /opt/inventory-sync/stage3
LABEL org.opencontainers.image.title="inventory-sync" \
      org.opencontainers.image.version="1.11.6" \
      com.acme.component="inventory-sync-stage-3" \
      com.acme.port="8088"
ENV SERVICE_NAME=inventory-sync \
    SERVICE_VERSION=1.11.6 \
    STAGE_NUM=3 \
    PORT=8088 \
    TZ=UTC
RUN apk add --no-cache curl
RUN yarn install --frozen-lockfile
RUN gem install rake
COPY scripts/run.sh /opt/inventory-sync/stage3/run.sh
COPY --from=inventory-sync-stage-2 /opt/inventory-sync/stage2/ /opt/inventory-sync/stage3/prev/

FROM debian:${BASE_OS} AS inventory-sync-stage-4
SHELL ["/bin/bash", "-o", "pipefail", "-c"]
WORKDIR /opt/inventory-sync/stage4
LABEL org.opencontainers.image.title="inventory-sync" \
      org.opencontainers.image.version="1.11.6" \
      com.acme.component="inventory-sync-stage-4" \
      com.acme.port="8088"
ENV SERVICE_NAME=inventory-sync \
    SERVICE_VERSION=1.11.6 \
    STAGE_NUM=4 \
    PORT=8088 \
    TZ=UTC
RUN composer require symfony/http-foundation
RUN pecl install igbinary
RUN go install github.com/acme/tool
COPY scripts/run.sh /opt/inventory-sync/stage4/run.sh
COPY --from=inventory-sync-stage-3 /opt/inventory-sync/stage3/ /opt/inventory-sync/stage4/prev/

FROM debian:${BASE_OS} AS inventory-sync-stage-5
SHELL ["/bin/bash", "-o", "pipefail", "-c"]
WORKDIR /opt/inventory-sync/stage5
LABEL org.opencontainers.image.title="inventory-sync" \
      org.opencontainers.image.version="1.11.6" \
      com.acme.component="inventory-sync-stage-5" \
      com.acme.port="8088"
ENV SERVICE_NAME=inventory-sync \
    SERVICE_VERSION=1.11.6 \
    STAGE_NUM=5 \
    PORT=8088 \
    TZ=UTC
RUN apt-get update && apt-get install curl jq
RUN cd /tmp && echo "stage 1 prep"
COPY a.conf b.conf /opt/inventory-sync/stage1
COPY scripts/run.sh /opt/inventory-sync/stage5/run.sh
COPY --from=inventory-sync-stage-4 /opt/inventory-sync/stage4/ /opt/inventory-sync/stage5/prev/

FROM debian:${BASE_OS} AS inventory-sync-stage-6
SHELL ["/bin/bash", "-o", "pipefail", "-c"]
WORKDIR /opt/inventory-sync/stage6
LABEL org.opencontainers.image.title="inventory-sync" \
      org.opencontainers.image.version="1.11.6" \
      com.acme.component="inventory-sync-stage-6" \
      com.acme.port="8088"
ENV SERVICE_NAME=inventory-sync \
    SERVICE_VERSION=1.11.6 \
    STAGE_NUM=6 \
    PORT=8088 \
    TZ=UTC
RUN pip install --no-cache-dir requests==2.32.3 flask
RUN npm install lodash
RUN wget https://example.com/pkg.tar.gz -O /tmp/pkg.tar.gz
COPY scripts/run.sh /opt/inventory-sync/stage6/run.sh
COPY --from=inventory-sync-stage-5 /opt/inventory-sync/stage5/ /opt/inventory-sync/stage6/prev/

FROM debian:${BASE_OS} AS inventory-sync-stage-7
SHELL ["/bin/bash", "-o", "pipefail", "-c"]
WORKDIR /opt/inventory-sync/stage7
LABEL org.opencontainers.image.title="inventory-sync" \
      org.opencontainers.image.version="1.11.6" \
      com.acme.component="inventory-sync-stage-7" \
      com.acme.port="8088"
ENV SERVICE_NAME=inventory-sync \
    SERVICE_VERSION=1.11.6 \
    STAGE_NUM=7 \
    PORT=8088 \
    TZ=UTC
RUN apk add --no-cache curl
RUN yarn install --frozen-lockfile
RUN gem install rake
COPY scripts/run.sh /opt/inventory-sync/stage7/run.sh
COPY --from=inventory-sync-stage-6 /opt/inventory-sync/stage6/ /opt/inventory-sync/stage7/prev/

FROM debian:${BASE_OS} AS inventory-sync-stage-8
SHELL ["/bin/bash", "-o", "pipefail", "-c"]
WORKDIR /opt/inventory-sync/stage8
LABEL org.opencontainers.image.title="inventory-sync" \
      org.opencontainers.image.version="1.11.6" \
      com.acme.component="inventory-sync-stage-8" \
      com.acme.port="8088"
ENV SERVICE_NAME=inventory-sync \
    SERVICE_VERSION=1.11.6 \
    STAGE_NUM=8 \
    PORT=8088 \
    TZ=UTC
RUN composer require symfony/http-foundation
RUN pecl install igbinary
RUN go install github.com/acme/tool
COPY scripts/run.sh /opt/inventory-sync/stage8/run.sh
COPY --from=inventory-sync-stage-7 /opt/inventory-sync/stage7/ /opt/inventory-sync/stage8/prev/

FROM debian:${BASE_OS} AS inventory-sync-stage-9
SHELL ["/bin/bash", "-o", "pipefail", "-c"]
WORKDIR /opt/inventory-sync/stage9
LABEL org.opencontainers.image.title="inventory-sync" \
      org.opencontainers.image.version="1.11.6" \
      com.acme.component="inventory-sync-stage-9" \
      com.acme.port="8088"
ENV SERVICE_NAME=inventory-sync \
    SERVICE_VERSION=1.11.6 \
    STAGE_NUM=9 \
    PORT=8088 \
    TZ=UTC
RUN apt-get update && apt-get install curl jq
RUN cd /tmp && echo "stage 1 prep"
COPY a.conf b.conf /opt/inventory-sync/stage1
COPY scripts/run.sh /opt/inventory-sync/stage9/run.sh
COPY --from=inventory-sync-stage-8 /opt/inventory-sync/stage8/ /opt/inventory-sync/stage9/prev/

FROM debian:12-slim AS inventory-sync-final
WORKDIR /opt/inventory-sync
COPY --from=inventory-sync-stage-9 /opt/inventory-sync/stage9/ /opt/inventory-sync/
EXPOSE 8088/tcp
USER root
CMD /opt/inventory-sync/run.sh --port 8088
