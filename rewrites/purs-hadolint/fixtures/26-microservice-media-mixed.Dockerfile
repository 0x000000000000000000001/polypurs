# syntax=docker/dockerfile:1.7
# Enterprise multi-stage platform service: media-transcoder v5.1.3
ARG BASE_OS=12-slim
ARG NODE_VER=20.14.0
ARG PY_VER=3.12.4
ARG GO_VER=1.22.5

FROM debian:${BASE_OS} AS media-transcoder-stage-1
SHELL ["/bin/bash", "-o", "pipefail", "-c"]
WORKDIR /opt/media-transcoder/stage1
LABEL org.opencontainers.image.title="media-transcoder" \
      org.opencontainers.image.version="5.1.3" \
      com.acme.component="media-transcoder-stage-1" \
      com.acme.port="8086"
ENV SERVICE_NAME=media-transcoder \
    SERVICE_VERSION=5.1.3 \
    STAGE_NUM=1 \
    PORT=8086 \
    TZ=UTC
RUN apt-get update && apt-get install curl jq
RUN cd /tmp && echo "stage 1 prep"
COPY a.conf b.conf /opt/media-transcoder/stage1
COPY scripts/run.sh /opt/media-transcoder/stage1/run.sh

FROM debian:${BASE_OS} AS media-transcoder-stage-2
SHELL ["/bin/bash", "-o", "pipefail", "-c"]
WORKDIR /opt/media-transcoder/stage2
LABEL org.opencontainers.image.title="media-transcoder" \
      org.opencontainers.image.version="5.1.3" \
      com.acme.component="media-transcoder-stage-2" \
      com.acme.port="8086"
ENV SERVICE_NAME=media-transcoder \
    SERVICE_VERSION=5.1.3 \
    STAGE_NUM=2 \
    PORT=8086 \
    TZ=UTC
RUN pip install --no-cache-dir requests==2.32.3 flask
RUN npm install lodash
RUN wget https://example.com/pkg.tar.gz -O /tmp/pkg.tar.gz
COPY scripts/run.sh /opt/media-transcoder/stage2/run.sh
COPY --from=media-transcoder-stage-1 /opt/media-transcoder/stage1/ /opt/media-transcoder/stage2/prev/

FROM debian:${BASE_OS} AS media-transcoder-stage-3
SHELL ["/bin/bash", "-o", "pipefail", "-c"]
WORKDIR /opt/media-transcoder/stage3
LABEL org.opencontainers.image.title="media-transcoder" \
      org.opencontainers.image.version="5.1.3" \
      com.acme.component="media-transcoder-stage-3" \
      com.acme.port="8086"
ENV SERVICE_NAME=media-transcoder \
    SERVICE_VERSION=5.1.3 \
    STAGE_NUM=3 \
    PORT=8086 \
    TZ=UTC
RUN apk add --no-cache curl
RUN yarn install --frozen-lockfile
RUN gem install rake
COPY scripts/run.sh /opt/media-transcoder/stage3/run.sh
COPY --from=media-transcoder-stage-2 /opt/media-transcoder/stage2/ /opt/media-transcoder/stage3/prev/

FROM debian:${BASE_OS} AS media-transcoder-stage-4
SHELL ["/bin/bash", "-o", "pipefail", "-c"]
WORKDIR /opt/media-transcoder/stage4
LABEL org.opencontainers.image.title="media-transcoder" \
      org.opencontainers.image.version="5.1.3" \
      com.acme.component="media-transcoder-stage-4" \
      com.acme.port="8086"
ENV SERVICE_NAME=media-transcoder \
    SERVICE_VERSION=5.1.3 \
    STAGE_NUM=4 \
    PORT=8086 \
    TZ=UTC
RUN composer require symfony/http-foundation
RUN pecl install igbinary
RUN go install github.com/acme/tool
COPY scripts/run.sh /opt/media-transcoder/stage4/run.sh
COPY --from=media-transcoder-stage-3 /opt/media-transcoder/stage3/ /opt/media-transcoder/stage4/prev/

FROM debian:${BASE_OS} AS media-transcoder-stage-5
SHELL ["/bin/bash", "-o", "pipefail", "-c"]
WORKDIR /opt/media-transcoder/stage5
LABEL org.opencontainers.image.title="media-transcoder" \
      org.opencontainers.image.version="5.1.3" \
      com.acme.component="media-transcoder-stage-5" \
      com.acme.port="8086"
ENV SERVICE_NAME=media-transcoder \
    SERVICE_VERSION=5.1.3 \
    STAGE_NUM=5 \
    PORT=8086 \
    TZ=UTC
RUN apt-get update && apt-get install curl jq
RUN cd /tmp && echo "stage 1 prep"
COPY a.conf b.conf /opt/media-transcoder/stage1
COPY scripts/run.sh /opt/media-transcoder/stage5/run.sh
COPY --from=media-transcoder-stage-4 /opt/media-transcoder/stage4/ /opt/media-transcoder/stage5/prev/

FROM debian:${BASE_OS} AS media-transcoder-stage-6
SHELL ["/bin/bash", "-o", "pipefail", "-c"]
WORKDIR /opt/media-transcoder/stage6
LABEL org.opencontainers.image.title="media-transcoder" \
      org.opencontainers.image.version="5.1.3" \
      com.acme.component="media-transcoder-stage-6" \
      com.acme.port="8086"
ENV SERVICE_NAME=media-transcoder \
    SERVICE_VERSION=5.1.3 \
    STAGE_NUM=6 \
    PORT=8086 \
    TZ=UTC
RUN pip install --no-cache-dir requests==2.32.3 flask
RUN npm install lodash
RUN wget https://example.com/pkg.tar.gz -O /tmp/pkg.tar.gz
COPY scripts/run.sh /opt/media-transcoder/stage6/run.sh
COPY --from=media-transcoder-stage-5 /opt/media-transcoder/stage5/ /opt/media-transcoder/stage6/prev/

FROM debian:${BASE_OS} AS media-transcoder-stage-7
SHELL ["/bin/bash", "-o", "pipefail", "-c"]
WORKDIR /opt/media-transcoder/stage7
LABEL org.opencontainers.image.title="media-transcoder" \
      org.opencontainers.image.version="5.1.3" \
      com.acme.component="media-transcoder-stage-7" \
      com.acme.port="8086"
ENV SERVICE_NAME=media-transcoder \
    SERVICE_VERSION=5.1.3 \
    STAGE_NUM=7 \
    PORT=8086 \
    TZ=UTC
RUN apk add --no-cache curl
RUN yarn install --frozen-lockfile
RUN gem install rake
COPY scripts/run.sh /opt/media-transcoder/stage7/run.sh
COPY --from=media-transcoder-stage-6 /opt/media-transcoder/stage6/ /opt/media-transcoder/stage7/prev/

FROM debian:${BASE_OS} AS media-transcoder-stage-8
SHELL ["/bin/bash", "-o", "pipefail", "-c"]
WORKDIR /opt/media-transcoder/stage8
LABEL org.opencontainers.image.title="media-transcoder" \
      org.opencontainers.image.version="5.1.3" \
      com.acme.component="media-transcoder-stage-8" \
      com.acme.port="8086"
ENV SERVICE_NAME=media-transcoder \
    SERVICE_VERSION=5.1.3 \
    STAGE_NUM=8 \
    PORT=8086 \
    TZ=UTC
RUN composer require symfony/http-foundation
RUN pecl install igbinary
RUN go install github.com/acme/tool
COPY scripts/run.sh /opt/media-transcoder/stage8/run.sh
COPY --from=media-transcoder-stage-7 /opt/media-transcoder/stage7/ /opt/media-transcoder/stage8/prev/

FROM debian:${BASE_OS} AS media-transcoder-stage-9
SHELL ["/bin/bash", "-o", "pipefail", "-c"]
WORKDIR /opt/media-transcoder/stage9
LABEL org.opencontainers.image.title="media-transcoder" \
      org.opencontainers.image.version="5.1.3" \
      com.acme.component="media-transcoder-stage-9" \
      com.acme.port="8086"
ENV SERVICE_NAME=media-transcoder \
    SERVICE_VERSION=5.1.3 \
    STAGE_NUM=9 \
    PORT=8086 \
    TZ=UTC
RUN apt-get update && apt-get install curl jq
RUN cd /tmp && echo "stage 1 prep"
COPY a.conf b.conf /opt/media-transcoder/stage1
COPY scripts/run.sh /opt/media-transcoder/stage9/run.sh
COPY --from=media-transcoder-stage-8 /opt/media-transcoder/stage8/ /opt/media-transcoder/stage9/prev/

FROM debian:12-slim AS media-transcoder-final
WORKDIR /opt/media-transcoder
COPY --from=media-transcoder-stage-9 /opt/media-transcoder/stage9/ /opt/media-transcoder/
EXPOSE 8086/tcp
USER root
CMD /opt/media-transcoder/run.sh --port 8086
