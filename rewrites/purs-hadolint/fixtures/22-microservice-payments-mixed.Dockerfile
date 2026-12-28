# syntax=docker/dockerfile:1.7
# Enterprise multi-stage platform service: payments-svc v3.2.0
ARG BASE_OS=12-slim
ARG NODE_VER=20.14.0
ARG PY_VER=3.12.4
ARG GO_VER=1.22.5

FROM debian:${BASE_OS} AS payments-svc-stage-1
SHELL ["/bin/bash", "-o", "pipefail", "-c"]
WORKDIR /opt/payments-svc/stage1
LABEL org.opencontainers.image.title="payments-svc" \
      org.opencontainers.image.version="3.2.0" \
      com.acme.component="payments-svc-stage-1" \
      com.acme.port="8082"
ENV SERVICE_NAME=payments-svc \
    SERVICE_VERSION=3.2.0 \
    STAGE_NUM=1 \
    PORT=8082 \
    TZ=UTC
RUN apt-get update && apt-get install curl jq
RUN cd /tmp && echo "stage 1 prep"
COPY a.conf b.conf /opt/payments-svc/stage1
COPY scripts/run.sh /opt/payments-svc/stage1/run.sh

FROM debian:${BASE_OS} AS payments-svc-stage-2
SHELL ["/bin/bash", "-o", "pipefail", "-c"]
WORKDIR /opt/payments-svc/stage2
LABEL org.opencontainers.image.title="payments-svc" \
      org.opencontainers.image.version="3.2.0" \
      com.acme.component="payments-svc-stage-2" \
      com.acme.port="8082"
ENV SERVICE_NAME=payments-svc \
    SERVICE_VERSION=3.2.0 \
    STAGE_NUM=2 \
    PORT=8082 \
    TZ=UTC
RUN pip install --no-cache-dir requests==2.32.3 flask
RUN npm install lodash
RUN wget https://example.com/pkg.tar.gz -O /tmp/pkg.tar.gz
COPY scripts/run.sh /opt/payments-svc/stage2/run.sh
COPY --from=payments-svc-stage-1 /opt/payments-svc/stage1/ /opt/payments-svc/stage2/prev/

FROM debian:${BASE_OS} AS payments-svc-stage-3
SHELL ["/bin/bash", "-o", "pipefail", "-c"]
WORKDIR /opt/payments-svc/stage3
LABEL org.opencontainers.image.title="payments-svc" \
      org.opencontainers.image.version="3.2.0" \
      com.acme.component="payments-svc-stage-3" \
      com.acme.port="8082"
ENV SERVICE_NAME=payments-svc \
    SERVICE_VERSION=3.2.0 \
    STAGE_NUM=3 \
    PORT=8082 \
    TZ=UTC
RUN apk add --no-cache curl
RUN yarn install --frozen-lockfile
RUN gem install rake
COPY scripts/run.sh /opt/payments-svc/stage3/run.sh
COPY --from=payments-svc-stage-2 /opt/payments-svc/stage2/ /opt/payments-svc/stage3/prev/

FROM debian:${BASE_OS} AS payments-svc-stage-4
SHELL ["/bin/bash", "-o", "pipefail", "-c"]
WORKDIR /opt/payments-svc/stage4
LABEL org.opencontainers.image.title="payments-svc" \
      org.opencontainers.image.version="3.2.0" \
      com.acme.component="payments-svc-stage-4" \
      com.acme.port="8082"
ENV SERVICE_NAME=payments-svc \
    SERVICE_VERSION=3.2.0 \
    STAGE_NUM=4 \
    PORT=8082 \
    TZ=UTC
RUN composer require symfony/http-foundation
RUN pecl install igbinary
RUN go install github.com/acme/tool
COPY scripts/run.sh /opt/payments-svc/stage4/run.sh
COPY --from=payments-svc-stage-3 /opt/payments-svc/stage3/ /opt/payments-svc/stage4/prev/

FROM debian:${BASE_OS} AS payments-svc-stage-5
SHELL ["/bin/bash", "-o", "pipefail", "-c"]
WORKDIR /opt/payments-svc/stage5
LABEL org.opencontainers.image.title="payments-svc" \
      org.opencontainers.image.version="3.2.0" \
      com.acme.component="payments-svc-stage-5" \
      com.acme.port="8082"
ENV SERVICE_NAME=payments-svc \
    SERVICE_VERSION=3.2.0 \
    STAGE_NUM=5 \
    PORT=8082 \
    TZ=UTC
RUN apt-get update && apt-get install curl jq
RUN cd /tmp && echo "stage 1 prep"
COPY a.conf b.conf /opt/payments-svc/stage1
COPY scripts/run.sh /opt/payments-svc/stage5/run.sh
COPY --from=payments-svc-stage-4 /opt/payments-svc/stage4/ /opt/payments-svc/stage5/prev/

FROM debian:${BASE_OS} AS payments-svc-stage-6
SHELL ["/bin/bash", "-o", "pipefail", "-c"]
WORKDIR /opt/payments-svc/stage6
LABEL org.opencontainers.image.title="payments-svc" \
      org.opencontainers.image.version="3.2.0" \
      com.acme.component="payments-svc-stage-6" \
      com.acme.port="8082"
ENV SERVICE_NAME=payments-svc \
    SERVICE_VERSION=3.2.0 \
    STAGE_NUM=6 \
    PORT=8082 \
    TZ=UTC
RUN pip install --no-cache-dir requests==2.32.3 flask
RUN npm install lodash
RUN wget https://example.com/pkg.tar.gz -O /tmp/pkg.tar.gz
COPY scripts/run.sh /opt/payments-svc/stage6/run.sh
COPY --from=payments-svc-stage-5 /opt/payments-svc/stage5/ /opt/payments-svc/stage6/prev/

FROM debian:${BASE_OS} AS payments-svc-stage-7
SHELL ["/bin/bash", "-o", "pipefail", "-c"]
WORKDIR /opt/payments-svc/stage7
LABEL org.opencontainers.image.title="payments-svc" \
      org.opencontainers.image.version="3.2.0" \
      com.acme.component="payments-svc-stage-7" \
      com.acme.port="8082"
ENV SERVICE_NAME=payments-svc \
    SERVICE_VERSION=3.2.0 \
    STAGE_NUM=7 \
    PORT=8082 \
    TZ=UTC
RUN apk add --no-cache curl
RUN yarn install --frozen-lockfile
RUN gem install rake
COPY scripts/run.sh /opt/payments-svc/stage7/run.sh
COPY --from=payments-svc-stage-6 /opt/payments-svc/stage6/ /opt/payments-svc/stage7/prev/

FROM debian:${BASE_OS} AS payments-svc-stage-8
SHELL ["/bin/bash", "-o", "pipefail", "-c"]
WORKDIR /opt/payments-svc/stage8
LABEL org.opencontainers.image.title="payments-svc" \
      org.opencontainers.image.version="3.2.0" \
      com.acme.component="payments-svc-stage-8" \
      com.acme.port="8082"
ENV SERVICE_NAME=payments-svc \
    SERVICE_VERSION=3.2.0 \
    STAGE_NUM=8 \
    PORT=8082 \
    TZ=UTC
RUN composer require symfony/http-foundation
RUN pecl install igbinary
RUN go install github.com/acme/tool
COPY scripts/run.sh /opt/payments-svc/stage8/run.sh
COPY --from=payments-svc-stage-7 /opt/payments-svc/stage7/ /opt/payments-svc/stage8/prev/

FROM debian:${BASE_OS} AS payments-svc-stage-9
SHELL ["/bin/bash", "-o", "pipefail", "-c"]
WORKDIR /opt/payments-svc/stage9
LABEL org.opencontainers.image.title="payments-svc" \
      org.opencontainers.image.version="3.2.0" \
      com.acme.component="payments-svc-stage-9" \
      com.acme.port="8082"
ENV SERVICE_NAME=payments-svc \
    SERVICE_VERSION=3.2.0 \
    STAGE_NUM=9 \
    PORT=8082 \
    TZ=UTC
RUN apt-get update && apt-get install curl jq
RUN cd /tmp && echo "stage 1 prep"
COPY a.conf b.conf /opt/payments-svc/stage1
COPY scripts/run.sh /opt/payments-svc/stage9/run.sh
COPY --from=payments-svc-stage-8 /opt/payments-svc/stage8/ /opt/payments-svc/stage9/prev/

FROM debian:12-slim AS payments-svc-final
WORKDIR /opt/payments-svc
COPY --from=payments-svc-stage-9 /opt/payments-svc/stage9/ /opt/payments-svc/
EXPOSE 8082/tcp
USER root
CMD /opt/payments-svc/run.sh --port 8082
