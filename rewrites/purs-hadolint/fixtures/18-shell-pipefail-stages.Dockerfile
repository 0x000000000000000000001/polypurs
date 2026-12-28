# Multi-stage SHELL pipefail inheritance and heredoc pipefail rules
FROM debian:12-slim AS base-pipefail
SHELL ["/bin/bash", "-o", "pipefail", "-c"]
WORKDIR /app
RUN echo "stage 1 pipe ok" | grep "ok"

FROM base-pipefail AS inherits-pipefail
RUN echo "stage 2 inherits pipefail" | grep "inherits"

FROM debian:12-slim AS fresh-no-pipefail
WORKDIR /app
RUN echo "stage 3 missing pipefail" | grep "missing"

FROM alpine:3.19 AS ash-pipefail
SHELL ["/bin/ash", "-o", "pipefail", "-c"]
WORKDIR /app
RUN echo "ash pipefail ok" | grep "ash"

USER 1000
CMD ["/bin/true"]
