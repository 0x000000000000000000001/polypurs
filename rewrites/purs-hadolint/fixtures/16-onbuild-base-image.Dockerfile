# Reusable ONBUILD base image triggering ONBUILD-wrapped rules
FROM python:3.12-slim AS onbuild-base
WORKDIR /usr/src/app

ONBUILD FROM alpine:3.19
ONBUILD MAINTAINER bad@example.com
ONBUILD ONBUILD RUN echo nested
ONBUILD ENV GITHUB_TOKEN=leak
ONBUILD RUN sudo apt-get update
ONBUILD RUN pip install flask
ONBUILD RUN apt-get install curl
ONBUILD RUN wget https://example.com/data.bin

USER 1000
CMD ["python3"]
