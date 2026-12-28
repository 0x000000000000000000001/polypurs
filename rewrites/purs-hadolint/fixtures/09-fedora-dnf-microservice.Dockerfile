# Fedora / UBI microdnf and dnf microservice
FROM fedora:40 AS dnf-stage
WORKDIR /opt/svc

ARG CURL_VER=8.6.0
ENV ZLIB_VER=1.3.1

RUN dnf install nginx
RUN dnf install -y --releasever 40 "curl-${CURL_VER}" "zlib-${ZLIB_VER}" && dnf clean all
RUN microdnf install -y jq-1.7.1 && microdnf clean all
RUN microdnf install -y tar && rm -rf /var/cache/libdnf5/*
RUN dnf module install -y ruby && dnf clean all
RUN dnf --mount-fake=1 --version || true

COPY svc.conf /opt/svc/svc.conf
USER 1000
CMD ["/usr/sbin/nginx", "-g", "daemon off;"]
