# Enterprise Rocky Linux / RHEL yum image
FROM rockylinux:9.3 AS rhel-base
WORKDIR /opt/enterprise

ARG HTTPD_VER=2.4.57
ENV OPENSSL_VER=3.0.7

RUN yum install httpd
RUN yum install -y nginx-1.20.1 && yum clean all
RUN yum install -y "httpd-${HTTPD_VER}" "openssl-${OPENSSL_VER}" && yum clean all
RUN yum install -y "mod_ssl-${UNDEFINED_VER}" && rm -rf /var/cache/yum/*
RUN yum module install -y nodejs:20 && yum clean all
RUN yum module install -y postgresql && yum clean all

COPY entrypoint.sh /opt/enterprise/entrypoint.sh
USER 1001
EXPOSE 80 443
ENTRYPOINT ["/opt/enterprise/entrypoint.sh"]
