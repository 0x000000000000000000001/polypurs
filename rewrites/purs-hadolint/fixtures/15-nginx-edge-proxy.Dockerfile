# Nginx edge proxy with archive extraction (DL3010) and ADD checks
FROM alpine:3.19 AS edge
WORKDIR /etc/nginx

COPY bundles/site.tar.gz /etc/nginx/site.tar.gz
COPY bundles/assets.tar /etc/nginx/assets.tar
COPY nginx.conf /etc/nginx/nginx.conf

RUN tar -xzf /etc/nginx/site.tar.gz -C /usr/share/nginx/html
RUN apk add --no-cache nginx=1.24.0-r16

ADD https://example.com/certs.pem /etc/nginx/certs.pem
ADD themes.tar.bz2 /usr/share/nginx/themes/
ADD README.md /etc/nginx/README.md

USER 101
EXPOSE 80 443
CMD ["nginx", "-g", "daemon off;"]
