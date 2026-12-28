# PHP 8.3 service covering pecl, composer, and pie pinning rules
FROM php:8.3-fpm-bookworm AS php-builder
WORKDIR /var/www/html

RUN pecl install redis
RUN pecl install xdebug-3.3.2 apcu-5.1.23
RUN pecl install redis-beta
RUN pecl install -D 'enable-redis-igbinary="yes"' igbinary-3.2.15

RUN composer require monolog/monolog
RUN composer require symfony/console:^7.0 guzzlehttp/guzzle=7.8.1
RUN composer global require phpstan/phpstan 1.11.0
RUN composer require psr/log:*

RUN pie install xdebug/xdebug
RUN pie install xdebug/xdebug:^3.4
RUN pie install --with-php-config=/usr/local/bin/php-config phpredis/phpredis:^6.0

COPY src/ /var/www/html/src/
COPY composer.json composer.lock /var/www/html/

USER 33
EXPOSE 9000
CMD ["php-fpm"]
