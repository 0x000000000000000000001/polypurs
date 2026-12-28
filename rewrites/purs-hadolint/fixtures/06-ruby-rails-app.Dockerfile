# Ruby on Rails application exercising gem pinning and asset pipeline
FROM ruby:3.3.3-slim-bookworm AS rails-base
WORKDIR /rails

RUN apt-get update && apt-get install -y --no-install-recommends \
        build-essential=12.9 \
        libpq-dev=15.7-0+deb12u1 \
    && rm -rf /var/lib/apt/lists/*

RUN gem install bundler rails
RUN gem install puma:6.4.2 sidekiq:7.2.4 --no-document
RUN gem install nokogiri -v 1.16.5 -- --use-system-libraries

COPY Gemfile Gemfile.lock /rails/
RUN bundle install --jobs 4

COPY . /rails/
LABEL com.docker.reserved="bad" \
      org.example.app="rails-store" \
      InvalidUpper="bad"

USER 1000
EXPOSE 3000
CMD ["bundle", "exec", "rails", "server", "-b", "0.0.0.0"]
