# Java Spring Boot multi-stage build with relative COPY and WORKDIR inheritance
FROM maven:3.9-eclipse-temurin-21 AS base-no-workdir
COPY pom.xml pom.xml
COPY src/ /build/src/

FROM base-no-workdir AS child-inherits-no-workdir
COPY settings.xml settings.xml

FROM eclipse-temurin:21-jre-alpine AS jre-with-workdir
WORKDIR /opt/spring
COPY app.jar app.jar

FROM jre-with-workdir AS jre-child
COPY extra.properties extra.properties

USER 10001
EXPOSE 8080
ENTRYPOINT ["java", "-jar", "/opt/spring/app.jar"]
