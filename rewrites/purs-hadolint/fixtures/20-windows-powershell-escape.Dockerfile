# escape=`
# hadolint shell=powershell
# Windows container Dockerfile with backtick escape and PowerShell pragma
ARG WINDOWS_VERSION=ltsc2022
FROM mcr.microsoft.com/windows/servercore:${WINDOWS_VERSION} AS win-builder
SHELL ["powershell", "-Command", "$ErrorActionPreference = 'Stop';"]

WORKDIR C:\app
COPY src\ C:\app\src\

RUN Write-Host "Building app" | Out-Null ; `
    Write-Host "Done"

CMD ["powershell", "-NoLogo"]
