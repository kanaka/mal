FROM ubuntu:24.04
MAINTAINER rococo <rococo.baroquelogic@gmail.com>
LABEL org.opencontainers.image.source=https://github.com/kanaka/mal
LABEL org.opencontainers.image.description="mal test container: cobol"

RUN apt-get -y update
RUN DEBIAN_FRONTEND=noninteractive apt-get -y install make python3
RUN ln -fs /usr/bin/python3 /usr/local/bin/python

RUN mkdir -p /mal
WORKDIR /mal

RUN DEBIAN_FRONTEND=noninteractive apt-get -y install gnucobol
