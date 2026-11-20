#!/bin/bash

docker build . -t bios611

docker run -it \
 -p 8787:8787 \
 -v "$(pwd):/home/rstudio/work" \
 -e USERID=$(id -u) -e GROUPID=$(id -g) \
 -e PASSWORD=mypass \
bios611
