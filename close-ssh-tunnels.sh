#!/bin/sh

kill $(ps aux | grep '50034' | awk '{print $2}')
wait
kill $(ps aux | grep '50333' | awk '{print $2}')
wait
if [ $? -eq 0 ]
then
  exit 0
else
  exit 1
fi
