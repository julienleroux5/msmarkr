#!/bin/sh

kill $(ps aux | grep '50034' | awk '{print $2}')
wait
kill $(ps aux | grep '50333' | awk '{print $2}')
wait
nohup ssh -NL 50333:localhost:50333 leesuweb &
nohup ssh -NL 50034:localhost:50034 leesuweb &

if [ $? -eq 0 ]
then
  exit 0
else
  exit 1
fi
