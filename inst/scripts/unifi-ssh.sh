#!/bin/sh

kill $(ps aux | grep '50034' | awk '{print $2}')
wait
kill $(ps aux | grep '50333' | awk '{print $2}')
wait
nohup ssh -NL localhost:50333:10.12.3.154:50333 julien@tunnel.leesu.fr -vvv &
nohup ssh -NL localhost:50034:10.12.3.154:50034 julien@tunnel.leesu.fr -vvv &

if [ $? -eq 0 ]
then
  exit 0
else
  exit 1
fi
