#!/bin/bash
# Starts the Problem Set 4 website on http://localhost:8000
# Usage (in Terminal):  bash ~/Desktop/mss2004-replication/start_website.sh
# Stop with Ctrl + C.

cd "$(dirname "$0")/website" || exit 1
PORT=8000
echo "Website running at http://localhost:$PORT  (stop with Ctrl + C)"
( sleep 1 && open "http://localhost:$PORT" ) &
python3 -m http.server "$PORT"
