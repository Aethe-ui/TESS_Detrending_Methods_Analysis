#!/bin/zsh
cd "${0:A:h}"
export PATH="/usr/local/bin:/opt/homebrew/bin:$PATH"
echo "TESS Explorer • Keep this window open. Press Control-C to stop."
echo "If the browser doesn't open, visit http://127.0.0.1:7842"
Rscript --vanilla expo/launch.R
