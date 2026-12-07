#!/bin/bash


f=/tmp/aerospace_prev_ws
[ -f "$f" ] || exit 0
age=$(( $(date +%s) - $(stat -f %m "$f") ))
if [ "$age" -le 2 ]; then
  aerospace move-node-to-workspace --focus-follows-window "$(cat "$f")"
fi
