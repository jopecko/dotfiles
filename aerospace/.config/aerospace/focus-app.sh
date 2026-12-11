#!/bin/sh
# Usage: focus-app.sh <app name as aerospace list-windows shows it>
# Focuses the app's first window on any workspace, or starts the app.

app=$1
window_id=$(aerospace list-windows --monitor all --format '%{window-id}|%{app-name}' |
    awk -F '|' -v app="$app" '$2 == app { print $1; exit }')

if [ -n "$window_id" ]; then
    exec aerospace focus --window-id "$window_id"
fi

exec open -a "$app"
