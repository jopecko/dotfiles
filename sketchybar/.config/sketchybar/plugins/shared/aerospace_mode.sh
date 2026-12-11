#!/usr/bin/env zsh

if [[ $AEROSPACE_SERVICE_MODE_ENABLED == true ]]; then
    sketchybar --set "$NAME" drawing=on
else
    sketchybar --set "$NAME" drawing=off
fi
