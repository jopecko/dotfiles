#!/usr/bin/env zsh

workspace=$1
# FOCUSED_WORKSPACE comes only with aerospace_workspace_change, not with the startup update.
focused=${FOCUSED_WORKSPACE:-$(aerospace list-workspaces --focused)}

if [[ $workspace == "$focused" ]]; then
    is_focused=on
else
    is_focused=off
fi

sketchybar --set "$NAME" background.drawing=$is_focused icon.highlight=$is_focused
