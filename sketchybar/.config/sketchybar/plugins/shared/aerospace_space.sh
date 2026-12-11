#!/usr/bin/env zsh

# FOCUSED_WORKSPACE comes only with aerospace_workspace_change, not with other events.
focused=${FOCUSED_WORKSPACE:-$(aerospace list-workspaces --focused)}
occupied=(${(f)"$(aerospace list-workspaces --monitor all --empty no)"})

args=()
for workspace in $(aerospace list-workspaces --all); do
    is_focused=off
    [[ $workspace == "$focused" ]] && is_focused=on

    is_shown=off
    [[ $is_focused == on || ${occupied[(Ie)$workspace]} -gt 0 ]] && is_shown=on

    args+=(--set "space.$workspace" drawing=$is_shown background.drawing=$is_focused icon.highlight=$is_focused)
done

sketchybar "${args[@]}"
