#!/usr/bin/env zsh

# Usage: add_aerospace_spaces <unfocused icon color>
add_aerospace_spaces() {
    local unfocused_icon_color=$1
    local focused_background=0xfff5a97f
    local focused_icon_color=0xff24273a

    sketchybar --add event aerospace_workspace_change

    local workspace icon
    for workspace in $(aerospace list-workspaces --all); do
        icon=$workspace
        [[ $workspace == 1 ]] && icon=󰅶

        sketchybar --add item "space.$workspace" left \
            --set "space.$workspace" \
            icon="$icon" \
            icon.color="$unfocused_icon_color" \
            icon.highlight_color="$focused_icon_color" \
            icon.padding_left=9 \
            icon.padding_right=9 \
            label.drawing=off \
            background.color="$focused_background" \
            background.drawing=off \
            click_script="aerospace workspace $workspace" \
            script="$PLUGIN_SHARED_DIR/aerospace_space.sh $workspace" \
            --subscribe "space.$workspace" aerospace_workspace_change
    done
}
