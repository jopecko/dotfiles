#!/usr/bin/env zsh

# Usage: add_aerospace_spaces <unfocused icon color>
add_aerospace_spaces() {
    local unfocused_icon_color=$1
    local focused_background=0xfff5a97f
    local dark=0xff24273a

    sketchybar --add event aerospace_workspace_change \
        --add event aerospace_service_mode_enabled_changed

    local workspace icon
    for workspace in $(aerospace list-workspaces --all); do
        icon=$workspace
        [[ $workspace == 1 ]] && icon=󰅶

        sketchybar --add item "space.$workspace" left \
            --set "space.$workspace" \
            icon="$icon" \
            icon.color="$unfocused_icon_color" \
            icon.highlight_color="$dark" \
            icon.padding_left=9 \
            icon.padding_right=9 \
            label.drawing=off \
            background.color="$focused_background" \
            background.drawing=off \
            click_script="aerospace workspace $workspace"
    done

    # One hidden item refreshes every workspace item, so each event queries aerospace once.
    sketchybar --add item spaces.refresh left \
        --set spaces.refresh \
        drawing=off \
        updates=on \
        script="$PLUGIN_SHARED_DIR/aerospace_space.sh" \
        --subscribe spaces.refresh aerospace_workspace_change front_app_switched space_windows_change

    sketchybar --add item aerospace_mode left \
        --set aerospace_mode \
        drawing=off \
        icon=󰒓 \
        icon.color="$dark" \
        label="SERVICE  r reset · f float · ⌫ close others · esc exit" \
        label.color="$dark" \
        label.padding_right=8 \
        background.color=0xffed8796 \
        background.drawing=on \
        script="$PLUGIN_SHARED_DIR/aerospace_mode.sh" \
        --subscribe aerospace_mode aerospace_service_mode_enabled_changed
}
