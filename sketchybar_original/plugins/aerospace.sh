#!/usr/bin/env bash

# make sure it's executable with:
# chmod +x ~/.config/sketchybar/plugins/aerospace.sh

# if [ "$1" = "$FOCUSED_WORKSPACE" ]; then
#     sketchybar --set $NAME background.drawing=on
# else
#     sketchybar --set $NAME background.drawing=off
# fi

# ----
# SID=$1

# # Apps in deze workspace ophalen (uniek, gescheiden door spaties)
# APPS=$(aerospace list-windows --workspace "$SID" --format "%{app-name}" 2>/dev/null \
#        | sort -u | paste -sd " " -)

# if [ -z "$APPS" ]; then
#     LABEL="$SID"
# else
#     LABEL="$SID: $APPS"
# fi

# if [ "$SID" = "$FOCUSED_WORKSPACE" ]; then
#     sketchybar --set "$NAME" background.drawing=on label="$LABEL"
# else
#     sketchybar --set "$NAME" background.drawing=off label="$LABEL"
# fi

# ---

source "$CONFIG_DIR/helpers/icon_map.sh"

SID=$1

# Verzamel unieke app-glyphs voor deze workspace
ICON_STRIP=""
while IFS= read -r app; do
    [ -z "$app" ] && continue
    __icon_map "$app"
    # Als het script terugvalt op de default, toon dan de app-naam
    if [ "$icon_result" = ":default:" ]; then
        ICON_STRIP+="[$app] "
    else
        ICON_STRIP+="$icon_result "
    fi

done < <(aerospace list-windows --workspace "$SID" --format "%{app-name}" 2>/dev/null | sort -u)

if [ "$SID" = "$FOCUSED_WORKSPACE" ]; then
    sketchybar --set "$NAME" background.drawing=on \
                              icon="$SID" \
                              label="$ICON_STRIP"
else
    sketchybar --set "$NAME" background.drawing=off \
                              icon="$SID" \
                              label="$ICON_STRIP"
fi
