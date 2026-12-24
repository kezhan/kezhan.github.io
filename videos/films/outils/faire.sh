#!/bin/bash
# outils/faire.sh fichier.py Scene…  : tourne et encode ../<scene>.mp4 (720p, lecture dès les premiers octets) ; MANIM = le programme manim
cd "$(dirname "$0")"; M=${MANIM:-manim}; T=${TMPDIR:-/tmp}/films; f=$1; shift
for s in "$@"; do $M -qm --fps 30 --media_dir "$T/$s" --progress_bar none -v ERROR "$f" "$s" || exit 1; n=$(echo "$s" | tr 'A-Z' 'a-z')
ffmpeg -v error -y -i "$(find "$T/$s" -name "$s.mp4")" -an -c:v libx264 -preset slow -crf 26 -pix_fmt yuv420p -tune animation -movflags +faststart "../$n.mp4"; ffmpeg -v error -y -ss $(python3 -c "import json,sys; d=json.load(open('../$n.json')); p=[x[0] for x in d['paroles']]; print(p[round(len(p)*.6)]+1.5)") -i "../$n.mp4" -frames:v 1 -vf scale=640:-1 -q:v 4 "../$n.jpg"; echo "$n $(du -h ../$n.mp4 | cut -f1)"; done
