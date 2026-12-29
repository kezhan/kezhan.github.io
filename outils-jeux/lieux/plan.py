#!/usr/bin/env python3
"""Draws the plan of a place written by extraire.py, to check it by eye: python3 outils-jeux/lieux/plan.py place.json plan.svg [half-width in metres]"""
import json, sys
R = json.load(open(sys.argv[1], encoding='utf8')); D = float(sys.argv[3]) if len(sys.argv) > 3 else 400; C = {'playground': '#f6a04d', 'pitch': '#5fb07a', 'park': '#a9d18e', 'school': '#fff2c9', 'grass': '#b9dca0', 'forest': '#7cab6a', 'wood': '#7cab6a', 'parking': '#c9ccd3'}
s = [f'<svg xmlns="http://www.w3.org/2000/svg" viewBox="{-D} {-D} {2 * D} {2 * D}" font-family="sans-serif"><rect x="{-D}" y="{-D}" width="{2 * D}" height="{2 * D}" fill="#e9efdf"/>']; P = lambda p: ' '.join(f'{x},{z}' for x, z in p)
aire = lambda p: abs(sum(a[0] * b[1] - b[0] * a[1] for a, b in zip(p, p[1:] + p[:1])))
for t in sorted(R['terrains'], key=lambda t: -aire(t['p'])): s.append(f'<polygon points="{P(t["p"])}" fill="{C.get(t.get("c"), "#dfe8cf")}" stroke="#0002"><title>{t.get("c")}</title></polygon>')
for t in R['eau']: s.append(f'<polygon points="{P(t["p"])}" fill="#7cc0e8"/>')
for t in R['chemins']: k = t.get('c') in ('footway', 'path', 'steps', 'pedestrian', 'cycleway'); s.append(f'<polyline points="{P(t["p"])}" fill="none" stroke="{"#fff" if k else "#9aa0ab"}" stroke-width="{2 if k else 6}"/>')
for t in R['batiments']: s.append(f'<polygon points="{P(t["p"])}" fill="{"#d8694f" if t.get("n") else "#b98a72"}" stroke="#542"/>')
for t in R['points']:
    if 'p' in t: s.append(f'<circle cx="{t["p"][0]}" cy="{t["p"][1]}" r="{2.2 if t["c"] == "tree" else 1}" fill="{"#3f7d3a" if t["c"] == "tree" else "#223"}"/>')
for t in R['batiments']:
    if t.get('n'): x = sum(q[0] for q in t['p']) / len(t['p']); z = sum(q[1] for q in t['p']) / len(t['p']); s.append(f'<text x="{x}" y="{z}" font-size="{D / 36}" text-anchor="middle" stroke="#fff" stroke-width="{D / 200}" paint-order="stroke">{t["n"].replace("&", "&amp;")}</text>')
open(sys.argv[2], 'w', encoding='utf8').write(''.join(s) + '</svg>')
