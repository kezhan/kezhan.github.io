#!/usr/bin/env python3
"""Fabrique ../drapeaux.js : les drapeaux, aux proportions et aux teintes de https://github.com/hampusborgos/country-flags (dessins repris de Wikimedia Commons, domaine public).
   python3 jeu-pays/outils/drapeaux.py DOSSIER      DOSSIER contient nl.svg, lu.svg… (dossier svg de ce dépôt)"""
import json, os, re, sys
D = sys.argv[1]; ICI = os.path.dirname(os.path.abspath(__file__))
LISTE = ('nl lu id mc pl no is td ro au nz sn ml jp ca ch at lv pe ge '                      # les paires
         'dk se fi gb fj tv et gh gn cm bj bf cg gw tg st fr it ie be ru si sk cz bg rs hr jo ae kw ps ye sd tr tn dz pk az my co ec ve hn sv ni gt cr').split()
out, gros = {}, []
for k in LISTE:
    s = open(os.path.join(D, k + '.svg'), encoding='utf8').read()
    s = re.sub(r'<\?xml.*?\?>|<!--.*?-->|<!DOCTYPE.*?>|<title>.*?</title>|<metadata.*?</metadata>', '', s, flags=re.S)
    t = re.search(r'<svg[^>]*>', s, re.S).group(0); vb = re.search(r'viewBox="([^"]+)"', t)
    v = [float(x) for x in re.split(r'[ ,]+', vb.group(1).strip())] if vb else [0, 0] + [float(re.search(n + r'="([\d.]+)', t).group(1)) for n in ('width', 'height')]
    fond = re.search(r'\sfill="([^"]+)"', t); d = s[s.index(t) + len(t):s.rindex('</svg>')].strip(); d = re.sub(r'\s+', ' ', d).replace('xlink:href', 'href')
    if len(d) > 9000: gros.append((k, len(d))); continue
    for i in set(re.findall(r'\bid="([^"]+)"', d)): d = re.sub(r'(id="|href="#|url\(#)' + re.escape(i) + r'(?=["\)])', lambda m: m.group(1) + 'dr-' + k + '-' + i, d)
    if fond: d = '<g fill="' + fond.group(1) + '">' + d + '</g>'
    n = lambda x: ('%.4f' % x).rstrip('0').rstrip('.'); out[k] = [' '.join(n(x) for x in v), d]
print(len(out), 'drapeaux ; trop lourds :', gros, '; total', sum(len(x[1]) for x in out.values()))
open(os.path.join(ICI, '..', 'drapeaux.js'), 'w', encoding='utf8').write('/* Fabriqué par outils/drapeaux.py : ne pas modifier à la main. [cadre, dessin] ; github.com/hampusborgos/country-flags, d\'après Wikimedia Commons, domaine public. */\n(function (R) { var T = ' + json.dumps(out, ensure_ascii=False, separators=(',', ':')) + ";\n  R.Drapeaux = T; if (typeof module !== 'undefined' && module.exports) module.exports = T; })(typeof window !== 'undefined' ? window : globalThis);\n")
for k in 'nl lu mc id no is'.split(): print(k, out[k])
