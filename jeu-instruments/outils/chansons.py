#!/usr/bin/env python3
"""python3 jeu-instruments/outils/chansons.py [--verifier]
Écrit jeu-instruments/chansons.js à partir des chansons de partitions/outils/chansons : mêmes notes, mêmes accords, mêmes paroles.
On ne modifie jamais chansons.js à la main. Avec --verifier : dit seulement si le fichier est à jour (code 1 sinon).

Le xylophone des enfants et la flûte à bec des débutants jouent les notes naturelles. Une chanson n'entre donc que si l'on peut la déplacer
tout entière pour qu'elle tienne, sans dièse ni bémol, de do (60) à do aigu (72), ou à ré aigu (74) pour la flûte seule."""
import json, os, runpy, sys
from fractions import Fraction as F
ICI = os.path.dirname(os.path.abspath(__file__)); RACINE = os.path.join(ICI, '..', '..'); DOSSIER = os.path.join(RACINE, 'partitions', 'outils')
sys.dont_write_bytecode = True; sys.path.insert(0, DOSSIER)
import graver
NATURELLES = {0, 2, 4, 5, 7, 9, 11}
LANGUES = ['fr', 'en', 'de', 'it', 'lb', 'zh']


def nombre(x): return int(x) if x == int(x) else round(float(x), 4)


def lire(nom):
    c = runpy.run_path(os.path.join(DOSSIER, 'chansons', nom + '.py'))['CHANSON']; a, b = map(int, c['mesure'].split('/'))
    mes = F(4 * a, b); lev = F(c.get('levee', 0)).limit_denominator(16) % mes
    jet, total = graver.lire(c['melodie'], mes, lev, nom); notes = graver.jouees(jet); hs = [n['m'] for n in notes]
    choix = [t for t in range(-24, 25) if all((h + t) % 12 in NATURELLES for h in hs) and min(hs) + t >= 60 and max(hs) + t <= 74]
    if not choix:      # la version « sous cinq doigts » du piano, si elle ne change que deux notes au plus, et seulement d'octave (Frère Jacques)
        cinq = graver.jouees(graver.lire(c['cinq_doigts'], mes, lev, nom)[0]); autres = [(x['m'], y['m']) for x, y in zip(notes, cinq) if x['m'] != y['m']]
        if len(cinq) != len(notes) or len(autres) > 2 or any((x - y) % 12 for x, y in autres): return None
        notes = cinq; hs = [n['m'] for n in notes]; choix = [t for t in range(-24, 25) if all((h + t) % 12 in NATURELLES for h in hs) and min(hs) + t >= 60 and max(hs) + t <= 72]
        if not choix: return None
    t = min(choix, key=lambda t: (max(hs) + t > 72, abs(t), t))      # d'abord les huit lames, puis le moins loin de la partition
    acc, _ = graver.lire_accords(c['accords'], mes, lev); paroles = {}
    for l in LANGUES:
        s = graver.syllabes(c['paroles'][l]); assert len(s) == len(notes), nom + ' ' + l
        paroles[l] = ' '.join(x.replace(' ', '~').replace('\u00a0', '~') or '_' for x in s)
    return {'id': nom, 'titre': c['titre'], 'dessin': c['dessin'], 'origine': c['origine'], 'mesure': c['mesure'], 'levee': nombre(lev), 'tempo': c['tempo'], 'debut': c['debut'], 'duree': nombre(total),
            'notes': [[nombre(n['t']), nombre(n['fin'] - n['t']), n['m'] + t] for n in notes],
            'accords': [[nombre(x['t']), nombre(x['d']), (x['b'] + t) % 12, sorted({(p + t) % 12 for p in x['c']})] for x in acc if x['c']], 'paroles': paroles}


def facile(c):
    """du plus simple au plus long : peu de notes différentes, puis peu de notes"""
    h = [n[2] for n in c['notes']]; return len(set(h)) * 12 + len(h) + sum(4 for a, b in zip(h, h[1:]) if abs(a - b) > 5) + sum(1 for n in c['notes'] if n[1] < 0.5) * 2


def main():
    noms = sorted(f[:-3] for f in os.listdir(os.path.join(DOSSIER, 'chansons')) if f.endswith('.py')); l = [c for c in map(lire, noms) if c]; l.sort(key=facile)
    texte = '// Fait par outils/chansons.py à partir de partitions/outils/chansons : ne pas modifier à la main.\n// notes : [début, durée, hauteur] en noires et en demi-tons (60 = do écrit sous la portée) ; accords : [début, durée, basse, notes]\n(function (r) {\n  var C = [\n' \
        + ',\n'.join('    ' + json.dumps(c, ensure_ascii=False, separators=(',', ':')) for c in l) + '\n  ];\n  if (typeof module !== \'undefined\' && module.exports) module.exports = C; else r.Chansons = C;\n})(this);\n'
    f = os.path.join(ICI, '..', 'chansons.js')
    if '--verifier' in sys.argv:
        ok = os.path.exists(f) and open(f, encoding='utf-8').read() == texte; print('chansons.js est à jour' if ok else 'chansons.js n’est plus à jour : python3 jeu-instruments/outils/chansons.py'); sys.exit(0 if ok else 1)
    open(f, 'w', encoding='utf-8').write(texte); print(len(l), 'chansons sur', len(noms), ':', ', '.join('%s%s' % (c['id'], '*' if max(n[2] for n in c['notes']) > 72 else '') for c in l))


main()
