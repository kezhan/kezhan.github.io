#!/usr/bin/env python3
"""The ?v= numbers of the modules, compared with what is published (default: origin/pre-prod).
   SAME: a file has changed and is still asked with a number already published: a browser may keep the old copy.
   TWO: one file asked with two numbers. Harmless between two pages, a fault inside one page (two copies, two states).
   python3 outils-jeux/reunion/versions.py [base]              reads
   python3 outils-jeux/reunion/versions.py [base] --corriger   raises every SAME, then what asks for it, until nothing is left. Run it once, just before publishing."""
import subprocess, re, os, sys
sh = lambda *a: subprocess.run(a, capture_output=True, text=True, errors='replace').stdout
arg = [a for a in sys.argv[1:] if not a.startswith('--')]
base = arg[0] if arg else 'origin/pre-prod'
pat = re.compile(r'''(["'(`])([^"'(`\s?]+\.(?:js|css))\?v=(\d+)''')
hors = lambda f: '/outils/' in f or f.startswith('outils-jeux/')
cible = lambda f, u: u.lstrip('/') if u.startswith('/') else os.path.normpath(os.path.join(os.path.dirname(f), u))
lire = lambda f: open(f, encoding='utf8', errors='surrogateescape', newline='').read() if os.path.exists(f) else ''

def refs(get, files):
    r = {}
    for f in files:
        for m in pat.finditer(get(f)): r.setdefault(cible(f, m[2]), {}).setdefault(int(m[3]), set()).add(f)
    return r

fichiers = [f for f in sh('git', 'ls-files').split('\n') if f.endswith(('.js', '.html')) and not hors(f)]
vieux = [f.split(':', 1)[1] for f in sh('git', 'grep', '-lE', r'\.(js|css)\?v=[0-9]', base, '--', '*.js', '*.html').split('\n') if f]
O = refs(lambda f: sh('git', 'show', base + ':' + f), [f for f in vieux if not hors(f)])
for tour in range(12):
    ch = [f for f in sh('git', 'diff', '--name-only', '--diff-filter=M', base).split('\n') if f.endswith(('.js', '.css')) and not hors(f)]
    N = refs(lire, fichiers)
    meme = [f for f in ch if f in N and f in O and set(N[f]) & set(O[f])]
    if '--corriger' not in sys.argv or not meme: break
    neuf = {f: max(list(N[f]) + list(O[f])) + 1 for f in meme}
    for q in {x for f in meme for v in N[f].values() for x in v}:
        s = lire(q); t = pat.sub(lambda m: m[1] + m[2] + '?v=' + str(neuf.get(cible(q, m[2]), m[3])), s)
        if t != s: open(q, 'w', encoding='utf8', errors='surrogateescape', newline='').write(t)
    print('raised:', ', '.join(f + ' ' + str(v) for f, v in sorted(neuf.items())))
for f in meme: print('SAME', f, sorted(N[f]), 'asked by', ', '.join(sorted(x for v in N[f].values() for x in v)[:6]))
for f, v in sorted(N.items()):
    if len(v) > 1: print('TWO ', f, {k: sorted(x)[:3] for k, x in sorted(v.items())})
sys.exit(1 if meme else 0)
