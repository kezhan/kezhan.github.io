#!/usr/bin/env python3
"""python3 -I jeu-recits/outils/images-vraies.py : prend sur Wikimedia Commons les gravures qui manquent dans jeu-recits/vraies/.
Une seule demande à la fois, quinze secondes entre deux, et l'on attend ce que demande Retry-After. Une image déjà là n'est pas redemandée.
Pour en ajouter une : une ligne dans IMAGES, relancer, REGARDER l'image, puis écrire sa légende dans vraies.js et sa source dans outils-jeux/sources.md. Domaine public seulement."""
import hashlib, os, tempfile, time, urllib.error, urllib.parse, urllib.request
ICI = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
# id : (nom du fichier, le cadre gardé en pixels de l'original : sans le titre anglais ni la marge)
IMAGES = {
    'cosette': ('Ebcosette.jpg', (8, 14, 702, 1072)),
    # « Poucet3.JPG » (Gustave Doré ?) a été refusée le 28 décembre 2026 : à prendre et à regarder avant de l'inscrire ici
}
UA = {'User-Agent': 'JeuxEducatifsStatic/1.0 (non-commercial educational site)'}


def prendre(u):
    for _ in range(4):
        try:
            return urllib.request.urlopen(urllib.request.Request(u, headers=UA), timeout=60).read()
        except urllib.error.HTTPError as e:
            if e.code not in (429, 503): raise
            a = e.headers.get('Retry-After'); print('  patience', e.code, a, flush=True); time.sleep(max(45, int(a) if a and a.isdigit() else 60))
    raise OSError('trop de refus, relancer plus tard')


def main():
    from PIL import Image
    for i, (nom, cadre) in IMAGES.items():
        f = ICI + '/vraies/' + i + '.webp'
        if os.path.exists(f): continue
        n = nom.replace(' ', '_'); h = hashlib.md5(n.encode()).hexdigest()
        try:
            o = prendre('https://upload.wikimedia.org/wikipedia/commons/%s/%s/%s' % (h[0], h[:2], urllib.parse.quote(n)))
        except Exception as e:      # refusée : on passe à la suivante, une autre fois peut-être
            print('✗', i, e, flush=True); time.sleep(15); continue
        with tempfile.TemporaryDirectory() as t:
            open(t + '/a', 'wb').write(o); im = Image.open(t + '/a').convert('RGB').crop(cadre); im.thumbnail((500, 900)); im.save(f, 'WEBP', quality=72, method=6)
        print('✓', i, im.size, os.path.getsize(f), flush=True); time.sleep(15)


if __name__ == '__main__':
    main()
