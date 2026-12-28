#!/usr/bin/env python3
"""PNG ou JPEG -> WebP, sans perte par défaut : la même image au pixel près, un quart à deux tiers plus légère.
python3 outils-jeux/webp.py [--qualite=92] [--garder] FICHIER_OU_DOSSIER …     (pip install pillow numpy)
Sans perte, chaque image est relue et comparée avant que l'ancienne ne soit enlevée (l'historique la garde) ; --garder la laisse.
--qualite=N : avec perte, pour une grande image peinte ou une photo ; regarder avant et après, côte à côte. Un WebP plus lourd n'est pas écrit.
Ensuite : changer les appels (chercher aussi les noms fabriqués dans le code), les listes hors ligne et sources.md."""
import io, os, pathlib, sys
from concurrent.futures import ProcessPoolExecutor
import numpy as np
from PIL import Image
options = [a for a in sys.argv[1:] if a.startswith("--")]
qualite = next((int(a.split("=")[1]) for a in options if a.startswith("--qualite=")), None)


def une(f):
    im = Image.open(f); im = im.convert("RGBA"); opaque = im.getextrema()[3][0] == 255; im = im.convert("RGB") if opaque else im
    b = io.BytesIO()
    if qualite: im.save(b, "WEBP", quality=qualite, method=6, alpha_quality=100, use_sharp_yuv=True)
    else:
        im.save(b, "WEBP", lossless=True, quality=80, method=5)
        x, y = (np.asarray(i.convert("RGBA")) for i in (im, Image.open(b))); vu = x[..., 3] > 0      # sous un point tout à fait transparent, la couleur ne compte pas
        assert (x[..., 3] == y[..., 3]).all() and (x[vu] == y[vu]).all(), f
    avant = f.stat().st_size
    if b.tell() >= avant: return f, avant, avant
    f.with_suffix(".webp").write_bytes(b.getvalue())
    if "--garder" not in options: os.remove(f)
    return f, avant, b.tell()


if __name__ == "__main__":
    fichiers = [x for a in sys.argv[1:] if not a.startswith("--") for p in [pathlib.Path(a)] for x in ([p] if p.is_file() else sorted(q for q in p.rglob("*") if q.suffix in (".png", ".jpg")))]
    with ProcessPoolExecutor() as ex: r = list(ex.map(une, fichiers, chunksize=4))
    for f, a, b in r:
        if a == b: print("laissée, elle serait plus lourde :", f)
    print(f"{len(r)} images : {sum(x[1] for x in r) / 1e6:.1f} Mo -> {sum(x[2] for x in r) / 1e6:.1f} Mo")
