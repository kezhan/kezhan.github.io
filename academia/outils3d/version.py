#!/usr/bin/env python3
"""Nouvelle version d'Académia après un changement fait ici : python3 academia/outils3d/version.py
Le numéro vient du contenu ; il est écrit dans index.html (?v=), precache.json et sw.js, pour que les appareils qui ont déjà le jeu reçoivent la suite.
Les scripts et styles cités par index.html entrent dans la coquille (jouer sans réseau). La 3D n'y est pas : elle ne se garde que chez ceux qui l'ouvrent,
mais ses modèles ont leur empreinte, pour ne pas être téléchargés à nouveau à chaque version."""
import hashlib, json, pathlib, re
R = pathlib.Path(__file__).resolve().parent.parent
page, sw = (R / "index.html").read_text("utf-8"), (R / "sw.js").read_text("utf-8")
liste = json.loads((R / "precache.json").read_text("utf-8"))
numero, avant = re.search(r'VERSION_SW = "([\d.]+)-(\w+)"', sw).groups()
nue = page.replace("?v=" + avant, "")
# les images et les voix : une empreinte chacune ; sans elle, un appareil garderait l'ancien dessin d'une version à l'autre
fichiers = liste["fichiers"]; empreinte = lambda c: (lambda b: hashlib.sha1(b"blob %d\0" % len(b) + b).hexdigest()[:12])((R / c).read_bytes())      # celle de git
connus = {c for c in fichiers if (R / c).exists()} | {f.relative_to(R).as_posix() for d in ("assets/hd/accessoires/portes", "assets/leger/accessoires/portes", "assets/hd/accessoires/marches", "assets/leger/accessoires/marches", "assets/hd/marches", "assets/leger/marches", "assets/3d") for f in (R / d).glob("*.*")}
neufs = {c: empreinte(c) for c in sorted(connus)}; changes = [c for c in neufs if fichiers.get(c) != neufs[c]]; liste["fichiers"] = neufs
h = hashlib.sha256(nue.encode()); h.update(json.dumps(neufs).encode())
for f in sorted([*R.glob("js/**/*.js"), *R.glob("*.css"), *R.glob("assets/3d/*")]): h.update(f.relative_to(R).as_posix().encode() + f.read_bytes())
neuf = h.hexdigest()[:9]
if neuf == avant: raise SystemExit("rien de changé : " + avant)
page = page.replace("?v=" + avant, "?v=" + neuf)
cites = re.findall(r'(?:src|href)="((?:js/|style)[^"]+\?v=' + neuf + ')"', page)
for c in cites: assert (R / c.split("?")[0]).exists(), c
coquille = [u.replace("?v=" + avant, "?v=" + neuf) for u in liste["coquille"]]
ajouts = [c for c in cites if c not in coquille]
liste["coquille"] = coquille + ajouts; liste["version"] = f"{numero}-{neuf}"
(R / "index.html").write_text(page, "utf-8"); (R / "sw.js").write_text(sw.replace(f'"{numero}-{avant}"', f'"{numero}-{neuf}"'), "utf-8")
compact = "\n" not in (R / "precache.json").read_text("utf-8").strip()
(R / "precache.json").write_text(json.dumps(liste, ensure_ascii=False, separators=(",", ":")) if compact else json.dumps(liste, ensure_ascii=False, indent=1), "utf-8")
print(avant, "->", neuf, "| ajoutés à la coquille :", ajouts, "| images changées :", len(changes))
