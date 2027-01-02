"""Écrit jeux/hors-ligne.json : tout ce qu'il faut garder pour jouer sans réseau, avec la taille et l'empreinte de chaque fichier.

Lancé par .github/workflows/static.yml juste avant l'envoi vers Pages, après ajouter_mesure.py : la liste suit donc toujours
les vrais fichiers publiés, sans que personne y pense. Le dépôt ne contient pas ce fichier. Lu par jeux/hors-ligne.js.

    python .github/liste_hors_ligne.py [racine] [sortie]

{ "v": empreinte de l'ensemble, "paquets": { "jeux": [[chemin, taille, empreinte], …], "piano": […] } }
"""
from __future__ import annotations

import hashlib
import json
import re
import sys
from pathlib import Path

JEUX = re.compile(r"^(jeu-[^/]+|jeux|joueurs|cartes|univers|ecriture|cahier|ile-des-jeux|polices|calendriers-avent|videos)/|^academia/donnees/|^mesure\.js$")
AILLEURS = re.compile(r"\.\./((?:academia|partitions)/[A-Za-z0-9_./-]+\.[a-z0-9]+)")   # ce que les jeux empruntent à leurs voisins
SANS = re.compile(r"/outils/|/\.|(^|/)verifier\.js$|\.essai\.|\.(md|py|sh|txt|map)$|/apercu\.jpg$|^jeux/hors-ligne\.json$|^polices/(inter|manrope|montserrat|open-sans|barlow)-")   # ces polices-là ne servent qu’aux pages à lire


def main() -> int:
    racine = Path(sys.argv[1] if len(sys.argv) > 1 else ".").resolve()
    tous = {p.relative_to(racine).as_posix(): p for p in racine.rglob("*") if p.is_file() and ".git" not in p.relative_to(racine).parts}
    jeux = {c for c in tous if JEUX.search(c) and not SANS.search(c)}
    empruntes = set()
    for c in jeux:
        if c.endswith((".html", ".js", ".css")):
            empruntes |= {m for m in AILLEURS.findall(tous[c].read_text(encoding="utf-8", errors="ignore")) if m in tous}
    # l'aide des partitions et leur sommaire vont avec le piano ; un jeu qui en emprunte un fichier l'a aussi
    empruntes = {c for c in empruntes if not c.endswith(".html")}
    piano = {c for c in tous if c.startswith("partitions/") and not SANS.search(c)} - empruntes

    def ligne(c: str) -> list:
        o = tous[c].read_bytes()
        return [c, len(o), hashlib.sha256(o).hexdigest()[:10]]

    paquets = {"jeux": [ligne(c) for c in sorted(jeux | empruntes)], "piano": [ligne(c) for c in sorted(piano)]}
    v = hashlib.sha256(json.dumps(paquets).encode()).hexdigest()[:12]
    sortie = Path(sys.argv[2]) if len(sys.argv) > 2 else racine / "jeux" / "hors-ligne.json"
    sortie.write_text(json.dumps({"v": v, "paquets": paquets}, ensure_ascii=False, separators=(",", ":")), encoding="utf-8")
    print("hors ligne : " + ", ".join(f"{k} {len(l)} fichiers, {sum(x[1] for x in l) / 1e6:.0f} Mo" for k, l in paquets.items()))
    return 0


if __name__ == "__main__":
    sys.exit(main())
