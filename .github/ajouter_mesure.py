"""Pose la mesure d'audience (/mesure.js) dans chaque page HTML du site, au moment du déploiement.

Lancé par .github/workflows/static.yml juste avant l'envoi vers Pages, sur la copie du runner : le dépôt garde ses
pages telles que les publient leurs sources (académia, calendriers, jeux, sites de formation), et une page neuve est
mesurée sans que personne y pense.

    python .github/ajouter_mesure.py [racine]

Une page qui charge déjà mesure.js est laissée telle quelle. Sans </head>, la balise va après </title> ; une page
sans l'un ni l'autre est un fragment inclus ailleurs (footer.html) et n'est pas touchée.
"""
from __future__ import annotations

import re
import sys
from pathlib import Path

BALISE = '<script src="/mesure.js" defer></script>'


def poser(html: str) -> str | None:
    if "/mesure.js" in html:
        return None
    for motif, avant in ((r"</head\s*>", True), (r"</title\s*>", False)):
        m = re.search(motif, html, re.I)
        if m:
            i = m.start() if avant else m.end()
            return html[:i] + BALISE + html[i:]
    return None


def main() -> int:
    racine = Path(sys.argv[1] if len(sys.argv) > 1 else ".")
    posees = laissees = 0
    for page in racine.rglob("*.html"):
        if ".git" in page.parts:
            continue
        texte = page.read_text(encoding="utf-8", errors="surrogateescape")
        neuf = poser(texte)
        if neuf is None:
            laissees += 1
            continue
        page.write_text(neuf, encoding="utf-8", errors="surrogateescape")
        posees += 1
    print(f"mesure posée sur {posees} pages, {laissees} laissées")
    return 0 if posees else 1


if __name__ == "__main__":
    sys.exit(main())
