# Consigne des sessions qui améliorent les chansons

Tu améliores les chansons que ton message de départ te donne. Lis d'abord en entier `LISEZMOI.md` (dans ce dossier), puis
`chansons/frere_jacques.py` (le modèle fini), et parcours `graver.py`. Installe le graveur : `pip install lilypond==2.25.12`.

Pour chacune de tes chansons, dans `partitions/outils/chansons/<nom>.py` :

1. Vérifie la mélodie, le rythme, la levée, les accords, les doigtés et les paroles d'origine : tout a été extrait automatiquement
   d'une ancienne page et peut contenir des erreurs. Corrige. Choisis bien `debut` (fin d'une phrase) et `cinq_doigts` (vraiment simple).
2. Écris les paroles dans les six langues fr, en, it, lb (luxembourgeois), de, zh (chinois) : exactement une syllabe par note.
   Version chantée connue quand elle existe, sinon traduction chantable et fidèle. Domaine public uniquement.
   Puis `couplets` : tous les autres couplets de la chanson, dans les six langues (voir LISEZMOI) : les niveaux 8, 9 et 10 jouent la chanson
   entière. Ne garde un seul couplet que si la chanson n'en a vraiment pas d'autre ; n'invente pas de couplet d'origine.
   Vérifie aussi les numéros de doigts des niveaux 1 et 2 (sinon `doigts_cinq`).
3. Écris à la main les niveaux 8, 9 et 10 (et tout autre niveau dont la version fabriquée sonne mal ou est injouable).
   Le 10 « Concert » doit être un vrai bel arrangement de bon pianiste, avec introduction, mélodie enrichie, main gauche vivante
   et vraie fin, pour que l'enfant voie comment joue quelqu'un de très bon niveau. Les niveaux 1 à 3 restent très simples,
   et la difficulté monte régulièrement de 1 à 10.
4. Contrôle tout : `python3 partitions/outils/graver.py --verifier <nom>` sans faute et chaque remarque traitée ; puis grave,
   sers le site (`python3 -m http.server`) et regarde avec Playwright des captures de CHAQUE niveau et de CHAQUE langue :
   rien ne se chevauche, syllabes sous les bonnes notes, harmonies justes, mains jouables. Relis une dernière fois les paroles de chaque langue.

## Règles

Ne modifie QUE les fichiers de tes chansons : `partitions/outils/chansons/<nom>.py` et `partitions/<nom>.html` (ce dernier uniquement
produit par `graver.py`). Ne touche pas à `graver.py`, aux `.js`, aux `.css` ni aux autres chansons : d'autres sessions travaillent
en parallèle sur les autres chansons. Si le graveur a un défaut qui te bloque, contourne-le et signale-le dans ton message final.

## Publication

Le propriétaire du site a demandé de publier directement sur le site public, donc sur la branche `master` (pas de pull request,
pas d'autre branche). Dès qu'UNE chanson est finie et vérifiée, publie-la sans attendre l'autre : commit de ses deux fichiers
(message en français, par exemple « partitions de piano : <titre>, dix niveaux et paroles en six langues »), puis
`git fetch origin master && git rebase origin/master && git push origin HEAD:master`. Si le push est refusé parce que `master`
a avancé, recommence fetch, rebase, push (jusqu'à 8 fois). Jamais de push forcé.

Après chaque chanson publiée, préviens la session qui coordonne avec l'outil `send_message` (son identifiant est dans ton message
de départ) : nom de la chanson, ce qui a été corrigé, les doutes qui restent (paroles incertaines dans une langue, par exemple).
