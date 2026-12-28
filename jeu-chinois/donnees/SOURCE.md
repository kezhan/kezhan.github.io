# Données des traits

Les fichiers `caracteres.js` (60 caractères) et `caracteres-grands.js` (74 de plus, pour les grandes missions) et `caracteres-pinceau.js` (永, pour la page des huit traits du cahier de belle écriture) contiennent, pour chaque caractère, le contour de chaque trait (`strokes`) et sa
médiane (`medians`), dans l'ordre d'écriture. Ces données ne sont pas de nous :

- paquet npm **hanzi-writer-data** 2.0.1, de David Chanin — https://github.com/chanind/hanzi-writer-data ;
- lui-même tiré de **Make Me a Hanzi**, de Shaunak Kishore — https://github.com/skishore/makemeahanzi ;
- dont les tracés dérivent des polices **Arphic** (AR PL KaitiM GB / AR PL UKai), © Arphic Technology Co., Ltd.

Licence : **Arphic Public License**, recopiée dans `LICENCE-ARPHICPL.TXT`.

Modifications : aucune sur les tracés. `construire.js` se contente de recopier les champs `strokes` et `medians`
des fichiers `<caractère>.json` du paquet dans ces trois fichiers JavaScript. Le champ `radStrokes` (les traits de la clé) n'est repris que
pour les douze caractères dont le jeu peint la clé en rouge (`HANZI_CLES`).
La bibliothèque hanzi-writer elle-même n'est pas utilisée : l'affichage et la reconnaissance du tracé sont écrits pour ce jeu.

Repère des coordonnées : carré de 1024 unités, axe des y vers le haut ; pour l'afficher : `y écran = 900 − y`.
