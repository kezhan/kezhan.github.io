# Données des traits

Le fichier `caracteres.js` contient, pour les 60 caractères du jeu, le contour de chaque trait (`strokes`) et sa
médiane (`medians`), dans l'ordre d'écriture. Ces données ne sont pas de nous :

- paquet npm **hanzi-writer-data** 2.0.1, de David Chanin — https://github.com/chanind/hanzi-writer-data ;
- lui-même tiré de **Make Me a Hanzi**, de Shaunak Kishore — https://github.com/skishore/makemeahanzi ;
- dont les tracés dérivent des polices **Arphic** (AR PL KaitiM GB / AR PL UKai), © Arphic Technology Co., Ltd.

Licence : **Arphic Public License**, recopiée dans `LICENCE-ARPHICPL.TXT`.

Modifications : aucune sur les tracés. `construire.js` se contente de recopier les champs `strokes` et `medians`
des 60 fichiers `<caractère>.json` du paquet dans un seul fichier JavaScript (le champ `radStrokes` n'est pas repris).
La bibliothèque hanzi-writer elle-même n'est pas utilisée : l'affichage et la reconnaissance du tracé sont écrits pour ce jeu.

Repère des coordonnées : carré de 1024 unités, axe des y vers le haut ; pour l'afficher : `y écran = 900 − y`.
