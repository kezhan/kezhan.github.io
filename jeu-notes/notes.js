/* Les nombres du jeu, sans écran ni haut-parleur : les notes, les longueurs de corde et de tuyau, la bouteille, les sons de la vraie vie, les petites histoires. Contrôlés par verifier.js ; sources dans outils-jeux/sources.md.
 * Une note est un numéro de touche de piano (69 : le la, 440 hertz ; 60 : le do du milieu). Rien n'est arrondi ici, sauf dans ecrire(). */
(function (R) {
  'use strict';
  var N = {}, NOMS = N.NOMS = ['do', 'do dièse', 'ré', 'ré dièse', 'mi', 'fa', 'fa dièse', 'sol', 'sol dièse', 'la', 'la dièse', 'si'];
  N.LETTRES = ['C', 'C♯', 'D', 'D♯', 'E', 'F', 'F♯', 'G', 'G♯', 'A', 'A♯', 'B']; N.DO = 60;
  N.hz = function (m) { return 440 * Math.pow(2, (m - 69) / 12); };
  N.midi = function (f) { return 69 + 12 * Math.log(f / 440) / Math.LN2; };
  N.nom = function (m) { return NOMS[((Math.round(m) % 12) + 12) % 12]; };
  N.lettre = function (m) { return N.LETTRES[((Math.round(m) % 12) + 12) % 12]; };
  N.noire = function (m) { return [1, 3, 6, 8, 10].indexOf(((m % 12) + 12) % 12) >= 0; };
  N.cents = function (a, b) { return 1200 * Math.log(a / b) / Math.LN2; };
  // l'écart à une cible, en centièmes de demi-ton ; ramene : une octave de plus ou de moins compte comme la même note
  N.ecart = function (f, cible, ramene) { var c = N.cents(f, cible); return ramene ? c - 1200 * Math.round(c / 1200) : c; };
  N.ou = function (m) { m = Math.round(m); return m === 60 ? 'le do du milieu' : m === 72 ? 'le do du dessus' : m === 48 ? 'le do du dessous' : m === 69 ? 'le la du diapason' : ''; };
  N.ecrire = function (f, n) { if (n === undefined) n = f < 1000 ? 1 : 0; var t = f.toFixed(n).replace(/\.0$/, ''), p = t.split('.'); return p[0].replace(/(\d)(\d{3})$/, '$1 $2') + (p[1] ? ',' + p[1] : ''); };
  N.cm = function (x) { return (Math.round(x * 10) / 10).toFixed(1).replace('.0', '').replace('.', ','); };

  /* ---------- ce qui fait la hauteur ---------- */
  // une corde, sans changer sa tension ni son poids : la fréquence suit 1 / longueur. Un demi-ton : la longueur divisée par la racine douzième de 2
  N.corde = function (longueur, demi) { return longueur / Math.pow(2, demi / 12); };
  // une règle serrée au bord : la fréquence suit 1 / longueur au carré
  N.regle = function (longueur, demi) { return longueur / Math.pow(2, demi / 24); };
  // le son dans l'air, en mètres par seconde, selon la température en degrés
  N.vitesse = function (t) { return 331.3 + 0.606 * t; };
  // un tuyau bouché en bas : un quart de vague, moins ce qui dépasse du bout ouvert (0,6 fois le rayon). large : le diamètre en centimètres ; rend des centimètres
  N.tuyau = function (f, t, large) { return 100 * N.vitesse(t) / (4 * f) - 0.6 * large / 2; };
  N.sonTuyau = function (longueur, t, large) { return 100 * N.vitesse(t) / (4 * (longueur + 0.6 * large / 2)); };
  // une bouteille soufflée (Helmholtz) : air en litres, goulot large et long en centimètres
  N.bouteille = function (air, large, long, t) { var s = Math.PI * large * large / 4; return 100 * N.vitesse(t) / (2 * Math.PI) * Math.sqrt(s / (air * 1000 * (long + 1.46 * large / 2))); };
  // les harmoniques du do, avec la note la plus proche et ce qui manque ou dépasse, en centièmes
  N.harmonique = function (m, k) { var f = N.hz(m) * k, q = N.midi(f), r = Math.round(q); return { f: f, m: r, nom: N.nom(r), ecart: Math.round((q - r) * 100) }; };
  // deux recettes simplifiées : la force de chaque harmonique, puis comment le son naît et meurt
  N.TIMBRES = { piano: { l: [1, 0.55, 0.38, 0.3, 0.2, 0.15, 0.1, 0.08], pince: true }, flute: { l: [1, 0.22, 0.06], pince: false } };
  N.melange = function (f, l) { return l.map(function (a, i) { return [f * (i + 1), a]; }).filter(function (x) { return x[1] > 0; }); };

  /* ---------- les sons de la vraie vie, à leur vraie hauteur ----------
   * de, a : la plage, en hertz (la même valeur deux fois : une seule hauteur) ; ici : où poser l'image ; rang : la ligne du dessin ; dit : [court, long] */
  N.SONS = [
    { id: 'chat', nom: 'Le ronron du chat', de: 20, a: 30, ici: 25, rang: 2, dit: ['Le ronron : 25 coups par seconde, à peu près. Presque trop lent pour faire une note !', 'Un chat ronronne entre 20 et 30 fois par seconde, à peu près. C’est si lent qu’on sent presque chaque petit coup.'] },
    { id: 'bateau', nom: 'La corne d’un grand bateau', de: 70, a: 200, ici: 92, rang: 0, dit: ['La corne d’un grand bateau : très grave, on l’entend de loin.', 'Une règle de la mer le demande : un bateau de plus de 200 mètres a une corne très grave, entre 70 et 200 hertz. Un petit bateau a une corne plus aiguë.'] },
    { id: 'courant', nom: 'Le transformateur qui ronfle', de: 100, a: 100, ici: 100, rang: 2, dit: ['Un gros transformateur ronfle : 100 fois par seconde, en Europe.', 'En Europe, le courant va et vient 50 fois par seconde. Le métal du transformateur se tend à l’aller et au retour : cela fait 100. En Amérique du Nord, c’est 120.'] },
    { id: 'homme', nom: 'Une voix d’homme', de: 100, a: 150, ici: 124, rang: 1, dit: ['Une voix d’homme qui parle : à peu près de 100 à 150.', 'Quand un homme parle, ses cordes vocales vibrent à peu près 100 à 150 fois par seconde. Chacun a la sienne, et elle bouge sans cesse.'] },
    { id: 'femme', nom: 'Une voix de femme', de: 200, a: 300, ici: 215, rang: 2, dit: ['Une voix de femme qui parle : à peu près de 200 à 300. Le do du milieu est dedans !', 'Quand une femme parle, ses cordes vocales vibrent à peu près 200 à 300 fois par seconde. Le do du milieu, 262, est dans cette plage.'] },
    { id: 'abeille', nom: 'L’abeille', de: 230, a: 240, ici: 232, rang: 0, dit: ['L’abeille bat des ailes environ 230 fois par seconde. Presque un do !', 'Une abeille bat des ailes 230 à 240 fois par seconde. C’est un ton sous le do du milieu, presque un si bémol.'] },
    { id: 'vuvuzela', nom: 'La vuvuzela', de: 233, a: 235, ici: 235, rang: 1, dit: ['La trompette des supporters : environ 235. Très forte, on se bouche les oreilles !', 'La vuvuzela ne sait faire qu’une note, environ 235 hertz, avec beaucoup d’harmoniques très fortes. Elle peut abîmer les oreilles.'] },
    { id: 'ukulele', nom: 'La corde do du ukulélé', de: 261.63, a: 261.63, ici: 261.63, rang: 0, dit: ['Une corde du ukulélé est un do : 262 fois par seconde !', 'Le ukulélé a une corde accordée exactement sur le do du milieu : 261,6 hertz. On la pince sans poser de doigt, et voilà le do.'] },
    { id: 'enfant', nom: 'Une voix d’enfant', de: 300, a: 450, ici: 330, rang: 1, dit: ['Une voix d’enfant : à peu près de 300 à 450. Et la tienne ?', 'Un enfant parle à peu près entre 300 et 450 hertz : ses cordes vocales sont plus courtes que celles d’un grand. Tu peux mesurer la tienne avec l’oreille du jeu.'] },
    { id: 'bebe', nom: 'Le bébé qui pleure', de: 250, a: 700, ici: 400, rang: 2, dit: ['Un bébé qui pleure : souvent près de 450. Ça monte et ça descend !', 'Un cri de bébé glisse entre 250 et 700 hertz, souvent autour de 450. Il touche donc le do du milieu en passant, puis il monte.'] },
    { id: 'telephone', nom: 'La tonalité du téléphone', de: 425, a: 440, ici: 440, rang: 0, dit: ['La tonalité du téléphone : 440 en France, le la des musiciens.', 'Le « tuuut » d’un téléphone fixe est à 440 hertz en France, comme le la du diapason. Dans beaucoup de pays d’Europe, il est à 425, un peu plus grave.'] },
    { id: 'diapason', nom: 'Le diapason', de: 440, a: 440, ici: 440, rang: 1, dit: ['Le diapason : 440, toujours le même la.', 'Le diapason donne le la, 440 hertz. Son son est presque pur : très peu d’harmoniques.'] },
    { id: 'moustique', nom: 'Le moustique', de: 350, a: 660, ici: 510, rang: 2, dit: ['Le moustique bat des ailes 400 à 600 fois par seconde : bzzz !', 'La femelle d’un moustique bat des ailes à peu près 350 à 660 fois par seconde, et plus vite quand il fait chaud. Le mâle est plus aigu qu’elle.'] },
    { id: 'coucou', nom: 'Le coucou', de: 400, a: 900, ici: 620, rang: 1, dit: ['Le coucou chante deux notes, la deuxième plus grave. Il est entre 400 et 900.', 'Le coucou chante deux notes, entre 400 et 900 hertz. Au début du printemps, elles sont proches ; puis l’écart grandit.'] },
    { id: 'merle', nom: 'Le chant du merle', de: 1500, a: 6200, ici: 2200, rang: 1, dit: ['Le merle : très aigu, au-dessus de 1 500. C’est moi !', 'Le merle siffle entre 1 500 et 6 200 hertz environ : tout en haut du piano, et même au-dessus.'] }
  ];
  N.sonne = function (s, m) { var f = N.hz(m); return s.de <= f * 1.03 && s.a >= f / 1.03; };      // un demi-ton, c'est 6 % : à la moitié près
  // la hauteur du son fabriqué, au fil du temps (0 à 1) : le jeu ne joue pas un enregistrement, il imite le mouvement
  N.contour = function (id, u) { switch (id) { case 'homme': return 122 + 14 * Math.sin(u * 9); case 'femme': return 240 + 28 * Math.sin(u * 9); case 'enfant': return 340 + 40 * Math.sin(u * 10); case 'bebe': return 330 + 220 * Math.pow(Math.sin(Math.PI * ((u * 2) % 1)), 0.7); case 'moustique': return 510 + 45 * Math.sin(u * 7); case 'abeille': return 234 + 3 * Math.sin(u * 24); case 'merle': return 2100 + 500 * Math.sin(u * 19) + 250 * Math.sin(u * 47); case 'bateau': return 92; case 'courant': return 100; case 'vuvuzela': return 235 + 2 * Math.sin(u * 30); case 'telephone': case 'diapason': return 440; case 'ukulele': return N.hz(60); } return 0; };
  N.COUCOU = [660, 550];

  /* ---------- d'où viennent les noms : quatre histoires courtes ---------- */
  N.HYMNE = [['Ut', ' queant laxis'], ['re', 'sonare fibris'], ['mi', 'ra gestorum'], ['fa', 'muli tuorum'], ['sol', 've polluti'], ['la', 'bii reatum']];
  N.HISTOIRES = [
    { id: 'ut', titre: 'Ut, ré, mi, fa, sol, la', dit: ['Il y a mille ans, un moine italien, Guido d’Arezzo, apprend à chanter à ses élèves. Il prend le début de chaque vers d’un chant : ut, ré, mi, fa, sol, la.', 'Il y a environ mille ans, Guido d’Arezzo, un moine italien, se sert d’un chant latin à saint Jean. Chaque vers commence une note plus haut : ut, ré, mi, fa, sol, la. Plus tard, « ut » devient « do », plus facile à chanter. On raconte que c’est l’idée d’un certain Doni, d’après son propre nom : c’est peut-être une légende. Le « si » vient sans doute des initiales de Sancte Iohannes, saint Jean.'], q: 'Avant de s’appeler do, la première note s’appelait…', choix: ['Ut', 'Zut', 'Si'], non: 'Regarde le premier mot du chant.' },
    { id: 'lettres', titre: 'Do ou C ?', dit: ['Dans beaucoup de pays, les notes sont des lettres. Do, c’est C. Et la, c’est A.', 'Les lettres sont encore plus vieilles que do ré mi : on en trouve déjà dans des livres du Moyen Âge. L’alphabet commence sur le la : A. Le do tombe donc sur C, puis D, E, F, G. En Allemagne, le si s’appelle même H !'], q: 'Le la s’écrit A. Alors le si, juste après, s’écrit…', choix: ['B', 'C', 'S'], non: 'Après A, dans l’alphabet ?' },
    { id: 'la440', titre: 'Pourquoi 440 ?', dit: ['Le la à 440, ce sont des gens qui l’ont choisi, en 1939, pour jouer ensemble.', 'En mai 1939, à Londres, des délégués de plusieurs pays se mettent d’accord : le la fera 440 vibrations par seconde. Avant, il changeait d’une ville à l’autre. La nature n’impose rien : c’est un accord entre les gens.'], q: 'Qui a choisi 440 ?', choix: ['Des gens qui voulaient jouer ensemble', 'La nature', 'Un oiseau'], non: 'Le la a souvent changé. La nature, elle, ne s’est pas réunie à Londres !', lien: ['../jeu-son/#diapason', 'Le la a voyagé'] },
    { id: 'hertz', titre: 'Qui était Hertz ?', dit: ['Heinrich Hertz était un savant allemand. Un hertz, c’est une fois par seconde.', 'Heinrich Hertz est né à Hambourg en 1857. Il a montré que les ondes radio existent, celles qui servent aujourd’hui à la radio et au téléphone. Il est mort à 36 ans. En son honneur, « une fois par seconde » se dit « un hertz ».'], q: 'Un cœur qui bat une fois par seconde bat à…', choix: ['1 hertz', '60 hertz', '440 hertz'], non: 'Un hertz, c’est une fois par seconde.' }
  ];
  if (typeof module !== 'undefined') module.exports = N; else R.Notes = N;
})(typeof window !== 'undefined' ? window : global);
