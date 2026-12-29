/* La cabine d'Apollo 11 : les faits, les nombres et les textes, sans dessin (verifier-cabine.js les relit dans Node).
 * Sources, une par une : outils-jeux/sources.md, « La cabine d'Apollo 11 ». Ce qui est imaginé le dit dans le texte.
 * Repère : celui du modèle du musée, en centimètres (cabine-monde.js). */
(function (racine) {
  'use strict';
  var S = {};
  /* ---------- les mesures du musée : 366 pieds cubes en tout, 210 de libres, une fois comptés sièges, placards et équipage ---------- */
  S.PIED3 = 0.0283168; S.TOUT = 366; S.LIBRE = 210; S.CUBES = 10; S.PRIS = 4;
  /* ---------- le calendrier du mur : sept colonnes à partir du dimanche, deux lignes ; ses coins sur le mur, en cm ---------- */
  S.CAL = { g: -74.48, d: -66.77, h: 155.3, b: 153.68, z: -82.4, cases: [0, 0, 0, 16, 17, 18, 19, 20, 21, 22, 23, 24, 0, 0], sans: 24 };
  S.barree = function (i) { var n = S.CAL.cases[i]; return n > 0 && n !== S.CAL.sans; };
  S.caseOu = function (i) { var C = S.CAL; return [C.g + (i % 7 + .5) * (C.d - C.g) / 7, C.h - (Math.floor(i / 7) + .5) * (C.h - C.b) / 2, C.z]; };
  /* ---------- l'ordinateur : une machine qui lit des touches. Rend ce qui est affiché et l'ordre compris ---------- */
  S.VERBES = { '06': 'montre', '35': 'allume toutes tes lampes', '37': 'change de programme' }; S.NOMS = { '36': 'ton horloge', '43': 'où nous sommes' };
  S.ordinateur = function () {
    var o = { verbe: '', nom: '', prog: '', mode: '', attend: false, erreur: false };
    o.taper = function (t) {
      o.erreur = false; if (/^\d$/.test(t)) { if (!o.mode) return null; if (o[o.mode].length < 2) o[o.mode] += t; return null; }
      if (t === 'VERB') { o.mode = 'verbe'; o.verbe = ''; o.attend = false; return null; } if (t === 'NOUN') { o.mode = 'nom'; o.nom = ''; o.attend = false; return null; } if (t === 'CLR') { if (o.mode) o[o.mode] = ''; return null; }
      if (t !== 'ENTR') return null;
      if (o.attend) { if (o.nom.length < 2) { o.erreur = true; return null; } o.prog = o.nom; o.attend = false; o.mode = ''; return { prog: o.prog }; }
      if (o.verbe === '37') { o.attend = true; o.mode = 'nom'; o.nom = ''; return { v: '37' }; }
      if (o.verbe === '35') { o.mode = ''; return { v: '35' }; }
      if (o.verbe === '06' && S.NOMS[o.nom]) { o.mode = ''; return { v: '06', n: o.nom }; }
      o.erreur = true; return { faux: true, v: o.verbe, n: o.nom };
    }; return o;
  };

  S.LISTE = [
    { id: 'siege', nom: 'La pièce qui change', lieu: 'Le siège du milieu', signe: 'Trois sièges, et nulle part où se lever. Comment faire ?', bouton: 'Chercher', ou: [0, 158, 4],
      niveaux: [
        { q: 'Tu es assis au milieu. Pour te lever, ça cogne partout ! Comment faire de la place ?', choix: ['Enlever un siège', 'Pousser les murs', 'Ouvrir la porte'], aides: ['', 'Les murs sont en métal : ils ne bougent pas. Quoi d’autre prend de la place ?', 'Dehors, il n’y a pas d’air. On reste dedans ! Quoi d’autre prend de la place ?'],
          q2: 'Oui ! Celui du milieu se détache. Fais-le glisser jusqu’au bout.', histoire: 'Le siège du milieu se range sous celui de gauche. Et voilà un couloir : on tient debout !', formule: 'Un meuble rangé = de la place pour bouger', sert: 'Un bateau ou une caravane fait pareil : le lit se plie, la table se cache.', vrai: 'Range une chaise sous la table. Combien de pas peux-tu faire en plus ?' },
        { q: 'La cabine, c’est 10 gros cubes d’un mètre. Les sièges, les placards et les trois personnes en prennent 4. Remplis-les !', aide0: 'Il faut 4 cubes pleins, pas plus.', q2: 'Il reste 6 cubes pour bouger, à trois. Combien de cubes chacun ?', choix: [1, 2, 3], bon: 2, unite: '', aide: 'Partage 6 en trois parts pareilles.', histoire: 'Deux cubes chacun : à peu près une cabine de douche. Pendant huit jours, c’est aussi le bureau, la cuisine et la chambre !', formule: '(10 − 4) ÷ 3 = 2 m³ chacun', sert: 'Un mètre cube est un cube d’un mètre de large, de long et de haut. Il mesure la place dans une chambre ou un camion.', vrai: 'Avec un grand et de la ficelle : marquez par terre 2 m sur 1 m 50. Avec 2 m de haut, cela fait 6 m³. Asseyez-vous à trois. Où poser le dîner ?' },
        { q: 'Trois personnes, une seule pièce, huit jours. Où dort-on ?', trois: [
          { choix: ['Dans un sac, sous un siège', 'Dans un lit, au plafond', 'Debout, comme un cheval'], aides: ['', 'Regarde en haut : il y a des boutons partout !', 'Là-haut, tout flotte : ni debout, ni couché. Il faut s’attacher.'], oui: 'Oui ! Un sac de couchage, bien accroché : sinon on se réveille ailleurs.', vue: 'dodo' },
          { q: 'Et la soupe ? Comment la manger, quand tout flotte ?', choix: ['Dans une assiette creuse', 'Dans un sachet, avec de l’eau chaude', 'Dans une casserole'], aides: ['La soupe s’envolerait en grosses boules ! Il faut l’enfermer.', '', 'Pas de cuisine ici, et la soupe sortirait toute seule.'], oui: 'Oui ! De la poudre, de l’eau, on secoue, et c’est servi.', vue: 'epaule' },
          { q: 'Et… les toilettes ?', choix: ['Derrière la petite porte', 'On attend huit jours', 'Il n’y en a pas : des sachets'], aides: ['Quelle petite porte ? Regarde bien : une seule pièce !', 'Huit jours ? Personne ne peut attendre si longtemps !', ''], oui: 'Eh oui ! Des sachets bien fermés, dans un placard à part.', vue: 'dechets' }],
          histoire: 'La nuit, un sac sous un siège. À midi, un sachet et de l’eau chaude. Pour les toilettes, d’autres sachets, à ne pas confondre ! Sur un placard, on lit encore, en anglais : « déchets qui sentent mauvais ! »', formule: 'Une pièce, trois rôles : chambre, cuisine, toilettes', sert: 'Quand la place manque, on ne change pas de pièce : c’est la pièce qui change.', vrai: 'Avec un grand : inventez un goûter sans assiette et sans une miette. Puis mangez-le !' }] },
    { id: 'calendrier', nom: 'Le calendrier du mur', lieu: 'Un dessin sur le mur', signe: 'Quelqu’un a dessiné sur le mur du vaisseau ! Où ?', bouton: 'Chercher', ou: [-70.6, 154.5, -82.4],
      niveaux: [
        { q: 'Quelqu’un a dessiné un tout petit calendrier sur un mur. Regarde partout, et touche-le !', aide0: 'Pas là. Cherche un grand mur blanc, en bas à gauche.', histoire: 'Il est tout petit : huit centimètres de large. D’après le musée, c’est Michael Collins, le pilote de cette cabine, qui l’a dessiné. Un film de plastique le protège.', formule: 'Une case = un jour', sert: 'Un calendrier montre ce qui est passé, et ce qui reste.', vrai: 'Dessine huit cases sur une feuille. Barre une case chaque soir.' },
        { q: 'Une croix, c’est un jour fini. Touche toutes les cases barrées, et compte !', aide0: 'Pas de croix ici. Cherche les cases barrées.', histoire: 'Huit croix, du mercredi 16 au mercredi 23 juillet 1969. Les lettres du haut sont les jours, en anglais : S pour Sunday, le dimanche.', formule: 'Du 16 au 23 : 23 − 16 + 1 = 8 jours', sert: 'Si l’on compte les deux bouts, on ajoute 1. C’est pareil pour les piquets d’une clôture.', vrai: 'Combien de jours du 3 au 9, les deux compris ? Calcule, puis compte sur un vrai calendrier.' },
        { q: 'Un seul nombre n’a pas de croix. Touche-le !', aide0: 'Celui-là n’est pas le bon. Cherche un nombre bien visible, sans croix.', q2: 'Le 24 juillet ! Que s’est-il passé ce jour-là ?', choix: ['L’arrivée sur la Lune', 'Le retour sur la Terre', 'Le départ'], aides: ['Pas ce jour-là : c’était le 20 juillet, sous une croix.', '', 'Le départ, c’est la première croix : le 16.'], histoire: 'Le 24 juillet, la cabine s’est posée dans l’océan Pacifique. Pourquoi pas de croix ? Personne ne l’a écrit. Nous imaginons : ce jour-là, on pensait à rentrer, pas à dessiner. Et toi, qu’imagines-tu ?', formule: 'Du départ au retour : 24 − 16 = 8 jours', sert: 'Pour trouver une durée, on part de la fin et on enlève le début.', vrai: 'Fais le calendrier de ton prochain voyage. Quelle case resterait sans croix ?' }] },
    { id: 'ordinateur', nom: 'L’ordinateur qui parle en nombres', lieu: 'Le clavier du tableau de bord', signe: 'Un clavier sans alphabet. Comment lui parler ?', bouton: 'Chercher', ou: [-32.6, 212, 60],
      niveaux: [
        { q: 'Cherche A, B, C, D sur ce clavier. Que trouves-tu ?', choix: ['Un alphabet entier', 'Des chiffres et quelques mots', 'Des dessins d’animaux'], aides: ['Regarde encore : on ne peut pas y écrire ton prénom.', '', 'Ce serait drôle ! Regarde encore les touches.'], q2: 'VERB, c’est le verbe : quoi faire. Touche VERB, 3, 5, puis ENTR. Attention les yeux !', faire: [{ v: '35' }], aide0: 'Touche VERB, puis 3, puis 5, puis ENTR.', histoire: 'Verbe 35 : « allume toutes tes lampes ! » Une lampe reste noire ? Elle est cassée. C’est un contrôle.', formule: 'Verbe 35 = allume toutes les lampes', sert: 'On essaie avant de s’en servir : une lampe de poche, un feu de vélo, un sifflet.', vrai: 'Avec un grand : essayez toutes les lampes de la maison. Y en a-t-il une de cassée ?' },
        { q: 'Un ordre, c’est un verbe et un nom. Demande-lui l’heure : verbe 06, « montre », et nom 36, « ton horloge ».', faire: [{ v: '06', n: '36' }], aide0: 'Touche VERB, 0, 6, puis NOUN, 3, 6, puis ENTR.', histoire: '« Montre » et « ton horloge » : il a compris ! Voici les heures, les minutes et les secondes. Deux nombres font une phrase.', formule: 'Verbe 06 + nom 36 = « Montre ton horloge »', sert: 'Le verbe dit ce qu’on fait, le nom dit avec quoi. C’est pareil dans tes phrases.', vrai: 'À deux, un pilote et un robot. Inventez trois verbes et trois noms, avec un nombre pour chacun. Le pilote ne dit que des nombres !' },
        { q: 'À toi d’écrire l’ordre : « montre où nous sommes ».', table: true, faire: [{ v: '06', n: '43' }, { prog: '00' }], aide0: 'Quel verbe veut dire « montre » ? Quel nom veut dire « où nous sommes » ?', q2: 'Latitude 13, longitude 169, hauteur 0 : l’océan Pacifique ! Nous avons imaginé cette réponse, celle du retour. Maintenant, verbe 37, ENTR, puis 00, ENTR.', aide1: 'Touche VERB, 3, 7, ENTR. Puis 0, 0, ENTR.', q3: 'Programme 00 : « attends ». De 00 à 99, combien de verbes peut-on écrire ?', bon: 100, unite: 'verbes', aide: 'De 1 à 99, il y en a 99. Et il y a aussi 00 !', histoire: 'Cent verbes et cent noms possibles, avec deux chiffres chacun. Il n’y avait pas de place pour un alphabet : des nombres suffisent.', formule: '10 × 10 = 100 nombres avec deux chiffres', sert: 'Un code de cadenas ou un numéro de téléphone marche pareil : peu de touches, beaucoup de possibilités.', vrai: 'Avec trois chiffres, combien de codes ? Commence par 000, 001, 002…' }] }];

  /* ---------- à trouver en regardant partout : une chose, une phrase ; vue : d'où on la regarde (cabine-monde.js) ---------- */
  S.PETITS = [
    { id: 'etoiles', nom: 'La lunette à étoiles', ou: [16, 209, -75], texte: 'Ici, on visait les étoiles avec un sextant et une lunette. L’ordinateur en déduisait où était le vaisseau.' },
    { id: 'message', nom: 'Un message écrit à la main', ou: [-9, 222, -66.5], texte: 'Michael Collins a écrit ici : « Vaisseau 107, alias Apollo 11, alias Columbia. Le meilleur vaisseau sorti de l’usine. Dieu le bénisse. »' },
    { id: 'dechets', nom: 'Un placard à ne pas ouvrir', ou: [-95.8, 147, -84], texte: 'Au crayon, en anglais : « déchets qui sentent mauvais ! » Mieux vaut ne pas ouvrir ce placard…' },
    { id: 'secours', nom: 'La croix rouge', ou: [106, 181, -36], texte: 'La trousse de secours. Le médecin le plus proche ? Sur la Terre !' },
    { id: 'tunnel', nom: 'Le tunnel', ou: [0, 262, -8], texte: 'Par ce tunnel, on passait dans l’autre vaisseau, celui qui se pose sur la Lune. Tout au bout : un couvercle rond.' },
    { id: 'porte', nom: 'La porte', ou: [0, 192, 136], texte: 'Pas de panique ! La porte n’était pas là le jour où le musée a scanné la cabine. En vol, elle était fermée. Et les étoiles, c’est nous qui les avons dessinées.' },
    { id: 'boule', nom: 'La boule qui penche', ou: [-40, 217, 77], texte: 'Dans l’espace, il n’y a ni haut ni bas. Cette boule montre comment le vaisseau est tourné.' },
    { id: 'manette', nom: 'La poignée', ou: [-32, 186, 32], texte: 'Pas de volant ici ! Cette poignée fait tourner le vaisseau.' }];
  racine.Secrets = S; if (typeof module !== 'undefined' && module.exports) module.exports = S;
})(typeof window !== 'undefined' ? window : globalThis);
