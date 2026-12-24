// La poste des petits facteurs : les activités. Tout est inventé (prénoms, rues, tarifs, délais),
// sauf les codes postaux, les villes et les départements, qui sont vrais et vérifiés par verifier.js.
(function (racine) {
  'use strict';

  /* ───────── les tables de référence ───────── */
  // Les départements du jeu : numéro → nom. Les deux premiers chiffres du code postal donnent le numéro.
  var DEPARTEMENTS = { '06': 'Alpes-Maritimes', '13': 'Bouches-du-Rhône', '29': 'Finistère', '31': 'Haute-Garonne', '33': 'Gironde', '35': 'Ille-et-Vilaine',
    '40': 'Landes', '44': 'Loire-Atlantique', '47': 'Lot-et-Garonne', '59': 'Nord', '67': 'Bas-Rhin', '69': 'Rhône', '74': 'Haute-Savoie' };
  // Les villes du jeu : code postal (vrai) → ville.
  var VILLES = { '29200': 'Brest', '29000': 'Quimper', '35000': 'Rennes', '35400': 'Saint-Malo', '44000': 'Nantes', '44600': 'Saint-Nazaire',
    '13001': 'Marseille', '13100': 'Aix-en-Provence', '69001': 'Lyon', '69100': 'Villeurbanne', '31000': 'Toulouse', '31700': 'Blagnac',
    '59000': 'Lille', '59100': 'Roubaix', '67000': 'Strasbourg', '67500': 'Haguenau', '33000': 'Bordeaux', '33120': 'Arcachon', '06000': 'Nice', '06400': 'Cannes', '74000': 'Annecy' };
  var JOURS = ['lundi', 'mardi', 'mercredi', 'jeudi', 'vendredi', 'samedi', 'dimanche'];
  // Les tarifs de la poste de Plume : inventés pour le jeu (et annoncés comme tels). Jusqu'à « max » grammes, « prix » centimes.
  var TARIFS = [{ max: 20, prix: 60 }, { max: 100, prix: 90 }, { max: 250, prix: 140 }, { max: 500, prix: 230 }];
  var TIMBRES = [10, 20, 50, 100], MAX_TIMBRES = 6;
  var RUES = ['rue des Lilas', 'rue du Port', 'rue du Moulin'];
  var COTES = { impair: [1, 3, 5, 7], pair: [2, 4, 6, 8] };
  var GRADES = { 4: [[0, 'Apprenti facteur'], [3, 'Petit facteur'], [6, 'Grand facteur'], [8, 'Chef de la poste']], 7: [[0, 'Apprenti facteur'], [3, 'Facteur'], [6, 'Grand facteur'], [10, 'Chef de la poste']] };

  function prix(c) { var e = Math.floor(c / 100), r = c % 100; return e ? e + '\u00a0€' + (r ? '\u00a0' + (r < 10 ? '0' : '') + r : '') : r + '\u00a0c'; }
  function prixDit(c) { var e = Math.floor(c / 100), r = c % 100; return (e ? e + ' euro' + (e > 1 ? 's' : '') : '') + (e && r ? ' ' : '') + (r ? r + (e ? '' : ' centimes') : ''); }
  function tarifPour(poids) { for (var i = 0; i < TARIFS.length; i++) if (poids <= TARIFS[i].max) return i; return -1; }
  function distance(a, b) { return Math.abs(a[0] - b[0]) + Math.abs(a[1] - b[1]); }
  function longueur(depart, maisons, ordre) { var d = 0, ici = depart; ordre.forEach(function (i) { d += distance(ici, maisons[i]); ici = maisons[i]; }); return d + distance(ici, depart); }
  function permutations(n) { var r = []; (function va(t, reste) { if (!reste.length) { r.push(t); return; } reste.forEach(function (x, i) { va(t.concat(x), reste.slice(0, i).concat(reste.slice(i + 1))); }); })([], Array.apply(null, { length: n }).map(function (_, i) { return i; })); return r; }
  function tournees(m) { var t = permutations(m.maisons.length).map(function (o) { return { ordre: o, d: longueur(m.depart, m.maisons, o) }; }); t.sort(function (a, b) { return a.d - b.d; }); return t; }
  function monnaie(somme) { var r = [], t = TIMBRES.slice().sort(function (a, b) { return b - a; }); t.forEach(function (v) { while (somme >= v) { r.push(v); somme -= v; } }); return somme === 0 ? r : null; }
  function jourApres(j, n) { return JOURS[(JOURS.indexOf(j) + n + 70) % 7]; }

  function adr(qui, num, rue, cp) { return { qui: qui, num: num, rue: RUES[rue], r: rue, cp: cp, ville: VILLES[cp] }; }
  function pli(cp, qui, rue) { return { pli: [qui, rue, cp + ' ' + VILLES[cp]], bac: cp.slice(0, 2), dit: cp + ' ' + VILLES[cp] }; }
  function bacDep(n) { return { id: n, gros: n, nom: DEPARTEMENTS[n] }; }

  /* ───────── 4 ans ───────── */
  var QUATRE = [
    { id: 'tri', nom: 'Le grand tri', img: 'chariot', quoi: 'Petit ou grand, léger ou lourd, par couleur',
      retenir: 'À la poste, on trie tout\u00a0: par taille, par poids, par couleur.', vrai: 'Trie tes jouets\u00a0: les petits dans une boîte, les grands dans une autre.',
      manches: [
        { t: 'tri', dit: 'Petit ou grand\u00a0? Mets les petits dans le panier et les grands dans le chariot.',
          bacs: [{ id: 'petit', img: 'panier', nom: 'Petit' }, { id: 'grand', img: 'chariot', nom: 'Grand' }],
          objets: [{ img: 'enveloppe', taille: 'p', bac: 'petit', dit: 'Une petite lettre.' }, { img: 'colis', taille: 'g', bac: 'grand', dit: 'Un grand colis.' }, { img: 'carte', taille: 'p', bac: 'petit', dit: 'Une petite carte.' },
            { img: 'colisLong', taille: 'g', bac: 'grand', dit: 'Un grand colis tout long.' }, { img: 'colis', taille: 'p', bac: 'petit', dit: 'Un petit paquet.' }, { img: 'tube', taille: 'g', bac: 'grand', dit: 'Un grand tube.' }],
          aide: { petit: 'Regarde bien\u00a0: c’est tout petit.', grand: 'Regarde bien\u00a0: c’est très grand.' } },
        { t: 'tri', dit: 'Léger ou lourd\u00a0? Ce qui est léger va dans le sac de Plume. Ce qui est lourd va dans le chariot.',
          bacs: [{ id: 'leger', img: 'sac', nom: 'Léger' }, { id: 'lourd', img: 'chariot', nom: 'Lourd' }],
          objets: [{ img: 'plumeLegere', bac: 'leger', dit: 'Une plume.' }, { img: 'haltere', bac: 'lourd', dit: 'Un haltère.' }, { img: 'enveloppe', bac: 'leger', dit: 'Une lettre.' },
            { img: 'livres', bac: 'lourd', dit: 'Une pile de livres.' }, { img: 'baudruche', bac: 'leger', dit: 'Un ballon gonflé.' }, { img: 'pasteque', bac: 'lourd', dit: 'Une pastèque.' }],
          aide: { leger: 'C’est tout léger, comme une plume.', lourd: 'Oh là là, c’est très lourd\u00a0!' } },
        { t: 'tri', dit: 'Chaque enveloppe va dans la boîte de sa couleur.',
          bacs: [{ id: 'rouge', img: 'boiteRouge', nom: 'Rouge' }, { id: 'bleu', img: 'boiteBleu', nom: 'Bleu' }, { id: 'vert', img: 'boiteVert', nom: 'Vert' }],
          objets: [{ img: 'envRouge', bac: 'rouge', dit: 'Une enveloppe rouge.' }, { img: 'envVert', bac: 'vert', dit: 'Une enveloppe verte.' }, { img: 'envBleu', bac: 'bleu', dit: 'Une enveloppe bleue.' },
            { img: 'envVert', bac: 'vert', dit: 'Une enveloppe verte.' }, { img: 'envRouge', bac: 'rouge', dit: 'Une enveloppe rouge.' }, { img: 'envBleu', bac: 'bleu', dit: 'Une enveloppe bleue.' }],
          aide: { rouge: 'Elle est rouge\u00a0: cherche la boîte rouge.', bleu: 'Elle est bleue\u00a0: cherche la boîte bleue.', vert: 'Elle est verte\u00a0: cherche la boîte verte.' } },
        { t: 'tri', dit: 'Regarde la pastille sur la lettre. Elle te montre la couleur de la boîte.',
          bacs: [{ id: 'rouge', img: 'boiteRouge', nom: 'Rouge' }, { id: 'bleu', img: 'boiteBleu', nom: 'Bleu' }, { id: 'vert', img: 'boiteVert', nom: 'Vert' }, { id: 'jaune', img: 'boiteJaune', nom: 'Jaune' }],
          objets: [{ img: 'pasJaune', bac: 'jaune', dit: 'Une pastille jaune.' }, { img: 'pasBleu', bac: 'bleu', dit: 'Une pastille bleue.' }, { img: 'pasRouge', bac: 'rouge', dit: 'Une pastille rouge.' },
            { img: 'pasVert', bac: 'vert', dit: 'Une pastille verte.' }, { img: 'pasJaune', bac: 'jaune', dit: 'Une pastille jaune.' }, { img: 'pasBleu', bac: 'bleu', dit: 'Une pastille bleue.' }],
          aide: { rouge: 'La pastille est rouge.', bleu: 'La pastille est bleue.', vert: 'La pastille est verte.', jaune: 'La pastille est jaune.' } }
      ] },
    { id: 'prenom', nom: 'À qui est la lettre\u00a0?', img: 'enveloppe', quoi: 'Reconnaître l’initiale et le prénom',
      retenir: 'Sur l’enveloppe, on écrit le prénom de la personne qui va recevoir la lettre.', vrai: 'Cherche la première lettre de ton prénom sur une enveloppe ou dans un livre.',
      manches: [
        { t: 'choix', vue: 'maisons', noms: ['TOM', 'LOLA', 'ZOÉ'], bon: 1, dit: 'Cette lettre est pour Lola. Lola, ça commence par la lettre L. Touche la maison de Lola.', aide: 'Cherche le L de Lola sur la porte.' },
        { t: 'choix', vue: 'maisons', noms: ['NINA', 'SAMI', 'HUGO'], bon: 2, dit: 'Cette lettre est pour Hugo. Hugo, ça commence par la lettre H. Touche la maison de Hugo.', aide: 'Cherche le H de Hugo sur la porte.' },
        { t: 'choix', vue: 'maisons', noms: ['PAUL', 'ROSE', 'INÈS', 'TOM'], bon: 1, dit: 'Cette lettre est pour Rose. Rose, ça commence par la lettre R. Touche la maison de Rose.', aide: 'Cherche le R de Rose sur la porte.' },
        { t: 'choix', vue: 'maisons', noms: ['LÉON', 'LINA', 'LOLA'], bon: 2, dit: 'Attention, tous les prénoms commencent par L\u00a0! Regarde bien toutes les lettres\u00a0: L, O, L, A. Où habite Lola\u00a0?', aide: 'Compare les lettres une par une\u00a0: L, O, L, A.' },
        { t: 'choix', vue: 'maisons', noms: ['TÉO', 'TOM', 'TINA', 'ZOÉ'], bon: 1, dit: 'Cette lettre est pour Tom. Regarde bien toutes les lettres\u00a0: T, O, M. Où habite Tom\u00a0?', aide: 'Compare les lettres une par une\u00a0: T, O, M.' }
      ] },
    { id: 'numeros', nom: 'La rue des numéros', img: 'maison', quoi: 'Les maisons de 1 à 10',
      retenir: 'Chaque maison a son numéro. D’un côté de la rue\u00a0: 1, 3, 5, 7, 9. De l’autre\u00a0: 2, 4, 6, 8, 10.', vrai: 'Dans ta rue, cherche le numéro de ta maison ou de ton immeuble.',
      manches: [
        { t: 'choix', vue: 'rue', nums: [1, 2, 3, 4, 5], bon: 3, dit: 'Cette lettre va au numéro 3. Touche la maison numéro 3.', aide: 'Compte les points sur la lettre, puis cherche le même numéro.' },
        { t: 'choix', vue: 'rue', nums: [1, 2, 3, 4, 5], bon: 5, dit: 'Cette lettre va au numéro 5. Touche la maison numéro 5.', aide: 'Compte les points sur la lettre, puis cherche le même numéro.' },
        { t: 'choix', vue: 'rue', nums: [1, 2, 3, 4, 5, 6, 7, 8, 9, 10], bon: 8, dit: 'La rue est plus longue, avec des maisons des deux côtés. Touche la maison numéro 8.', aide: 'Regarde bien le numéro sur la lettre, et cherche le même sur une porte.' },
        { t: 'choix', vue: 'rue', nums: [1, 2, 3, 4, 5, 6, 7, 8, 9, 10], bon: 6, dit: 'Cette lettre va au numéro 6. Touche la maison numéro 6.', aide: 'Regarde bien le numéro sur la lettre, et cherche le même sur une porte.' },
        { t: 'choix', vue: 'rue', nums: [1, 2, 3, 4, 5, 6, 7, 8, 9, 10], bon: 9, dit: 'Cette lettre va au numéro 9. Touche la maison numéro 9.', aide: 'Regarde bien le numéro sur la lettre, et cherche le même sur une porte.' },
        { t: 'tri', dit: 'Les toits bleus sont d’un côté de la rue, les toits orange de l’autre. Regarde le numéro, et choisis le bon côté.',
          bacs: [{ id: 'impair', gros: '1 3 5 7 9', nom: 'Toits bleus', coul: 'bleu' }, { id: 'pair', gros: '2 4 6 8 10', nom: 'Toits orange', coul: 'orange' }],
          objets: [{ num: 4, bac: 'pair', dit: 'Le numéro 4.' }, { num: 7, bac: 'impair', dit: 'Le numéro 7.' }, { num: 10, bac: 'pair', dit: 'Le numéro 10.' }, { num: 1, bac: 'impair', dit: 'Le numéro 1.' }, { num: 5, bac: 'impair', dit: 'Le numéro 5.' }],
          aide: { impair: 'Cherche ce numéro\u00a0: il est avec les toits bleus.', pair: 'Cherche ce numéro\u00a0: il est avec les toits orange.' } }
      ] },
    { id: 'timbre', nom: 'Le timbre', img: 'timbre', quoi: 'Coller le timbre au bon endroit',
      retenir: 'Le timbre se colle en haut, à droite de l’enveloppe. Sans timbre, la lettre ne part pas\u00a0!', vrai: 'Regarde une vraie enveloppe\u00a0: où est collé le timbre\u00a0?',
      manches: [
        { t: 'choix', vue: 'image', img: 'enveloppe', dit: 'Pour envoyer une lettre, il faut un timbre. Lequel de ces dessins est un timbre\u00a0?', options: [{ img: 'bouton', dit: 'Ça, c’est un bouton.' }, { img: 'timbre', dit: 'Un timbre.' }, { img: 'piece', dit: 'Ça, c’est une pièce.' }], bon: 1, aide: 'Le timbre est un petit carré de papier, avec des petites dents tout autour.' },
        { t: 'place', vue: 'timbre', modele: true, dit: 'Le timbre se colle en haut, à droite. Touche le coin qui clignote.', jetons: [{ img: 'timbre', trou: 'hd' }], aide: 'En haut, à droite\u00a0: c’est le coin qui clignote.' },
        { t: 'place', vue: 'timbre', coul: 'jaune', dit: 'À toi\u00a0! Colle le timbre en haut, à droite de l’enveloppe.', jetons: [{ img: 'timbreCoeur', trou: 'hd' }], aide: 'Pas là\u00a0! Le timbre va en haut, à droite.' },
        { t: 'place', vue: 'timbre', carte: true, dit: 'Voici une carte postale. Le timbre se colle aussi en haut, à droite.', jetons: [{ img: 'timbreEtoile', trou: 'hd' }], aide: 'Pas là\u00a0! Le timbre va en haut, à droite.' },
        { t: 'place', vue: 'timbre', coul: 'vert', dit: 'Encore une lettre à timbrer. Tu sais où coller le timbre\u00a0?', jetons: [{ img: 'timbreFleur', trou: 'hd' }], aide: 'Pas là\u00a0! Le timbre va en haut, à droite.' }
      ] },
    { id: 'chemin', nom: 'La tournée de Plume', img: 'plume', quoi: 'Suivre le chemin sans oublier de maison',
      retenir: 'Le facteur suit son chemin, maison après maison, sans en oublier une seule.', vrai: 'En promenade, compte les boîtes aux lettres que tu vois sur ton chemin.',
      manches: [
        { t: 'chemin', dit: 'Plume part en tournée. Suis le chemin et touche les maisons l’une après l’autre, sans en oublier.', depart: [8, 46], maisons: [[28, 16], [50, 44], [72, 16], [92, 44]], aide: 'Tu as oublié une maison\u00a0! Suis bien le chemin avec ton doigt.' },
        { t: 'chemin', dit: 'Le chemin tourne\u00a0! Suis-le bien, maison après maison.', depart: [8, 12], maisons: [[32, 14], [56, 14], [84, 22], [70, 46], [42, 46]], aide: 'Tu as oublié une maison\u00a0! Suis bien le chemin avec ton doigt.' },
        { t: 'chemin', dit: 'Une grande tournée\u00a0! Six maisons attendent leur courrier. N’en oublie aucune.', depart: [8, 46], maisons: [[14, 16], [36, 14], [44, 42], [64, 46], [72, 16], [92, 30]], aide: 'Tu as oublié une maison\u00a0! Suis bien le chemin avec ton doigt.' }
      ] },
    { id: 'colis', nom: 'Devine le colis', img: 'pq-ours', quoi: 'Deviner ce qu’il y a dedans d’après la forme',
      retenir: 'La forme d’un paquet donne parfois une idée de ce qu’il cache.', vrai: 'Emballe un jouet dans un tissu, et fais deviner ce que c’est.',
      manches: [
        { t: 'choix', vue: 'image', img: 'pq-ballon', dit: 'Regarde la forme de ce colis. Qu’est-ce qui se cache dedans\u00a0?', options: [{ img: 'livre', dit: 'Un livre.' }, { img: 'ballon', dit: 'Un ballon.' }, { img: 'guitare', dit: 'Une guitare.' }], bon: 1, aide: 'Le colis est tout rond.', apres: 'Oui, c’est un ballon\u00a0!' },
        { t: 'choix', vue: 'image', img: 'pq-guitare', dit: 'Et ce colis\u00a0? Regarde bien sa forme.', options: [{ img: 'guitare', dit: 'Une guitare.' }, { img: 'parapluie', dit: 'Un parapluie.' }, { img: 'ours', dit: 'Un ours en peluche.' }], bon: 0, aide: 'Le colis a un long manche et un gros ventre.', apres: 'Oui, c’est une guitare\u00a0!' },
        { t: 'choix', vue: 'image', img: 'pq-ours', dit: 'Oh, un colis avec deux oreilles\u00a0! Qu’est-ce que c’est\u00a0?', options: [{ img: 'raquette', dit: 'Une raquette.' }, { img: 'ballon', dit: 'Un ballon.' }, { img: 'ours', dit: 'Un ours en peluche.' }], bon: 2, aide: 'Regarde\u00a0: deux oreilles, deux bras, deux jambes.', apres: 'Oui, c’est un ours en peluche\u00a0!' },
        { t: 'choix', vue: 'image', img: 'pq-parapluie', dit: 'Quel drôle de colis\u00a0! Qu’y a-t-il dedans\u00a0?', options: [{ img: 'cerfvolant', dit: 'Un cerf-volant.' }, { img: 'parapluie', dit: 'Un parapluie.' }, { img: 'livre', dit: 'Un livre.' }], bon: 1, aide: 'Il a une poignée en forme de crochet.', apres: 'Oui, c’est un parapluie\u00a0!' },
        { t: 'choix', vue: 'image', img: 'pq-raquette', dit: 'Encore un colis à deviner.', options: [{ img: 'raquette', dit: 'Une raquette.' }, { img: 'guitare', dit: 'Une guitare.' }, { img: 'cerfvolant', dit: 'Un cerf-volant.' }], bon: 0, aide: 'Un rond tout en haut, et un manche pour le tenir.', apres: 'Oui, c’est une raquette\u00a0!' },
        { t: 'choix', vue: 'image', img: 'pq-cerfvolant', dit: 'Le dernier colis\u00a0! Regarde ses quatre pointes.', options: [{ img: 'livre', dit: 'Un livre.' }, { img: 'ours', dit: 'Un ours en peluche.' }, { img: 'cerfvolant', dit: 'Un cerf-volant.' }], bon: 2, aide: 'Il est pointu en haut et en bas.', apres: 'Oui, c’est un cerf-volant\u00a0!' }
      ] },
    { id: 'carte', nom: 'Ma carte pour toi', img: 'coeur', quoi: 'Choisir une image et des mots doux',
      retenir: 'Une carte, ça fait plaisir\u00a0: on choisit une image et des mots gentils pour quelqu’un.', vrai: 'Fais un dessin pour quelqu’un que tu aimes, et dicte un mot doux à un grand.',
      manches: [
        { t: 'carte',
          pour: [{ img: 'mamie', nom: 'Mamie', dit: 'Pour Mamie.' }, { img: 'papi', nom: 'Papi', dit: 'Pour Papi.' }, { img: 'copain', nom: 'mon copain', dit: 'Pour mon copain.' }, { img: 'copine', nom: 'ma copine', dit: 'Pour ma copine.' }],
          images: [{ img: 'soleil', dit: 'Un soleil.' }, { img: 'coeur', dit: 'Un cœur.' }, { img: 'gateau', dit: 'Un gâteau.' }, { img: 'fleur', dit: 'Une fleur.' }, { img: 'etoile', dit: 'Une étoile.' }, { img: 'arcenciel', dit: 'Un arc-en-ciel.' }],
          mots: ['Je t’aime très fort.', 'Joyeux anniversaire\u00a0!', 'Merci beaucoup\u00a0!', 'Gros bisous\u00a0!'],
          dits: ['Tu vas faire une carte. Pour qui est-elle\u00a0? Touche une personne.', 'Choisis une belle image pour ta carte.', 'Touche les bulles pour écouter les mots. Choisis ceux que tu préfères, puis touche le bouton vert.', 'Ta carte est prête\u00a0! Touche la boîte aux lettres pour l’envoyer.'] }
      ] },
    { id: 'voyage', nom: 'Le voyage de la lettre', img: 'vCamion', quoi: 'Quatre images à remettre dans l’ordre',
      retenir: 'La lettre va dans la boîte, puis au centre de tri, puis dans le camion, et le facteur l’apporte.', vrai: 'Poste une vraie lettre avec un grand, et guette le facteur près de chez toi.',
      manches: [
        { t: 'info', vue: 'histoire', images: ['vBoite', 'vTri', 'vCamion', 'vFacteur'], dit: 'Écoute le voyage de la lettre. On la glisse dans la boîte. Au centre de tri, on range les lettres. Le camion les emporte. Et le facteur l’apporte à la maison\u00a0!', bouton: 'J’ai compris' },
        { t: 'choix', vue: 'image', img: 'enveloppe', dit: 'Qu’est-ce qu’on fait en premier avec la lettre\u00a0?', options: [{ img: 'vFacteur', dit: 'Le facteur apporte la lettre.' }, { img: 'vBoite', dit: 'On glisse la lettre dans la boîte.' }, { img: 'vCamion', dit: 'Le camion emporte les lettres.' }], bon: 1, aide: 'Au tout début, la lettre est encore dans ta main.', apres: 'Oui\u00a0! D’abord, on la glisse dans la boîte.' },
        { t: 'choix', vue: 'image', img: 'enveloppe', dit: 'Et tout à la fin, qui apporte la lettre à la maison\u00a0?', options: [{ img: 'vTri', dit: 'Le centre de tri.' }, { img: 'vBoite', dit: 'La boîte aux lettres.' }, { img: 'vFacteur', dit: 'Le facteur.' }], bon: 2, aide: 'Il a une casquette et une sacoche.', apres: 'Oui\u00a0! C’est le facteur.' },
        { t: 'place', vue: 'ordre', dit: 'Remets le voyage de la lettre dans l’ordre. Touche une image, puis touche sa place.',
          jetons: [{ img: 'vBoite', trou: 0, dit: 'On glisse la lettre dans la boîte.' }, { img: 'vTri', trou: 1, dit: 'Au centre de tri, on range les lettres.' }, { img: 'vCamion', trou: 2, dit: 'Le camion emporte les lettres.' }, { img: 'vFacteur', trou: 3, dit: 'Le facteur apporte la lettre.' }],
          aide: 'Pas tout de suite\u00a0! La boîte, le centre de tri, le camion, puis le facteur.' }
      ] }
  ];

  /* ───────── 7 ans ───────── */
  var ZOE = adr('Mme Zoé Lambert', 6, 0, '35000'), EXP = { qui: 'Tom Petit', rue: '3 rue du Port', cp: '29200', ville: VILLES['29200'] };
  var INVIT1 = { titre: 'Invitation', lignes: ['Cher Sami,', 'Je t’invite à mon anniversaire, samedi 14 juin, de 14\u00a0h à 17\u00a0h, chez moi, au 5 rue du Moulin.', 'Apporte ton maillot de bain\u00a0!', 'Réponds-moi avant le 7 juin.', 'Zoé'] };
  var INVIT2 = { titre: 'Fête de l’école', lignes: ['Chers parents, chers enfants,', 'Vous êtes invités à la fête de l’école, vendredi 27 juin, à 18\u00a0h, dans la cour.', 'Chaque famille apporte un gâteau ou une boisson.', 'Merci de répondre avant le 20 juin.', 'La maîtresse, Mme Leroy'] };
  function q(inv, dit, options, bon, aide, apres) { return { t: 'choix', vue: 'texte', carton: inv, dit: dit, options: options.map(function (x) { return { txt: x }; }), bon: bon, aide: aide, apres: apres }; }
  function delai(depart, jours, dit, faux) {
    var bon = jourApres(depart, jours);
    return { t: 'choix', vue: 'semaine', depart: depart, jours: jours, arrivee: bon, dit: dit,
      options: [{ txt: faux[0] }, { txt: bon }, { txt: faux[1] }], bon: 1, aide: 'Pars de ' + depart + ' et avance de ' + jours + ' jours, un par un.', apres: 'Oui\u00a0! ' + depart.charAt(0).toUpperCase() + depart.slice(1) + ' plus ' + jours + ' jours\u00a0: ' + bon + '.' };
  }
  var SEPT = [
    { id: 'enveloppe', nom: 'L’enveloppe', img: 'enveloppe', quoi: 'Destinataire, adresse, code postal, ville, timbre',
      retenir: 'Sur l’enveloppe\u00a0: le destinataire, le numéro et la rue, le code postal et la ville. Le timbre en haut à droite, l’expéditeur au dos.', vrai: 'Écris l’adresse de quelqu’un de ta famille sur une vraie enveloppe.',
      manches: [
        { t: 'place', vue: 'envNum', adr: ZOE, exp: EXP, dit: 'Chaque partie de l’enveloppe a un nom. Place chaque étiquette sur le bon numéro.',
          jetons: [{ txt: 'Le destinataire', trou: 0 }, { txt: 'Le numéro et la rue', trou: 1 }, { txt: 'Le code postal', trou: 2 }, { txt: 'La ville', trou: 3 }, { txt: 'Le timbre', trou: 4 }, { txt: 'L’expéditeur', trou: 5 }],
          noms: ['celui qui reçoit la lettre', 'où il habite', 'cinq chiffres', 'après le code postal', 'en haut à droite', 'celui qui envoie, au dos'],
          aide: 'Le destinataire reçoit la lettre, l’expéditeur l’envoie. Le code postal a cinq chiffres.' },
        { t: 'place', vue: 'envVide', dit: 'Écris l’enveloppe pour Paul Roche. Place chaque ligne au bon endroit, et n’oublie pas le timbre.',
          jetons: [{ txt: 'M. Paul Roche', trou: 0 }, { txt: '8 rue du Moulin', trou: 1 }, { txt: '44000 Nantes', trou: 2 }, { img: 'timbre', trou: 't' }],
          aide: 'D’abord le nom, puis le numéro et la rue, puis le code postal et la ville. Le timbre va en haut à droite.' },
        { t: 'choix', vue: 'titre', img: 'boiteNuit', dit: 'Une seule de ces trois enveloppes peut partir. Laquelle\u00a0?',
          options: [{ env: { l: ['Mme Rose Morel', '7 rue du Port', '33000 Bordeaux'] } }, { env: { l: ['M. Sami Brun', '2 rue des Lilas', '69001 Lyon'], timbre: 1 } }, { env: { l: ['Mme Inès Caron', '4 rue du Moulin'], timbre: 1 } }], bon: 1,
          aide: 'Vérifie tout\u00a0: le nom, la rue, le code postal, la ville… et le timbre.', apres: 'Oui\u00a0! Il manquait le timbre sur la première, et le code postal et la ville sur la troisième.' },
        { t: 'choix', vue: 'titre', img: 'vRecu', dit: 'À quoi sert l’adresse de l’expéditeur, au dos de l’enveloppe\u00a0?',
          options: [{ txt: 'À décorer l’enveloppe.' }, { txt: 'À renvoyer la lettre si le destinataire est introuvable.' }, { txt: 'À payer moins cher.' }], bon: 1,
          aide: 'Imagine que le facteur ne trouve pas la maison. Où ira la lettre\u00a0?', apres: 'Oui\u00a0! Si la lettre ne trouve pas son destinataire, elle revient chez l’expéditeur.' }
      ] },
    { id: 'plan', nom: 'Le plan du quartier', img: 'plan', quoi: 'Lire une adresse et trouver la bonne boîte',
      retenir: 'Pour trouver une maison, on lit d’abord le nom de la rue, puis le numéro. Numéros impairs d’un côté, pairs de l’autre.', vrai: 'Cherche ta rue sur un plan de ta ville, avec un grand.',
      manches: [
        { t: 'choix', vue: 'plan', adr: adr('M. Paul Roche', 3, 0, '35000'), dit: 'Lis l’adresse, puis touche la bonne maison sur le plan.', aide: 'Cherche d’abord la rue des Lilas, puis le numéro 3.' },
        { t: 'choix', vue: 'plan', adr: adr('Mme Inès Caron', 6, 1, '35000'), dit: 'Une nouvelle lettre\u00a0! Lis bien le nom de la rue.', aide: 'Cherche d’abord la rue du Port, puis le numéro 6.' },
        { t: 'choix', vue: 'plan', adr: adr('Lola Petit', 8, 2, '35000'), dit: 'Où habite Lola Petit\u00a0?', aide: 'Cherche d’abord la rue du Moulin, puis le numéro 8.' },
        { t: 'choix', vue: 'plan', adr: adr('M. Sami Brun', 6, 0, '35000'), dit: 'Attention\u00a0: il y a un numéro 6 dans chaque rue\u00a0! Lis bien l’adresse.', aide: 'Le numéro 6, oui… mais dans la rue des Lilas.' },
        { t: 'choix', vue: 'plan', adr: adr('Mme Rose Morel', 7, 1, '35000'), dit: 'Dernière lettre de la tournée. Les numéros impairs sont tous du même côté.', aide: 'Cherche d’abord la rue du Port, puis le numéro 7, du côté des numéros impairs.' }
      ] },
    { id: 'codes', nom: 'Les codes postaux', img: 'sac', quoi: 'Trier par code postal et par département',
      retenir: 'Un code postal a cinq chiffres. Les deux premiers donnent presque toujours le numéro du département.', vrai: 'Quel est ton code postal\u00a0? Et le numéro de ton département\u00a0?',
      manches: [
        { t: 'info', vue: 'code', dit: 'Un code postal a cinq chiffres. Les deux premiers donnent le numéro du département\u00a0: 35000, c’est Rennes, dans le département 35, l’Ille-et-Vilaine.', bouton: 'J’ai compris' },
        { t: 'tri', dit: 'Trie le courrier\u00a0: regarde les deux premiers chiffres du code postal.', bacs: ['29', '35', '44'].map(bacDep),
          objets: [pli('29200', 'M. Léon Abgrall', '4 rue du Phare'), pli('35000', 'Mme Nina Rouault', '12 rue des Lilas'), pli('44000', 'Hugo Blin', '7 place du Marché'), pli('35400', 'Mme Lina Macé', '3 allée des Pins'), pli('29000', 'Téo Kermarec', '9 rue du Port'), pli('44600', 'M. Paul Guérin', '21 rue de la Gare')],
          aideCode: true },
        { t: 'tri', dit: 'Un nouveau sac de courrier, pour le Sud et pour Lyon. Regarde toujours les deux premiers chiffres.', bacs: ['13', '31', '69'].map(bacDep),
          objets: [pli('13001', 'Mme Rose Fabre', '5 rue du Soleil'), pli('69001', 'M. Sami Perrin', '18 rue des Tilleuls'), pli('31000', 'Inès Bonnet', '2 place de la Fontaine'), pli('13100', 'M. Tom Arnaud', '6 allée des Oliviers'), pli('69100', 'Zoé Chevalier', '11 rue du Moulin'), pli('31700', 'Mme Lola Marty', '8 rue des Violettes')],
          aideCode: true },
        { t: 'tri', dit: 'Quatre sacs, cette fois\u00a0! Attention au zéro\u00a0: 06, ce n’est pas 60.', bacs: ['06', '33', '59', '67'].map(bacDep),
          objets: [pli('59000', 'M. Hugo Delattre', '14 rue du Beffroi'), pli('67000', 'Mme Nina Muller', '1 place de la Cigogne'), pli('33000', 'Paul Lafon', '10 rue des Vignes'), pli('06000', 'Mme Lina Giraud', '3 rue de la Plage'), pli('59100', 'Téo Leclercq', '25 rue du Canal'), pli('06400', 'M. Léon Martel', '7 allée des Mimosas'), pli('33120', 'Rose Dubourg', '16 rue de la Dune'), pli('67500', 'Mme Zoé Klein', '4 rue du Houblon')],
          aideCode: true },
        { t: 'choix', vue: 'titre', pli: ['Mme Inès Favre', '5 rue du Lac', '74000 Annecy'], dit: 'Dans quel département va cette lettre\u00a0?', options: [{ txt: '47 – Lot-et-Garonne' }, { txt: '74 – Haute-Savoie' }, { txt: '40 – Landes' }], bon: 1,
          aide: 'Lis les deux premiers chiffres du code, dans l’ordre.', apres: 'Oui\u00a0! 74000 commence par 74\u00a0: c’est la Haute-Savoie.' },
        { t: 'choix', vue: 'titre', img: 'enveloppe', dit: 'Quel code postal est bien écrit\u00a0?', options: [{ txt: '3500' }, { txt: '350\u00a0000' }, { txt: '35000' }], bon: 2,
          aide: 'Compte les chiffres\u00a0: il en faut cinq, ni plus ni moins.', apres: 'Oui\u00a0! Un code postal a exactement cinq chiffres.' }
      ] },
    { id: 'peser', nom: 'Peser et affranchir', img: 'balance', quoi: 'Le tarif selon le poids, et la somme juste en timbres',
      retenir: 'Plus une lettre est lourde, plus il faut de timbres. On pèse, on lit le tarif, on additionne les timbres.', vrai: 'Pèse une lettre sur la balance de la cuisine. Combien de grammes\u00a0?',
      manches: [
        { t: 'info', vue: 'tarifs', dit: 'Voici les tarifs de la poste de Plume. Ils sont inventés pour le jeu\u00a0: les vrais tarifs sont affichés dans les bureaux de poste. Plus c’est lourd, plus c’est cher\u00a0!', bouton: 'J’ai compris' },
        { t: 'timbres', objet: 'une carte postale', img: 'carte', poids: 8 },
        { t: 'timbres', objet: 'une lettre avec des photos', img: 'enveloppe', poids: 45 },
        { t: 'timbres', objet: 'un petit livre', img: 'livre', poids: 180 },
        { t: 'timbres', objet: 'une grosse lettre', img: 'envJaune', poids: 100, astuce: 'Jusqu’à 100\u00a0g, cela veut dire 100\u00a0g ou moins.' },
        { t: 'timbres', objet: 'un colis de livres', img: 'colis', poids: 320 }
      ] },
    { id: 'cartepostale', nom: 'La carte postale', img: 'carte', quoi: 'Formule d’appel, message, politesse, signature',
      retenir: 'Une carte commence par une formule d’appel, continue par le message, puis une formule de politesse, et finit par la signature.', vrai: 'Écris une vraie carte postale, avec ses quatre parties.',
      manches: [
        { t: 'place', vue: 'ordre', colonne: true, noms: ['La formule d’appel', 'Le message', 'La formule de politesse', 'La signature'], dit: 'Lola écrit à sa grand-mère. Remets les quatre parties de sa carte dans l’ordre.',
          jetons: [{ txt: 'Chère Mamie,', trou: 0 }, { txt: 'Nous sommes bien arrivés à la mer. Je me baigne tous les jours\u00a0!', trou: 1 }, { txt: 'Je t’embrasse très fort.', trou: 2 }, { txt: 'Lola', trou: 3 }],
          aide: 'On commence par dire à qui on écrit, et on signe tout à la fin.' },
        { t: 'place', vue: 'ordre', colonne: true, noms: ['La formule d’appel', 'Le message', 'La formule de politesse', 'La signature'], dit: 'Sami écrit à son copain Hugo. Remets sa carte dans l’ordre.',
          jetons: [{ txt: 'Cher Hugo,', trou: 0 }, { txt: 'Je suis à la montagne chez mes cousins. Hier, nous avons vu des marmottes.', trou: 1 }, { txt: 'À bientôt\u00a0!', trou: 2 }, { txt: 'Sami', trou: 3 }],
          aide: 'On commence par dire à qui on écrit, et on signe tout à la fin.' },
        { t: 'choix', vue: 'titre', img: 'crayon', dit: 'Quelle phrase est bien écrite\u00a0?', options: [{ txt: 'nous avons visité un château.' }, { txt: 'Nous avons visité un château' }, { txt: 'Nous avons visité un château.' }], bon: 2,
          aide: 'Une phrase commence par une majuscule et finit par un point.', apres: 'Oui\u00a0! Une majuscule au début, un point à la fin.' },
        { t: 'choix', vue: 'titre', img: 'crayon', dit: 'Quelle formule d’appel est bien écrite\u00a0?', options: [{ txt: 'Cher Tom,' }, { txt: 'cher tom,' }, { txt: 'Cher tom,' }], bon: 0,
          aide: 'Il faut une majuscule au début, et une majuscule au prénom.', apres: 'Oui\u00a0! Les prénoms prennent toujours une majuscule.' },
        { t: 'choix', vue: 'titre', img: 'crayon', dit: 'Tu poses une question à ton ami. Quelle phrase est bien écrite\u00a0?', options: [{ txt: 'Comment vas-tu.' }, { txt: 'Comment vas-tu\u00a0?' }, { txt: 'comment vas-tu\u00a0?' }], bon: 1,
          aide: 'Une question commence par une majuscule et finit par un point d’interrogation.', apres: 'Oui\u00a0! Une question finit par un point d’interrogation.' }
      ] },
    { id: 'ton', nom: 'Le bon ton', img: 'bulles', quoi: 'Copain, grand-mère ou maîtresse\u00a0: à chacun ses mots',
      retenir: 'On n’écrit pas de la même façon à un copain, à sa grand-mère ou à sa maîtresse. Dans une lettre polie à un adulte, on dit «\u00a0vous\u00a0».', vrai: 'Écris un petit mot de remerciement à ta maîtresse ou à ton maître.',
      manches: [
        { t: 'tri', dit: 'Pour qui est chaque phrase\u00a0? Pour Tom le copain, pour Mamie ou pour la maîtresse\u00a0?',
          bacs: [{ id: 'copain', img: 'copain', nom: 'Tom, le copain' }, { id: 'mamie', img: 'mamie', nom: 'Mamie' }, { id: 'maitresse', img: 'maitresse', nom: 'La maîtresse' }],
          objets: [{ mot: 'Salut Tom\u00a0! Tu viens jouer au ballon mercredi\u00a0?', bac: 'copain' }, { mot: 'Ma chère Mamie, tu me manques beaucoup.', bac: 'mamie' }, { mot: 'Bonjour Madame, je vous remercie pour la belle sortie.', bac: 'maitresse' },
            { mot: 'Gros bisous, ma petite Mamie chérie\u00a0!', bac: 'mamie' }, { mot: 'Trop bien, ta cabane\u00a0! À demain, Tom\u00a0!', bac: 'copain' }, { mot: 'Je vous souhaite de bonnes vacances, Madame.', bac: 'maitresse' }],
          aide: { copain: 'Cherche le prénom dans la phrase.', mamie: 'Cherche à qui la phrase parle.', maitresse: 'Regarde\u00a0: «\u00a0Madame\u00a0» et «\u00a0vous\u00a0». C’est une phrase très polie.' } },
        { t: 'choix', vue: 'titre', img: 'maitresse', dit: 'Tu écris à ta maîtresse. Quelle formule choisis-tu pour finir\u00a0?', options: [{ txt: 'Salut, à plus\u00a0!' }, { txt: 'Gros bisous partout\u00a0!' }, { txt: 'Je vous dis à bientôt, Madame.' }], bon: 2,
          aide: 'À la maîtresse, on dit «\u00a0vous\u00a0» et on reste poli.', apres: 'Oui\u00a0! C’est poli, et on dit «\u00a0vous\u00a0».' },
        { t: 'choix', vue: 'titre', img: 'copain', dit: 'Tu écris à ton copain Tom. Comment commences-tu\u00a0?', options: [{ txt: 'Salut Tom\u00a0!' }, { txt: 'Bonjour Monsieur,' }, { txt: 'Madame la Directrice,' }], bon: 0,
          aide: 'Tom est ton copain\u00a0: pas besoin de dire «\u00a0Monsieur\u00a0».', apres: 'Oui\u00a0! Avec un copain, on peut écrire tout simplement.' },
        { t: 'choix', vue: 'titre', img: 'mamie', dit: 'Tu écris à ta grand-mère. Comment finis-tu ta lettre\u00a0?', options: [{ txt: 'Veuillez agréer mes salutations.' }, { txt: 'Je t’embrasse très fort.' }, { txt: 'Salut, mon pote\u00a0!' }], bon: 1,
          aide: 'À sa grand-mère, on écrit avec tendresse.', apres: 'Oui\u00a0! Des mots tendres pour Mamie.' },
        { t: 'choix', vue: 'titre', img: 'maitresse', dit: 'Tu demandes de ses nouvelles à ta maîtresse, en lui disant «\u00a0vous\u00a0». Quelle phrase choisis-tu\u00a0?', options: [{ txt: 'Ça roule\u00a0?' }, { txt: 'Comment vas-tu\u00a0?' }, { txt: 'Comment allez-vous\u00a0?' }], bon: 2,
          aide: 'Cherche le mot «\u00a0vous\u00a0» dans la phrase.', apres: 'Oui\u00a0! «\u00a0Vous\u00a0» dans une lettre polie, «\u00a0tu\u00a0» pour les copains et la famille.' }
      ] },
    { id: 'invitation', nom: 'L’invitation', img: 'invitation', quoi: 'Qui, quand, où\u00a0: retrouver les informations',
      retenir: 'Dans une invitation, on cherche\u00a0: qui invite, quel jour, à quelle heure, à quel endroit, et avant quand répondre.', vrai: 'Écris une invitation pour un goûter, avec le jour, l’heure et le lieu.',
      manches: [
        q(INVIT1, 'Lis l’invitation. Qui invite Sami\u00a0?', ['Sami', 'Zoé', 'Mamie'], 1, 'Celui qui invite signe tout en bas.', 'Oui\u00a0! C’est Zoé qui signe l’invitation.'),
        q(INVIT1, 'Quel jour a lieu la fête\u00a0?', ['Samedi 7 juin', 'Dimanche 14 juin', 'Samedi 14 juin'], 2, 'Attention\u00a0: il y a deux dates dans l’invitation. Laquelle est celle de la fête\u00a0?', 'Oui\u00a0! Le 7 juin, c’est la date pour répondre.'),
        q(INVIT1, 'Où a lieu la fête\u00a0?', ['Chez Zoé, 5 rue du Moulin', 'À la piscine', 'À l’école'], 0, 'Cherche les mots «\u00a0chez moi\u00a0». Qui écrit\u00a0?', 'Oui\u00a0! «\u00a0Chez moi\u00a0», c’est chez Zoé.'),
        q(INVIT1, 'À quelle heure la fête finit-elle\u00a0?', ['À 14 h', 'À 17 h', 'À 7 h'], 1, 'Cherche «\u00a0de… à…\u00a0»\u00a0: la deuxième heure est celle de la fin.', 'Oui\u00a0! De 14\u00a0h à 17\u00a0h\u00a0: la fête dure trois heures.'),
        q(INVIT1, 'Que doit apporter Sami\u00a0?', ['Un gâteau', 'Un ballon', 'Son maillot de bain'], 2, 'Cherche le mot «\u00a0apporte\u00a0».', 'Oui\u00a0! On va sûrement se baigner.'),
        q(INVIT1, 'Sami répond à Zoé. Quelle réponse est la bonne\u00a0?', ['Cher Sami, merci\u00a0! Je viendrai samedi. Zoé', 'Chère Zoé, merci pour ton invitation\u00a0! Je viendrai samedi 14 juin. Sami', 'Chère Zoé, je viendrai dimanche à la piscine. Sami'], 1, 'Qui écrit la réponse, et à qui\u00a0? Vérifie aussi le jour.', 'Oui\u00a0! Sami écrit à Zoé, remercie, et confirme le bon jour.'),
        q(INVIT2, 'Une autre invitation. Où a lieu la fête de l’école\u00a0?', ['Dans la cour', 'Dans la classe', 'À la mairie'], 0, 'Relis la deuxième phrase jusqu’au bout.', 'Oui\u00a0! Dans la cour de l’école.'),
        q(INVIT2, 'Avant quelle date faut-il répondre\u00a0?', ['Avant le 27 juin', 'Avant le 18 juin', 'Avant le 20 juin'], 2, 'Cherche le mot «\u00a0répondre\u00a0».', 'Oui\u00a0! Le 27 juin, c’est le jour de la fête.'),
        q(INVIT2, 'Qui a écrit cette invitation\u00a0?', ['Les parents', 'La maîtresse, Mme Leroy', 'Zoé'], 1, 'La signature est tout en bas.', 'Oui\u00a0! C’est la maîtresse qui signe.')
      ] },
    { id: 'tournee', nom: 'La tournée la plus courte', img: 'vVelo', quoi: 'Passer partout en faisant le moins de chemin',
      retenir: 'Avant de partir, le facteur prépare sa tournée pour passer partout sans faire de chemin en trop.', vrai: 'Pour ranger ta chambre, trouve le chemin le plus court entre les étagères.',
      manches: [
        { t: 'tournee', dit: 'Plume part de la poste, passe dans les trois maisons et revient à la poste. Touche les maisons dans l’ordre de la tournée la plus courte.', depart: [0, 4], maisons: [[1, 1], [5, 4], [4, 0]] },
        { t: 'tournee', dit: 'Quatre maisons, maintenant. Compte les cases de chaque trajet, et cherche la tournée la plus courte.', depart: [0, 0], maisons: [[5, 0], [1, 3], [6, 3], [3, 4]] },
        { t: 'tournee', dit: 'Dernière tournée\u00a0! Évite les allers-retours inutiles.', depart: [3, 2], maisons: [[0, 0], [6, 4], [0, 4], [6, 0]] }
      ] },
    { id: 'voyage7', nom: 'Le voyage et les délais', img: 'vAvion', quoi: 'Boîte, centre de tri, camion ou avion, facteur',
      retenir: 'Une lettre voyage\u00a0: boîte aux lettres, levée, centre de tri, transport, puis distribution par le facteur. Cela prend du temps\u00a0!', vrai: 'Envoie-toi une lettre à ta propre adresse, et compte les jours jusqu’à son arrivée.',
      manches: [
        { t: 'place', vue: 'ordre', dit: 'Remets les cinq étapes du voyage d’une lettre dans l’ordre.',
          jetons: [{ img: 'vBoite', txt: 'La boîte aux lettres', trou: 0 }, { img: 'vLevee', txt: 'La levée du courrier', trou: 1 }, { img: 'vTri', txt: 'Le centre de tri', trou: 2 }, { img: 'vCamion', txt: 'Le transport', trou: 3 }, { img: 'vFacteur', txt: 'La distribution', trou: 4 }],
          aide: 'La lettre est postée, ramassée, triée, transportée, puis distribuée.' },
        { t: 'choix', vue: 'titre', img: 'enveloppe', dit: 'Une lettre part de Rennes pour Montréal, au Canada, de l’autre côté de l’océan. Comment traverse-t-elle l’océan\u00a0?', options: [{ img: 'vCamion', txt: 'En camion' }, { img: 'vAvion', txt: 'En avion' }, { img: 'vVelo', txt: 'À vélo' }], bon: 1,
          aide: 'Un camion ne roule pas sur l’océan\u00a0!', apres: 'Oui\u00a0! Pour aller très loin, la lettre prend l’avion.' },
        { t: 'choix', vue: 'titre', img: 'enveloppe', dit: 'Une lettre part de Rennes pour Saint-Malo, dans le même département. Comment voyage-t-elle\u00a0?', options: [{ img: 'vFusee', txt: 'En fusée' }, { img: 'vAvion', txt: 'En avion' }, { img: 'vCamion', txt: 'En camion' }], bon: 2,
          aide: 'Les deux villes sont tout près l’une de l’autre.', apres: 'Oui\u00a0! Pour un petit trajet, le camion suffit.' },
        delai('lundi', 2, 'Dans ce jeu, une lettre met 2 jours pour arriver (ce délai est inventé). Elle est postée lundi. Quel jour arrive-t-elle\u00a0?', ['mardi', 'jeudi']),
        delai('mardi', 4, 'Dans ce jeu, un colis met 4 jours pour arriver. Il est posté mardi. Quel jour arrive-t-il\u00a0?', ['vendredi', 'dimanche']),
        { t: 'choix', vue: 'semaine', depart: 'mercredi', jours: 2, arrivee: 'vendredi', inverse: true, dit: 'La carte d’anniversaire de Mamie doit arriver vendredi. Elle met 2 jours. Quel jour faut-il la poster\u00a0?',
          options: [{ txt: 'jeudi' }, { txt: 'lundi' }, { txt: 'mercredi' }], bon: 2, aide: 'Pars de vendredi et recule de 2 jours, un par un.', apres: 'Oui\u00a0! Mercredi plus 2 jours\u00a0: vendredi.' }
      ] },
    { id: 'atelier', nom: 'L’atelier d’écriture', img: 'crayon', quoi: 'Écrire sa lettre, la garder ou l’imprimer',
      retenir: 'Tu sais écrire une vraie lettre\u00a0: une formule d’appel, ton message, une formule de politesse et ta signature.', vrai: 'Imprime ta lettre ou recopie-la, glisse-la dans une enveloppe et poste-la\u00a0!',
      manches: [
        { t: 'atelier', dit: 'Voici ton atelier. Écris ta lettre\u00a0: à qui tu écris, ton message, une formule de politesse et ta signature. Tu peux la garder et l’imprimer.',
          appels: ['Cher ', 'Chère ', 'Bonjour '], fins: ['Je t’embrasse.', 'À bientôt\u00a0!', 'Merci beaucoup\u00a0!', 'Gros bisous\u00a0!'], papiers: ['blanc', 'ciel', 'pois', 'lignes'] }
      ] }
  ];
  var Poste = { ACTIVITES: { 4: QUATRE, 7: SEPT }, DEPARTEMENTS: DEPARTEMENTS, VILLES: VILLES, JOURS: JOURS, TARIFS: TARIFS, TIMBRES: TIMBRES, MAX_TIMBRES: MAX_TIMBRES, RUES: RUES, COTES: COTES, GRADES: GRADES,
    prix: prix, prixDit: prixDit, tarifPour: tarifPour, distance: distance, longueur: longueur, tournees: tournees, monnaie: monnaie, jourApres: jourApres };
  if (typeof module !== 'undefined' && module.exports) module.exports = Poste; else racine.Poste = Poste;
})(typeof window !== 'undefined' ? window : this);
