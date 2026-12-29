// L'internet malin, la série difficile (9) : onze missions de plus, posées sur donnees.js (mêmes sortes de manches, plus quelques tirages calculés).
// Nouvelles sortes : lampes (allumer un nombre en binaire), cesar (décoder un mot), calcul (débits, tailles, codes, points d'une machine), adresse (la vraie adresse d'un site).
// Chaque tirage calculé garde ses nombres dans d.calc : verifier.js refait le compte sans se fier à ce fichier. Les adresses finissent par .example ou .test, réservés aux exemples.
(function () {
  'use strict';
  var M = typeof module !== 'undefined' && module.exports ? require('./donnees.js') : window.Internet, R = M.R, FAIT = M.FAIT;
  // les tirages faits de mots français (le mot codé, le nom d'un site) ont leur liste anglaise : on la prend quand l'écran est en anglais
  function ici(nom) { return typeof window !== 'undefined' && window.Langues && window.Langues.langue === 'en' && R[nom + 'En'] ? nom + 'En' : nom; }
  function e(rnd, a, b) { return a + Math.floor(rnd() * (b - a + 1)); }
  function un(rnd, l) { return l[e(rnd, 0, l.length - 1)]; }
  function nb(n) { return String(n).replace(/\B(?=(\d{3})+$)/g, '\u00a0'); }
  // une bonne réponse et trois fausses, chacune avec sa raison ; les doublons sont remplacés par des voisins
  function nombres(d, rnd, bon, faux, aide, unite) {
    var vus = [bon], l = [{ mot: nb(bon) + (unite || ''), ok: 1 }], k;
    faux.concat([[bon * 2, aide], [bon + 10, aide], [bon + 5, aide], [bon + 1, aide]]).forEach(function (f) { if (l.length < 4 && f[0] > 0 && Math.floor(f[0]) === f[0] && vus.indexOf(f[0]) < 0) { vus.push(f[0]); l.push({ mot: nb(f[0]) + (unite || ''), aide: f[1] }); } });
    for (k = 0; k < l.length; k++) l[k].val = vus[k];
    d.t = 'choix'; d.chiffres = 1; d.options = l.sort(function (a, b) { return a.val - b.val; });
  }

  /* ═════════ LES TIRAGES CALCULÉS ═════════ */
  var CALC = {
    binaire: function (d, rnd) {
      var n = e(rnd, 5, 15), b = n.toString(2), s; while (b.length < 4) b = '0' + b; s = b.split('').map(function (x, i) { return x === '1' ? [8, 4, 2, 1][i] : 0; }).filter(Boolean);
      d.calc = { k: 'binaire', b: b }; d.img = 'ordinateur'; d.txt = 'La machine écrit ' + b + '. Les places valent 8, 4, 2 et 1. Quel est ce nombre ?';
      nombres(d, rnd, n, [[parseInt(b.split('').reverse().join(''), 2), 'Attention au sens : la première place, à gauche, vaut 8.'], [s.length, 'Tu as compté les 1. Il faut ajouter la valeur de leurs places.'], [15 - n, 'Ça, ce sont les places marquées 0. On ajoute celles marquées 1.']], 'Ajoute seulement les places où il y a un 1.');
      d.savoir = (s.length > 1 ? s.join(' + ') + ' = ' + n : 'Une seule place : ' + n) + '. Avec des 0 et des 1, une machine écrit tous les nombres.';
    },
    debit: function (d, rnd) {
      var v = un(rnd, [2, 4, 5, 8, 10]), s = e(rnd, 6, 25), t = v * s; d.calc = { k: 'debit', v: v, t: t }; d.img = 'film';
      d.txt = 'Une vidéo pèse ' + t + ' Mo. La connexion apporte ' + v + ' Mo par seconde. Combien de secondes faut-il ?';
      nombres(d, rnd, s, [[t - v, 'On ne soustrait pas : chaque seconde apporte ' + v + ' Mo.'], [t * v, 'Ce serait bien trop long ! Combien de fois ' + v + ' Mo dans ' + t + ' Mo ?'], [s * 2, 'C’est deux fois trop. Combien de fois ' + v + ' dans ' + t + ' ?']], 'Cherche combien de fois ' + v + ' Mo il y a dans ' + t + ' Mo.');
      d.savoir = t + ' ÷ ' + v + ' = ' + s + '. Le débit dit combien de données arrivent chaque seconde.';
    },
    photos: function (d, rnd) {
      var g = e(rnd, 1, 8), p = un(rnd, [2, 4, 5]), n = g * 1000 / p; d.calc = { k: 'photos', g: g, p: p }; d.img = 'photocadre';
      d.txt = 'Il reste ' + g + ' Go, et 1 Go fait 1 000 Mo. Une photo pèse ' + p + ' Mo. Combien de photos peut-on garder ?';
      nombres(d, rnd, n, [[g * 1000, 'Ça, ce sont les Mo qui restent. Une photo en prend ' + p + '.'], [n / 10, 'Il manque un zéro : 1 Go fait 1 000 Mo.'], [g * 1000 * p, 'On partage la place entre les photos : c’est une division.']], 'Change d’abord les Go en Mo, puis divise par ' + p + '.');
      d.savoir = nb(g * 1000) + ' ÷ ' + p + ' = ' + nb(n) + '. Mo veut dire mégaoctet, et Go gigaoctet.';
    },
    paquets: function (d, rnd) {
      var c = un(rnd, [500, 1000, 1500]), q = e(rnd, 3, 9), r = un(rnd, [100, 200, 300, 400]), t = c * q + r; d.calc = { k: 'paquets', c: c, t: t }; d.img = 'paquet';
      d.txt = 'Un message de ' + nb(t) + ' octets voyage en paquets de ' + nb(c) + ' octets au plus. Combien de paquets ?';
      nombres(d, rnd, q + 1, [[q, 'Il reste ' + r + ' octets : ils ont besoin d’un paquet aussi.'], [r, 'Ça, c’est ce qui reste après les paquets pleins.'], [q + 2, 'C’est un paquet de trop.']], 'Compte les paquets pleins, puis regarde s’il reste quelque chose.');
      d.savoir = q + ' paquets pleins, et un dernier pour les ' + r + ' octets qui restent.';
    },
    codes: function (d, rnd) {
      var l = rnd() < 0.35, n = l ? 2 : e(rnd, 2, 5), c = l ? 26 : 10, b = Math.pow(c, n), a = l ? 'Pour chaque première lettre, il y a 26 deuxièmes lettres.' : 'Chaque chiffre de plus multiplie les codes par 10.'; d.calc = { k: 'codes', c: c, n: n }; d.img = 'cadenas';
      d.txt = l ? 'Un code a 2 lettres, de A à Z (26 lettres). Combien de codes différents ?' : 'Un cadenas a ' + n + ' chiffres, de 0 à 9. Combien de codes différents ?';
      nombres(d, rnd, b, [[c * n, 'On ne fait pas ' + c + ' × ' + n + '. ' + a], [b - 1, 'Presque ! N’oublie pas le code ' + (l ? 'AA' : '0000000'.slice(0, n)) + '.'], [b / c, 'Il manque ' + (l ? 'une lettre' : 'un chiffre') + '. ' + a]], a);
      d.savoir = Array(n + 1).join(c + ' × ').slice(0, -3) + ' = ' + nb(b) + '. Plus un code est long, plus il est difficile à deviner.';
    },
    robotcodes: function (d, rnd) {
      var n = un(rnd, [3, 4]), v = un(rnd, [5, 10, 20, 50, 100]), b = Math.pow(10, n), s = b / v; d.calc = { k: 'robotcodes', n: n, v: v }; d.img = 'robot';
      d.txt = 'Un robot essaie ' + v + ' codes par seconde. En combien de secondes essaie-t-il les ' + nb(b) + ' codes à ' + n + ' chiffres ?';
      nombres(d, rnd, s, [[s * 10, 'C’est dix fois trop. Partage les ' + nb(b) + ' codes.'], [b, 'Il en essaie ' + v + ' à chaque seconde, pas un seul.'], [b - v, 'On ne soustrait pas : on partage par groupes de ' + v + '.']], 'Combien de groupes de ' + v + ' codes dans ' + nb(b) + ' ?');
      d.savoir = nb(b) + ' ÷ ' + v + ' = ' + nb(s) + ' secondes. Voilà pourquoi un code court ne suffit pas.';
    },
    points: function (d, rnd) {
      var S = M.melange([['Chats', 'dchat'], ['Foot', 'ballon'], ['Magie', 'etoile'], ['Cuisine', 'crepe'], ['Dinos', 'dino'], ['Espace', 'planete']], rnd).slice(0, 3), l, m, g = 0, t;
      do { l = S.map(function (x) { return { mot: x[0], img: x[1], v: e(rnd, 1, 6), c: e(rnd, 0, 3) }; }); m = Math.max.apply(null, l.map(function (x) { return x.v * 3 + x.c * 5; })); t = Math.max.apply(null, l.map(function (x) { return x.v; })); g++; }
      while (g < 200 && (l.filter(function (x) { return x.v * 3 + x.c * 5 === m; }).length > 1 || l.some(function (x) { return x.v === t && x.v * 3 + x.c * 5 === m; })));
      function dit(x) { return x.mot + ' : ' + x.v + (x.v > 1 ? '\u00a0vues' : '\u00a0vue') + (x.c ? ', ' + x.c + (x.c > 1 ? '\u00a0cœurs' : '\u00a0cœur') : ', aucun\u00a0cœur'); }
      d.calc = { k: 'points', l: l.map(function (x) { return [x.mot, x.v, x.c]; }) }; d.txt = 'La machine compte 3 points par vue et 5 par cœur. Elle montre ce qui a le plus de points. Quoi ?'; d.t = 'choix';
      d.options = l.map(function (x) { var p = x.v * 3 + x.c * 5, o = { mot: dit(x), nom: dit(x), img: x.img }; if (p === m) o.ok = 1; else o.aide = x.mot + ' fait ' + x.v + ' × 3' + (x.c ? ' + ' + x.c + ' × 5' : '') + ', donc ' + p + ' points. Compte les autres.'; return o; });
      d.savoir = 'Elle montre ce qui a ' + m + ' points. Elle compte tes gestes : elle ne sait pas ce qui est bon pour toi.';
    }
  };
  FAIT.calcul = function (d, rnd, vus) {
    // pas deux fois la même sorte dans une mission, quand il y a le choix
    var v = vus.calcul = vus.calcul || [], l = d.quoi.split(' ').filter(function (x) { return v.indexOf(x) < 0; }), k = un(rnd, l.length ? l : d.quoi.split(' ')); v.push(k); CALC[k](d, rnd);
  };
  FAIT.lampes = function (d, rnd, vus) {
    var v = vus.lampes = vus.lampes || [], max = Math.pow(2, d.n) - 1, x; do { x = e(rnd, Math.pow(2, d.n - 1) - 2, max - 1); } while (v.indexOf(x) >= 0 || (x & (x - 1)) === 0); v.push(x);
    d.but = x; d.valeurs = []; for (var k = d.n - 1; k >= 0; k--) d.valeurs.push(Math.pow(2, k)); d.melange = [x];
    d.txt = 'Allume les lampes qu’il faut pour faire ' + x + '. Puis vérifie.'; d.savoir = x + ' s’écrit ' + x.toString(2) + ' : 1 pour allumé, 0 pour éteint. C’est le binaire.';
  };
  var ABC = 'ABCDEFGHIJKLMNOPQRSTUVWXYZ'; M.ABC = ABC;
  FAIT.cesar = function (d, rnd, vus) {
    var L = ici('mots9'), q = M.piocher(L, R[L], 1, rnd, vus, function (x) { return x.length === d.n; })[0], c = e(rnd, d.cle[0], d.cle[1]);
    d.mot9 = q; d.cle9 = c; d.code = undefined; d.lettres = q.split('').map(function (x) { return ABC[(ABC.indexOf(x) + c) % 26]; }); d.melange = [q, c];
    d.txt = 'Chaque lettre a avancé de ' + c + (c > 1 ? ' places' : ' place') + ' dans l’alphabet. Retrouve le mot caché.'; d.savoir = 'C’était « ' + q + ' ». Sans la clé, le message ne veut rien dire : on dit qu’il est chiffré.';
  };
  FAIT.adresse = function (d, rnd, vus) {
    var L = ici('sites'), A = L !== 'sites', q = M.piocher(L, R[L], 1, rnd, vus)[0], n = q.nom, f = un(rnd, A ? ['enter', 'account', 'home'] : ['entrer', 'compte', 'accueil']), s = un(rnd, A ? ['my', 'www', 'help'] : ['mon', 'www', 'aide']);
    var faux = [{ mot: s + '.' + n + '.example.' + un(rnd, A ? ['hello', 'gift', 'quick'] : ['bonjour', 'cadeau', 'vite']) + '.test/' + f, aide: 'Le vrai nom est juste avant le premier « / ». Ici, la fin est « .test ».' },
      { mot: s + '.' + q.sosie + '.example/' + f, aide: 'Regarde lettre par lettre : une lettre a été changée.' },
      { mot: s + '.' + n + '-' + un(rnd, A ? ['gift', 'free', 'winner'] : ['cadeau', 'gratuit', 'gagnant']) + '.example/' + f, aide: 'Un mot a été ajouté au nom : c’est un autre site.' }];
    d.t = 'choix'; d.genre = 'adresse'; d.img = 'loupe'; d.adresse = n; d.txt = 'Le vrai site ' + q.de + ' est « ' + n + '.example ». Quelle adresse y mène ?';
    d.options = M.melange([{ mot: s + '.' + n + '.example/' + f, ok: 1 }].concat(faux), rnd); d.savoir = 'On lit le nom juste avant le premier « / ». Ce qui est écrit devant ou après peut tromper.';
  };

  /* ═════════ LES RÉSERVES ═════════ */
  R.mots9 = ['LUNE', 'CHAT', 'PONT', 'ZEBU', 'KIWI', 'VELO', 'RADIO', 'TIGRE', 'PIANO', 'NEIGE', 'FUSEE', 'AVION', 'RENARD', 'JARDIN', 'BATEAU', 'CITRON', 'ORAGES', 'VIOLON'];
  R.mots9En = ['MOON', 'FROG', 'BIKE', 'LION', 'KIWI', 'DUCK', 'RADIO', 'TIGER', 'PIANO', 'CLOUD', 'TRAIN', 'PLANE', 'RABBIT', 'GARDEN', 'ROCKET', 'VIOLIN', 'CASTLE', 'PARROT'];
  R.sites = [
    { nom: 'biblio-lune', sosie: 'bib1io-lune', de: 'de la bibliothèque' }, { nom: 'ecole-tilleul', sosie: 'ecole-til1eul', de: 'de l’école' }, { nom: 'piscine-soleil', sosie: 'piscine-s0leil', de: 'de la piscine' },
    { nom: 'musee-colibri', sosie: 'musee-col1bri', de: 'du musée' }, { nom: 'jeux-boreal', sosie: 'jeux-b0real', de: 'du jeu' }
  ];
  R.sitesEn = [
    { nom: 'moon-library', sosie: 'moon-1ibrary', de: 'de la bibliothèque' }, { nom: 'limetree-school', sosie: 'limetree-sch0ol', de: 'de l’école' }, { nom: 'sunny-pool', sosie: 'sunny-po0l', de: 'de la piscine' },
    { nom: 'robin-museum', sosie: 'r0bin-museum', de: 'du musée' }, { nom: 'northern-games', sosie: 'n0rthern-games', de: 'du jeu' }
  ];
  R.chiffrer = [
    { img: 'cadenas', txt: 'À quoi sert le petit cadenas près de l’adresse d’un site ?', ok: 'Le message voyage chiffré, mais le site peut mentir', non: [['Il prouve que le site est honnête', 'Un site piégé peut aussi avoir un cadenas. Il protège seulement le voyage.'], ['Il interdit de copier la page', 'Rien à voir avec la copie : il parle du voyage du message.']] },
    { img: 'cle', txt: 'Pourquoi le code de César n’est-il plus sûr aujourd’hui ?', ok: 'Il n’y a que 25 clés à essayer', non: [['Parce que l’alphabet a changé', 'L’alphabet est le même. Compte plutôt les clés possibles.'], ['Parce que César est mort', 'Un bon code marche même sans son inventeur. Compte les clés possibles.']] },
    { img: 'enveloppe', txt: 'Un message est « chiffré de bout en bout ». Qui peut le lire ?', ok: 'Seulement les gens de la conversation', non: [['Tout le réseau', 'C’est le contraire : les relais ne voient que des signes mélangés.'], ['L’entreprise qui transporte', 'Elle le transporte sans avoir la clé.']] },
    { img: 'cle', txt: 'Où ne faut-il surtout pas écrire la clé d’un message secret ?', ok: 'Dans le même message', non: [['Dans un carnet rangé chez soi', 'Celui qui prend le message n’a pas ton carnet. C’est plutôt sûr.'], ['Dans sa mémoire', 'C’est la meilleure cachette, si on n’oublie pas !']] }
  ];
  R.pieges9 = [
    { titre: 'Un message signé « Livraison Colibri »', qui: 'paquet', s: [['Bonjour, votre colis est en route.'], ['Payez 1 euro avant ce soir, ou il est détruit.', 1, 'Une petite somme et une menace : on veut te presser.'], ['Suivez ce lien : colibri.example.vite.test', 1, 'Le vrai nom est à la fin : « vite.test ». Ce n’est pas le livreur.'], ['Notre équipe livre du lundi au samedi.'], ['Entrez le code reçu par la banque.', 1, 'Ce code sert à payer. Personne n’a le droit de le demander.']], non: 'Cette phrase peut se trouver dans un vrai message. Cherche ce qui presse ou ce qui demande.' },
    { titre: 'Un « ami » écrit d’un nouveau compte', qui: 'smartphone', s: [['Coucou, ça va ?'], ['J’ai changé de numéro, efface l’ancien.', 1, 'On t’empêche de vérifier avec le vrai numéro.'], ['Tu as fini le devoir de maths ?'], ['Envoie-moi le code que tu vas recevoir.', 1, 'Avec ce code, on vole ton compte.'], ['Ne m’appelle pas, je suis occupé.', 1, 'Un appel montrerait que ce n’est pas ton ami.']], non: 'Un vrai ami pourrait écrire cela. Cherche ce qui empêche de vérifier.' },
    { titre: 'Une annonce dans un jeu en ligne', qui: 'console', s: [['La mise à jour ajoute une île.'], ['Le créateur du jeu te parle en privé !', 1, 'Un créateur ne contacte pas les joueurs un par un.'], ['Installe ce fichier pour tricher.', 1, 'Un fichier inconnu peut voler ce qu’il y a sur la machine.'], ['Le jeu sera plus rapide.'], ['Coupe la protection avant.', 1, 'Couper la protection, c’est ouvrir la porte au piège.']], non: 'C’est une information normale sur le jeu. Cherche ce qu’on te pousse à faire.' }
  ];
  R.proteger = [
    { img: 'smartphone', txt: 'Un site envoie un code sur le téléphone en plus du mot de passe. Pourquoi ?', ok: 'Un voleur devrait avoir aussi le téléphone', non: [['Pour avoir plus de publicité', 'Ce n’est pas une publicité : c’est une seconde serrure.'], ['Pour remplacer le mot de passe', 'Les deux servent ensemble, comme deux serrures.']] },
    { img: 'cle', txt: 'Un site s’est fait voler ses mots de passe. Que fait la famille ?', ok: 'Elle change ce mot de passe partout où il servait', non: [['Rien, c’est le problème du site', 'Le voleur va essayer la même clé sur d’autres sites.'], ['Elle éteint l’ordinateur', 'Le mot de passe est déjà volé, même ordinateur éteint.']] },
    { img: 'carnet', txt: 'Pourquoi faut-il un mot de passe différent pour chaque compte ?', ok: 'Une clé volée n’ouvre qu’une seule porte', non: [['C’est plus joli', 'Le but est la sécurité. Imagine une clé qui ouvre toutes les portes…'], ['Les sites l’interdisent autrement', 'Les sites ne le savent pas. C’est à toi d’y penser.']] },
    { img: 'cadenas', txt: 'À quoi sert une mise à jour de la tablette ?', ok: 'Souvent, à réparer des failles de sécurité', non: [['Seulement à changer les couleurs', 'Le plus important ne se voit pas : on répare des failles.'], ['À effacer tes photos', 'Une mise à jour garde les photos.']] }
  ];
  R.algo = [
    { img: 'film', txt: 'Une vidéo finit, une autre part toute seule. Pour quoi faire ?', ok: 'Pour que je reste plus longtemps', non: [['Pour reposer mes yeux', 'C’est le contraire : sans arrêt, les yeux se fatiguent.'], ['Parce que la vidéo est vraie', 'La machine ne vérifie pas si c’est vrai.']] },
    { img: 'ordinateur', txt: 'La machine te montre toujours les mêmes idées. Que faire pour en sortir ?', ok: 'Chercher soi-même d’autres sujets et d’autres avis', non: [['Cliquer encore sur les mêmes', 'Chaque clic lui dit d’en montrer encore plus.'], ['Croire que tout le monde pense pareil', 'Tu vois un tri fait pour toi, pas tout le monde.']] },
    { img: 'pouce', txt: 'Une vidéo a un million de vues. Qu’est-ce que cela prouve ?', ok: 'Que beaucoup l’ont vue, pas qu’elle est vraie', non: [['Qu’elle dit la vérité', 'Une erreur peut être très regardée. On vérifie quand même.'], ['Que des experts l’ont relue', 'Les vues ne disent pas qui a relu.']] },
    { img: 'robot', txt: 'Qu’est-ce qu’un algorithme ?', ok: 'Une suite d’étapes précises, comme une recette', non: [['Une machine qui pense comme nous', 'Il suit des étapes. Il ne comprend pas comme toi.'], ['Un virus', 'Un virus est un programme nuisible. Un algorithme peut servir à tout.']] }
  ];
  R.influence = [
    { titre: 'Une vidéo de Naya, qui teste des jeux', qui: 'zoe', s: [['Le jeu dure environ vingt minutes.'], ['Les règles sont longues à lire.'], ['Le lien sous la vidéo me rapporte de l’argent si vous achetez.', 1, 'Naya gagne de l’argent à chaque achat : elle a intérêt à dire du bien.'], ['On y joue à quatre.']], non: 'Ici, Naya décrit le jeu. Cherche où elle gagne quelque chose.' },
    { titre: 'Une vidéo de Joris, passionné de vélo', qui: 'papa', s: [['Je règle la selle à la bonne hauteur.'], ['Ce week-end de rêve m’est offert par les vélos Vroumi.', 1, 'Un voyage offert, c’est une façon d’être payé. C’est de la publicité.'], ['La descente était difficile.'], ['Pensez à vérifier vos freins.']], non: 'Ici, Joris parle de vélo. Cherche ce qu’une marque lui donne.' },
    { titre: 'Une vidéo de Lili, qui dessine', qui: 'lou', s: [['Je commence par un cercle léger.'], ['J’efface ensuite les traits.'], ['Voici mes propres carnets, en vente dans ma boutique !', 1, 'Lili vend ses carnets : elle fait sa propre publicité.'], ['Et on ajoute les couleurs.']], non: 'Ici, Lili explique son dessin. Cherche ce qui est à vendre.' }
  ];
  R.traces = [
    { img: 'loupe', bac: 'trace', mot: 'Chercher un mot dans un moteur de recherche', aide: 'Le moteur peut noter la recherche et l’heure.' },
    { img: 'pouce', bac: 'trace', mot: 'Mettre un cœur sous une vidéo', aide: 'Le site garde la liste de ce que tu aimes.' },
    { img: 'photocadre', bac: 'trace', mot: 'Envoyer une photo dans un groupe', aide: 'Chacun peut l’enregistrer, même si tu l’effaces ensuite.' },
    { img: 'smartphone', bac: 'trace', mot: 'Laisser une appli voir où je suis', aide: 'L’appli peut noter tous les endroits où tu passes.' },
    { img: 'biscuit', bac: 'trace', mot: 'Accepter les cookies d’un site', aide: 'Un cookie est un petit fichier qui aide un site à te reconnaître.' },
    { img: 'livre', bac: 'sans', mot: 'Lire un livre en papier', aide: 'Un livre en papier ne note rien de ce que tu lis.' },
    { img: 'carnet', bac: 'sans', mot: 'Écrire dans un carnet, chez soi', aide: 'Le carnet n’est relié à aucun réseau.' },
    { img: 'puzzle', bac: 'sans', mot: 'Faire un puzzle sur la table', aide: 'La table n’envoie rien à personne.' },
    { img: 'radio', bac: 'sans', mot: 'Écouter un vieux poste de radio à antenne', aide: 'Ce poste reçoit seulement. Il n’envoie rien.' },
    { img: 'oeil', bac: 'sans', mot: 'Discuter dans la cour, sans téléphone', aide: 'Des paroles dans la cour ne sont pas enregistrées.' }
  ];
  R.bavards9 = [
    { titre: 'Malo prépare un message pour toute l’école', qui: 'sam', s: [['Super sortie au musée !'], ['Voici Inès qui pleurait dans le bus, haha.', 1, 'On ne publie pas l’image de quelqu’un sans son accord, et jamais pour se moquer.'], ['Le squelette était immense.'], ['Je vous donne le numéro de la guide.', 1, 'Ce numéro n’est pas à toi : c’est à elle de le donner.']], non: 'Cette phrase ne gêne personne. Cherche ce qui appartient à quelqu’un d’autre.' },
    { titre: 'Sofia publie avant les vacances', qui: 'zoe', s: [['Vive l’été !'], ['La maison sera vide du 3 au 20.', 1, 'Un voleur saurait quand venir. On raconte ses vacances après.'], ['J’ai pris trois romans.'], ['Regardez la photo de mon billet de train.', 1, 'Sur un billet, il y a un nom et un numéro de dossier.']], non: 'Cette phrase ne dit rien de secret. Cherche ce qui aiderait un voleur.' },
    { titre: 'Adam partage une capture d’écran', qui: 'tim', s: [['J’ai enfin battu le niveau 9 !'], ['En haut, on voit mon adresse de courriel.', 1, 'Une capture montre parfois plus que prévu. On coupe ce qui dépasse.'], ['La musique est géniale.'], ['Je colle ici ce que Tom m’a dit en secret.', 1, 'Un secret confié en privé ne se publie pas.']], non: 'Cette phrase parle seulement du jeu. Cherche ce qui est privé.' }
  ];
  R.image = [
    { img: 'photocadre', txt: 'Tu veux publier une photo où l’on reconnaît une amie. Que faut-il ?', ok: 'Son accord et celui de ses parents', non: [['Rien, c’est ma photo', 'C’est ta photo, mais c’est son visage. Elle a son mot à dire.'], ['Juste qu’elle soit jolie', 'Même jolie, la photo montre quelqu’un. On demande.']] },
    { img: 'photo', txt: 'Un site montre une photo de toi que tu veux faire enlever. Est-ce possible ?', ok: 'Oui, on peut demander qu’elle soit retirée', non: [['Non, c’est trop tard', 'La loi permet de le demander. Un adulte peut t’aider.'], ['Oui, en insultant le site', 'On écrit poliment, avec un adulte, et on garde une copie.']] },
    { img: 'pinceau', txt: 'Tu trouves un beau dessin en ligne pour ton exposé. Que fais-tu ?', ok: 'Je vérifie qu’on peut l’utiliser et je cite l’auteur', non: [['Je dis que je l’ai fait', 'Quelqu’un a travaillé pour ce dessin. On dit qui.'], ['En ligne, tout est à tout le monde', 'Un dessin en ligne a toujours un auteur, et des droits.']] },
    { img: 'corbeille', txt: 'Tu effaces un message envoyé hier à un groupe. Qu’est-ce qui est sûr ?', ok: 'Quelqu’un a pu en garder une copie', non: [['Plus personne ne peut le voir', 'Une capture d’écran suffit pour le garder.'], ['Personne ne l’avait lu', 'En un jour, le groupe a pu le lire. On ne peut pas le savoir.']] }
  ];
  R.infos9 = [
    { info: 'Cette plante guérit toutes les maladies.', img: 'fleur', qui: 'Une médecin de l’hôpital', quand: 'Cette semaine', ailleurs: 'Trois sites, qui recopient le même message', faible: 'ailleurs', dit: 'Trois copies ne font qu’une seule source. Pour une nouvelle pareille, il faut d’autres médecins.' },
    { info: 'Un nouvel oiseau vit dans le parc.', img: 'chouette', qui: 'Un ornithologue du musée', quand: 'Hier', ailleurs: 'Dix comptes, qui recopient une seule photo', faible: 'ailleurs', dit: 'Dix comptes recopient une seule photo. Il faudrait une deuxième observation.' },
    { info: 'Les écrans rendent les yeux bleus.', img: 'oeil', qui: 'Un compte sans nom, avec un joli logo', quand: 'Ce matin', ailleurs: 'Oui, dans un journal qui le cite', faible: 'qui', dit: 'Un logo n’est pas un nom. On ne sait pas qui parle, et le journal ne fait que le citer.' },
    { info: 'Le jus Zipi rend plus intelligent.', img: 'glace', qui: 'Une étude payée par la marque qui vend ce jus', quand: 'Ce mois-ci', ailleurs: 'Oui, dans deux magazines', faible: 'qui', dit: 'La marque a payé l’étude. Il faut une étude faite par quelqu’un d’autre.' },
    { info: 'Pluton est la neuvième planète.', img: 'planete', qui: 'Une astronome', quand: 'Il y a trente ans', ailleurs: 'Oui, dans les livres de cette époque', faible: 'quand', dit: 'C’était dit ainsi autrefois. En 2006, Pluton est devenue une planète naine.' },
    { info: 'Une tempête arrive sur la côte !', img: 'orage', qui: 'La météo du pays', quand: 'Une vidéo de l’hiver dernier', ailleurs: 'Oui, dans deux journaux de l’époque', faible: 'quand', dit: 'La vidéo est vraie, mais ancienne. On l’a ressortie pour faire peur.' },
    { info: 'La lune s’éloigne un peu chaque année.', img: 'lune', qui: 'Une chercheuse en astronomie', quand: 'Cette année', ailleurs: 'Oui, mesuré par deux observatoires', faible: 'rien', dit: 'C’est vrai : près de 4 centimètres par an. Deux mesures séparées sont d’accord.' },
    { info: 'Les baleines à bosse chantent.', img: 'baleine', qui: 'Un laboratoire de biologie marine', quand: 'Cette année', ailleurs: 'Oui, enregistré par plusieurs équipes', faible: 'rien', dit: 'Des équipes différentes ont enregistré ces chants. L’information est solide.' }
  ];
  R.robot9 = [
    { img: 'planete', dit: 'Vénus est plus chaude que Mercure. J’en suis sûr !', preuve: 'Le livre dit : « Mercure, 430 degrés le jour. Vénus, environ 465 degrés. »', vrai: true, pourquoi: 'C’est juste, et surprenant : l’air épais de Vénus garde la chaleur.' },
    { img: 'velo', dit: 'À 15 km/h, on fait 60 km en 3 heures. J’en suis sûr !', preuve: 'Fais le calcul : 15 × 3.', vrai: false, pourquoi: '15 × 3 = 45. Une machine à phrases peut se tromper même dans un calcul simple.' },
    { img: 'livre', dit: 'Ce roman est de 1862. Son auteur est né en 1870. C’est sûr !', preuve: 'Compare les deux dates.', vrai: false, pourquoi: 'Il aurait écrit avant de naître ! Une réponse bien tournée peut être impossible.' },
    { img: 'carnet', dit: 'Le mot « anticonstitutionnellement » a 25 lettres. J’en suis sûr !', preuve: 'Compte : anti (4), constitution (12), nelle (5), ment (4).', vrai: true, pourquoi: '4 + 12 + 5 + 4 = 25. Cette fois, elle a raison, et tu l’as prouvé.' },
    { img: 'neige', dit: 'L’eau qui gèle prend moins de place. J’en suis sûr !', preuve: 'Le livre dit : « Une bouteille pleine d’eau peut éclater au congélateur. »', vrai: false, pourquoi: 'En gelant, l’eau prend plus de place : c’est elle qui casse la bouteille.' },
    { img: 'calendrier', dit: 'L’an 2100 aura un 29 février. J’en suis sûr !', preuve: 'La règle : une année en 00 n’est bissextile que si elle se divise par 400.', vrai: false, pourquoi: '2100 ne se divise pas par 400. La machine a oublié l’exception.' }
  ];
  R.ia = [
    { img: 'robot', txt: 'Comment une IA qui écrit choisit-elle ses mots ?', ok: 'Elle prédit la suite la plus probable', non: [['Elle demande à un professeur', 'Personne ne lui souffle. Elle imite des textes déjà lus.'], ['Elle sait toujours si c’est vrai', 'Probable ne veut pas dire vrai.']] },
    { img: 'robot', txt: 'Une IA te donne le titre d’un livre pour ton exposé. Que fais-tu ?', ok: 'Je vérifie que ce livre existe', non: [['Je le cite tout de suite', 'Une IA peut inventer un titre qui a l’air vrai.'], ['Je lui demande si elle est sûre', 'Elle peut dire « oui » et se tromper encore.']] },
    { img: 'smartphone', txt: 'Que peut-on écrire à une IA sans danger ?', ok: 'Une question sur les volcans', non: [['L’adresse et l’école d’un copain', 'Ce que tu écris peut être gardé. Pas de renseignements privés.'], ['Le mot de passe de la maison', 'Une clé ne se donne à personne, même à une machine.']] },
    { img: 'photocadre', txt: 'Une IA a vu surtout des photos de chats roux. Que va-t-elle mal reconnaître ?', ok: 'Les chats noirs', non: [['Les chats roux', 'C’est ce qu’elle a le plus vu : elle les connaît bien.'], ['Rien du tout', 'Une IA se trompe plus sur ce qu’elle a peu vu.']] }
  ];
  R.groupe = [
    { img: 'bulle', txt: 'Dans un groupe, tout le monde se moque de Noé. Qu’est-ce qui l’aide vraiment ?', ok: 'Lui écrire en privé et prévenir un adulte', non: [['Mettre un petit rire, comme les autres', 'Même un petit rire ajoute du poids sur Noé.'], ['Quitter le groupe sans rien dire', 'Tu ne vois plus les moqueries, mais Noé, si.']] },
    { img: 'telephone', txt: 'En France, quel numéro aide gratuitement contre le harcèlement en ligne ?', ok: 'Le 3018', non: [['Le 18', 'Le 18, ce sont les pompiers, pour un danger immédiat.'], ['Le 3000', 'Ce n’est pas celui-là. Il commence bien par 30.']] },
    { img: 'mtape', txt: 'Tu as écrit une phrase blessante sous le coup de la colère. Que fais-tu ?', ok: 'Je l’efface, et je présente mes excuses', non: [['J’attends que ça passe', 'Pour l’autre, ça ne passe pas tout seul.'], ['Je dis que c’était une blague', 'Si l’autre est blessé, ce n’est pas une blague.']] },
    { img: 'bulle', txt: 'On t’ajoute à un groupe créé pour exclure une élève. Que fais-tu ?', ok: 'Je refuse et j’en parle à un adulte', non: [['Je reste, juste pour lire', 'Rester, c’est faire nombre. Le groupe se croit approuvé.'], ['J’invite d’autres personnes', 'Plus le groupe grossit, plus elle est seule.']] }
  ];
  R.reagir9 = [
    { img: 'photo', bac: 'aide', mot: 'Garder une capture des messages', aide: 'La capture servira de preuve à l’adulte qui t’aide.' },
    { img: 'maman', bac: 'aide', mot: 'En parler à un adulte de confiance', aide: 'Un adulte peut agir auprès de l’école et du site.' },
    { img: 'mcoeur', bac: 'aide', mot: 'Écrire un mot gentil à la personne visée', aide: 'Se savoir soutenu change tout.' },
    { img: 'cadenas', bac: 'aide', mot: 'Signaler le message au site', aide: 'Le site doit examiner les messages signalés.' },
    { img: 'megaphone', bac: 'pire', mot: 'Partager la moquerie pour la dénoncer', aide: 'Même pour la dénoncer, tu la montres à plus de monde.' },
    { img: 'mtape', bac: 'pire', mot: 'Insulter celui qui a commencé', aide: 'La dispute grossit, et ta réponse peut se retourner contre toi.' },
    { img: 'oeil', bac: 'pire', mot: 'Regarder sans rien dire à personne', aide: 'Le silence laisse croire que tout le monde est d’accord.' },
    { img: 'cle', bac: 'pire', mot: 'Entrer dans le compte du moqueur', aide: 'Entrer dans le compte d’un autre est interdit, même par vengeance.' }
  ];
  M.ORDRES.groupe = [{ img: 'main', mot: 'Je ne partage pas la moquerie', indice: 'D’abord, on arrête la chaîne : le message ne va pas plus loin.' }, { img: 'photo', mot: 'Je fais une capture pour garder la preuve', indice: 'Le message peut disparaître. Que garder avant d’en parler ?' }, { img: 'maman', mot: 'Je montre la capture à un adulte', indice: 'La preuve est gardée. À qui la montrer ?' }, { img: 'telephone', mot: 'Avec l’adulte, on signale ou on appelle le 3018', indice: 'L’adulte est au courant. Que faites-vous ensemble ?' }];

  /* ═════════ LES MISSIONS ═════════ */
  var BAC = { trace: [{ id: 'trace', img: 'loupe', mot: 'Laisse une trace' }, { id: 'sans', img: 'soleil', mot: 'Pas de trace' }], reagir: [{ id: 'aide', img: 'coeur', mot: 'Ça aide' }, { id: 'pire', img: 'orage', mot: 'Ça empire' }] };
  function choix(quoi, savoir) { return { t: 'choix', quoi: quoi, txt: '', savoir: savoir }; }
  function calcul(quoi) { return { t: 'calcul', quoi: quoi, txt: '', savoir: '' }; }
  M.MISSIONS[9] = [
    { id: 'binaire', nom: 'Zéro et un', ico: 'lampe', teinte: '#ffca4f', retenir: 'Une machine écrit tout avec des 0 et des 1 : les nombres, les lettres, les images.',
      parents: { mot: 'Chaque place vaut le double de la suivante : 1, 2, 4, 8, 16. C’est le même principe que nos unités, dizaines et centaines, mais avec deux chiffres seulement.', question: 'Jusqu’à combien peut-on compter sur les doigts d’une main, en binaire ?' },
      manches: [{ t: 'lampes', n: 4, txt: '', savoir: '' }, { t: 'lampes', n: 5, txt: '', savoir: '' }, calcul('binaire')] },
    { id: 'code', nom: 'Le message chiffré', ico: 'cle', teinte: '#9d8df1', retenir: 'Chiffrer, c’est mélanger un message pour que seul celui qui a la clé puisse le lire.',
      parents: { mot: 'Le code de César décale chaque lettre. Les messageries utilisent des codes bien plus forts, mais l’idée reste la même : sans la clé, rien n’est lisible.', question: 'Si nous inventions un code secret pour la famille, quelle serait la clé ?' },
      manches: [{ t: 'cesar', n: 4, cle: [1, 3], txt: '', savoir: '' }, { t: 'cesar', n: 5, cle: [2, 5], txt: '', savoir: '' }, choix('chiffrer', 'Un bon chiffrement a tant de clés qu’on ne peut pas toutes les essayer.')] },
    { id: 'adresse', nom: 'La vraie adresse', ico: 'loupe', teinte: '#4fb0e8', retenir: 'Le vrai nom d’un site est juste avant le premier « / ». Le reste peut tromper.',
      parents: { mot: 'C’est la technique la plus utilisée pour voler des comptes. En cas de doute, on ne suit pas le lien : on tape soi-même l’adresse connue.', question: 'Regardons ensemble l’adresse d’un site que nous aimons : où est son vrai nom ?' },
      manches: [{ t: 'adresse', txt: '', savoir: '' }, { t: 'adresse', txt: '', savoir: '' }, { t: 'texte', quoi: 'pieges9', mode: 'piege', txt: 'Ce message est un piège bien fait. Touche les trois phrases qui le trahissent.', savoir: 'On vérifie par un autre chemin : on appelle, ou on demande à un adulte.' }] },
    { id: 'debit', nom: 'Le poids des données', ico: 'paquet', teinte: '#ff8a65', retenir: 'Tout a un poids en octets. Le débit dit combien il en passe chaque seconde.',
      parents: { mot: 'Kilo, méga, giga : on multiplie par mille à chaque fois. Une vidéo pèse bien plus qu’une photo, et une photo bien plus qu’un texte.', question: 'Qu’est-ce qui prend le plus de place dans notre téléphone ?' },
      manches: [calcul('debit photos paquets'), calcul('debit photos paquets'), calcul('debit photos paquets')] },
    { id: 'serrures', nom: 'La force d’un code', ico: 'cadenas', teinte: '#5f8ee8', retenir: 'Chaque signe de plus multiplie les codes possibles. Long vaut mieux que compliqué.',
      parents: { mot: 'Un robot essaie des milliers de codes par seconde. La longueur, un code différent par compte et une double vérification sont les trois meilleures protections.', question: 'Quels comptes de la famille mériteraient une double vérification ?' },
      manches: [calcul('codes'), calcul('robotcodes'), choix('proteger', 'Deux serrures valent mieux qu’une, et chaque porte a sa clé.')] },
    { id: 'algo', nom: 'La machine qui propose', ico: 'film', teinte: '#f2789f', retenir: 'Un algorithme me montre ce qui me retient, pas forcément ce qui est vrai ou bon pour moi.',
      parents: { mot: 'Les recommandations suivent les vues, les cœurs et le temps passé. Choisir ce qu’on regarde avant d’ouvrir l’appli rend la main à l’enfant.', question: 'Et si nous choisissions la prochaine vidéo avant d’allumer l’écran ?' },
      manches: [calcul('points'), choix('algo', 'C’est à moi de choisir, pas à la machine.'), { t: 'texte', quoi: 'influence', mode: 'pub', txt: 'Qu’est-ce que cette personne y gagne ? Touche la phrase qui le montre.', savoir: 'On peut aimer une vidéo et savoir que quelqu’un a payé pour elle.' }] },
    { id: 'traces', nom: 'Les traces', ico: 'biscuit', teinte: '#ffa24a', retenir: 'En ligne, presque tout laisse une trace. Je réfléchis avant de publier, pour moi et pour les autres.',
      parents: { mot: 'En Europe, chacun peut demander à un site quelles données il garde, et les faire effacer. Pour une photo, on demande l’accord de la personne et de ses parents.', question: 'Quelles photos de moi aimerais-tu que je te demande avant de les envoyer ?' },
      manches: [{ t: 'tri', quoi: 'traces', bacs: BAC.trace, n: 6, txt: 'Est-ce que ce geste laisse une trace sur un réseau ?', savoir: 'Chercher, aimer, envoyer : tout peut être noté. Le savoir aide à choisir.' }, { t: 'texte', quoi: 'bavards9', mode: 'cacher', txt: 'Ce message va être publié. Touche les deux phrases à enlever.', savoir: 'On protège ses secrets, et aussi ceux des autres.' }, choix('image', 'Une image, un dessin, un message : derrière, il y a toujours quelqu’un.')] },
    { id: 'source', nom: 'Remonter à la source', ico: 'carnet', teinte: '#8ccf6b', retenir: 'Dix copies ne font qu’une source. Je cherche qui l’a dit en premier, et pourquoi.',
      parents: { mot: 'Les fausses nouvelles bien faites ont un expert, une date, un logo. Il faut alors regarder qui paie, et si les autres sources ont vraiment vérifié.', question: 'Quelle nouvelle nous a trompés un jour ? Comment l’avons-nous su ?' },
      manches: [{ t: 'enquete', quoi: 'infos9', txt: 'Une enquête difficile. Ouvre les trois indices : lequel cloche ?', savoir: '' }, { t: 'enquete', quoi: 'infos9', txt: 'Encore une. Lis chaque mot des indices.', savoir: '' }, { t: 'enquete', quoi: 'infos9', txt: 'La dernière. Et si tout allait bien ?', savoir: '' }] },
    { id: 'ia', nom: 'Parler à une IA', ico: 'robot', teinte: '#4fc3c7', retenir: 'Une IA écrit des phrases probables. Je vérifie, et je ne lui confie rien de privé.',
      parents: { mot: 'Une IA peut inventer un livre, une date ou un calcul, sur un ton très sûr. Elle est utile pour chercher des idées, si l’on vérifie ensuite ailleurs.', question: 'Quand est-ce qu’une IA nous aide, et quand vaut-il mieux chercher seul ?' },
      manches: [{ t: 'robot', quoi: 'robot9', txt: 'La machine a-t-elle raison ? Sers-toi de la preuve.', savoir: '' }, { t: 'robot', quoi: 'robot9', txt: 'Elle est toujours aussi sûre. Et toi ?', savoir: '' }, choix('ia', 'Une IA est un outil. C’est toi qui réfléchis.')] },
    { id: 'groupe', nom: 'Le témoin', ico: 'bulle', teinte: '#6cc49a', retenir: 'Un témoin peut tout changer : je ne partage pas, je garde la preuve, j’en parle.',
      parents: { mot: 'Le harcèlement continue souvent parce que les témoins se taisent. En France, le 3018 conseille gratuitement les jeunes et les familles.', question: 'Qu’aimerais-tu qu’un ami fasse pour toi, si on se moquait de toi dans un groupe ?' },
      manches: [{ t: 'ordre', quoi: 'groupe', txt: 'Tu vois une moquerie dans un groupe. Remets les gestes dans l’ordre.', savoir: 'Arrêter, garder, montrer, signaler : quatre gestes qui protègent.' }, { t: 'tri', quoi: 'reagir9', bacs: BAC.reagir, n: 6, txt: 'Tu es témoin. Est-ce que ce geste aide, ou empire ?', savoir: 'Aider ne demande pas d’être fort. Il suffit de ne pas rester seul.' }, choix('groupe', 'Un message de soutien et un adulte prévenu : voilà ce qui aide.')] },
    { id: 'expert', nom: 'La mission d’expert', ico: 'chouette', teinte: '#ffb14a', retenir: 'Je sais comment les machines comptent, cachent et proposent. C’est moi qui décide.',
      parents: { mot: 'Cette mission reprend toute la série. Demandez à votre enfant de vous apprendre une chose que vous ne saviez pas : il y en a sûrement une.', question: 'Quelle règle de cette série les adultes de la maison oublient-ils le plus ?' },
      manches: [{ t: 'cesar', n: 6, cle: [3, 7], txt: '', savoir: '' }, { t: 'lampes', n: 5, txt: '', savoir: '' }, { t: 'adresse', txt: '', savoir: '' }, calcul('codes debit paquets'), { t: 'enquete', quoi: 'infos9', txt: 'Une dernière nouvelle à vérifier. Quel indice cloche ?', savoir: '' }] }
  ];
  M.typer();
  if (typeof module !== 'undefined' && module.exports) module.exports = M;
})();
