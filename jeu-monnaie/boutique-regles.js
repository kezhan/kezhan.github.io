/* « La petite boutique » : les règles et les textes, sans rien d'affiché. Tout l'argent est en centimes.
 * Une journée : on achète des citrons (un citron, un verre), on choisit un prix, les clients passent. Chacun a sa limite, le prix le plus haut qu'il accepte :
 * les mêmes clients reviennent chaque jour, dans le même ordre. Deux journées se comparent donc vraiment, une seule chose a changé.
 * verifier-boutique.js refait tous ces comptes autrement. Les sources des histoires : outils-jeux/sources.md. */
(function (racine) {
  'use strict';
  // citron : le prix d'un citron ; frais : sucre et gobelets de la journée ; limites : jusqu'où va chaque client ; billets : avec quoi un client paie quand il n'a pas l'appoint ; main : ventes faites à la main
  var NIVEAUX = [null,
    { citron: 100, frais: 0, prix: [100, 200, 300, 400, 500], limites: [200, 300, 100, 200, 300, 200], max: 6, lot: 0, pieces: [100, 200], billets: [200, 500, 1000], main: 6, prixSur: 200, citronsSur: 6 },
    { citron: 100, frais: 200, prix: [100, 200, 300, 400, 500], limites: [200, 300, 100, 200, 400, 200, 300, 100, 200, 300], max: 10, lot: 5, pieces: [100, 200, 500], billets: [500, 1000, 2000], main: 4, prixSur: 200, citronsSur: 10 },
    { citron: 60, frais: 300, prix: [50, 80, 100, 120, 150, 200, 250, 300], limites: [150, 200, 120, 150, 50, 250, 150, 100, 200, 120, 150, 80, 150, 200, 120, 100, 250, 150, 120, 200], max: 20, lot: 5, pieces: [10, 20, 50, 100, 200, 500], billets: [200, 500, 1000], main: 4, prixSur: 150, citronsSur: 20 }];
  function sort(niv, citrons) { var N = NIVEAUX[niv]; return citrons * N.citron + N.frais; }
  function journee(niv, citrons, prix) {
    var N = NIVEAUX[niv], stock = citrons, l, j = { niv: niv, citrons: citrons, prix: prix, verres: 0, chers: 0, sans: 0, clients: [] };
    N.limites.forEach(function (lim) { if (prix > lim) { j.chers++; l = 'cher'; } else if (!stock) { j.sans++; l = 'vide'; } else { stock--; j.verres++; l = 'achete'; } j.clients.push(l); });
    j.perdus = stock; j.entre = j.verres * prix; j.sort = sort(niv, citrons); j.reste = j.entre - j.sort; return j;
  }
  // la vente numéro k (0, 1, 2…) : une fois sur deux le client a l'appoint, une fois sur deux il faut rendre la monnaie
  function paiement(niv, prix, k) {
    var B = NIVEAUX[niv].billets.filter(function (b) { return b > prix; }); if (k % 2 === 0) return prix;
    return B[Math.min(B.length - 1, niv === 1 ? 0 : (k >> 1) % 2)];
  }
  function eu(c) { var s = c < 0 ? '−' : '', a = Math.abs(c), r = a % 100; return s + Math.floor(a / 100) + (r ? ',' + (r < 10 ? '0' : '') + r : '') + '\u00a0€'; }
  function rond(c) { return Math.round(c / 100) * 100; }

  /* ---------- calculer malin : { q, r (centimes, ou nombre si « nu »), ruse: [le chemin court, pas à pas], choix (sinon le pavé), deux: [deux façons] } ---------- */
  function alea(a, b) { return a + Math.floor(Math.random() * (b - a + 1)); }
  function un(l) { return l[alea(0, l.length - 1)]; }
  function melange(l) { l = l.slice(); for (var i = l.length - 1; i > 0; i--) { var j = alea(0, i), t = l[i]; l[i] = l[j]; l[j] = t; } return l; }
  function suite(n, p) { var l = [], i; for (i = 1; i <= n; i++) l.push(i * p); return l.join(', '); }
  var MALIN = {
    1: [
      function () { var n = alea(3, 5); return { t: 'fois', n: n, p: 200, r: n * 200, q: n + ' verres à 2 €. Combien de pièces d’un euro ?', ruse: ['Compte de 2 en 2 :', suite(n, 2) + '.'], deux: ['De 2 en 2', 'Une par une'] }; },
      function () { var n = alea(2, 5); return { t: 'double', n: n, r: 2 * n * 100, q: n + ' € le matin, et encore ' + n + ' €. Ça fait ?', ruse: ['Deux fois pareil, c’est le double.', 'Le double de ' + n + ', c’est ' + 2 * n + '.'] }; },
      function () { var s = alea(3, 6), d = alea(1, 4); return { t: 'reste', e: (s + d) * 100, s: s * 100, r: d * 100, q: 'Il entre ' + (s + d) + ' €, il sort ' + s + ' €. Il reste ?', ruse: ['Pars de ' + s + ', et monte jusqu’à ' + (s + d) + '.', 'Tu montes de ' + d + '.'] }; },
      function () { var p = alea(1, 4); return { t: 'rendre', e: 500, s: p * 100, r: (5 - p) * 100, q: 'Le verre coûte ' + p + ' €. On te donne 5 €. Tu rends ?', ruse: ['Pars de ' + p + ', et monte jusqu’à 5.', 'Tu montes de ' + (5 - p) + '.'] }; }],
    2: [
      function () { var n = alea(6, 9); return { t: 'fois', n: n, p: 200, r: n * 200, q: n + ' verres à 2 €, c’est…', ruse: ['Fois 2, c’est le double.', n + ' + ' + n + ' = ' + 2 * n + '.'] }; },
      function () { var p = alea(3, 6); return { t: 'fois', n: 9, p: p * 100, r: 9 * p * 100, q: '9 verres à ' + p + ' €, c’est…', ruse: ['10 verres, c’est facile : ' + 10 * p + ' €.', 'Un de moins : ' + 10 * p + ' − ' + p + ' = ' + 9 * p + '.'], deux: ['10 fois, moins 1 fois', 'Tout ajouter, 9 fois'] }; },
      function () { var n = un([4, 6, 8]), p = 5; return { t: 'fois', n: n, p: 500, r: n * 500, q: n + ' verres à 5 €, c’est…', ruse: ['Fois 10, c’est ' + 10 * n + '.', 'Fois 5, c’est la moitié : ' + n * p + '.'] }; },
      function () { var e = un([19, 21, 29, 31]), s = un([11, 12, 9]), r = e - s; return { t: 'verifie', e: e * 100, s: s * 100, r: r * 100, choix: melange([r, r + 10, r + 20]).map(function (x) { return x * 100; }), q: 'Il entre ' + e + ' €, il sort ' + s + ' €. Sans calculer juste : lequel est possible ?', ruse: [e + ', c’est presque ' + Math.round(e / 10) * 10 + '. ' + s + ', c’est presque 10.', 'Il reste donc près de ' + (Math.round(e / 10) * 10 - 10) + ' €. Seul ' + r + ' € convient.'] }; }],
    3: [
      function () { var n = un([8, 12, 15, 16, 20]); return { t: 'fois', n: n, p: 120, r: n * 120, q: n + ' verres à 1,20 €, c’est…', ruse: [n + ' × 1 € = ' + eu(n * 100) + '.', n + ' × 0,20 € = ' + eu(n * 20) + '. On ajoute : ' + eu(n * 120) + '.'], deux: ['Couper 1,20 en 1 et 0,20', 'Poser la multiplication'] }; },
      function () { var n = un([6, 8, 12, 14, 18]); return { t: 'fois', n: n, p: 150, r: n * 150, q: n + ' verres à 1,50 €, c’est…', ruse: ['1,50, c’est 1 et une moitié.', n + ' + ' + n / 2 + ' = ' + n * 1.5 + '.'] }; },
      function () { var e = un([1920, 1810, 2210]), s = un([1260, 1140, 1080]), r = e - s; return { t: 'verifie', e: e, s: s, r: r, choix: melange([r, r + 1000, r + 500]), q: 'Il entre ' + eu(e) + ', il sort ' + eu(s) + '. Arrondis : quel bénéfice est possible ?', ruse: ['À l’euro près : ' + rond(e) / 100 + ' − ' + rond(s) / 100 + ' = ' + (rond(e) - rond(s)) / 100 + '.', 'Seul ' + eu(r) + ' est tout près.'] }; },
      function () { var t = un([10, 20, 25]), x = un(t === 25 ? [800, 1200, 600] : [800, 1500, 600]), r = x * t / 100; return { t: 'part', x: x, taux: t, r: r, q: 'Tu gardes ' + t + ' % de ' + eu(x) + '. Combien ?', ruse: t === 25 ? ['25 %, c’est un quart.', 'La moitié de la moitié : ' + eu(x / 2) + ', puis ' + eu(r) + '.'] : t === 10 ? ['10 %, c’est un dixième.', 'On partage en dix : ' + eu(r) + '.'] : ['10 %, c’est un dixième : ' + eu(x / 10) + '.', '20 %, c’est deux fois plus : ' + eu(r) + '.'] }; }]
  };
  function malin(niv, k) { return MALIN[niv][k](); }

  /* ---------- mettre de côté ---------- */
  var BUTS = { 1: { reste: 500, but: 1000, parts: [100, 200, 300, 400, 500], nom: 'un parasol' }, 2: { reste: 600, but: 2400, parts: [100, 200, 300, 400, 500, 600], nom: 'des lampions' }, 3: { reste: 800, but: 1200, taux: [10, 20, 25, 50], nom: 'un auvent neuf' } };
  function jours(but, part) { return Math.ceil(but / part); }

  /* ---------- la carte à refaire : ce qui entre (e), ce qui sort (s), ce qui reste (r) ---------- */
  var CARTES = { 1: [['Les verres vendus', 'verre', 'e'], ['Les citrons', 'citron', 's'], ['Les gobelets', 'gobelet', 's'], ['Les pièces du soir', 'pieces', 'r']],
    2: [['Les verres vendus', 'verre', 'e'], ['Les citrons', 'citron', 's'], ['Le sucre', 'sucre', 's'], ['Les gobelets', 'gobelet', 's'], ['Le bénéfice', 'pieces', 'r'], ['Ce que tu gardes', 'tirelire', 'r']],
    3: [['Les verres vendus', 'verre', 'e'], ['Les gâteaux vendus', 'gateau', 'e'], ['Les citrons', 'citron', 's'], ['Le sucre', 'sucre', 's'], ['La place au marché', 'place', 's'], ['Le bénéfice', 'pieces', 'r'], ['Tes 20 % gardés', 'tirelire', 'r']] };

  var ETAPES = [
    { id: 'jour', nom: 'Une journée', histoire: 'boutique', retiens: 'Ce qui entre, moins ce qui sort : voilà ce qui reste.' },
    { id: 'prix', nom: 'Quel prix ?', histoire: 'etiquette', retiens: 'Trop haut, personne n’achète. Trop bas, il ne reste rien.' },
    { id: 'citrons', nom: 'Combien de citrons ?', histoire: 'limonade', retiens: 'Trop de citrons, on en perd. Pas assez, des clients repartent sans rien.' },
    { id: 'malin', nom: 'Calculer malin', histoire: 'benefice', retiens: 'Avant de calculer, cherche le chemin court.' },
    { id: 'but', nom: 'Mettre de côté', histoire: 'banque', retiens: 'Un peu chaque jour, et le but approche.' },
    { id: 'carte', nom: 'Refaire la carte', histoire: 'salaire', retiens: 'Regarde l’ensemble, puis le détail. Cela marche aussi ailleurs.' },
    // le marché : plusieurs vendeurs. Les règles sont dans marche-regles.js
    { id: 'troc', groupe: 'marche', nom: 'Un échange', histoire: 'plage', retiens: 'Un bon échange : chacun est content, et chacun a pu dire non.' },
    { id: 'voisin', groupe: 'marche', nom: 'Un voisin arrive', histoire: 'concurrence', retiens: 'Des verres restent : le prix baisse. Des gens en veulent encore : il monte. Puis il se pose.' },
    { id: 'rares', groupe: 'marche', nom: 'Citrons rares', histoire: 'aluminium', retiens: 'Moins de verres, autant d’envies : le prix monte.' }];

  /* ---------- les petites histoires : la question d'abord. legende : on le dit. ---------- */
  var HISTOIRES = [
    { id: 'boutique', nom: 'Boutique', date: 'Années 1200', q: '« Boutique » vient d’un mot grec, apothêkê. Que voulait-il dire ?', choix: ['Un endroit où l’on range', 'Un endroit où l’on danse', 'Un grand panier'], bon: 0,
      rep: 'Un dépôt, une réserve. En français, on a d’abord dit « bouticle ».', plus: '« Apothicaire », le vieux nom du pharmacien, est de la même famille : il gardait ses remèdes en réserve.', src: 'https://dictionnaire-academie.fr/article/A9B1904' },
    { id: 'etiquette', nom: 'Le prix affiché', date: 'Paris, 1852', q: 'Avant les étiquettes, comment savait-on le prix ?', choix: ['On demandait, puis on discutait', 'On tirait au sort', 'Tout coûtait pareil'], bon: 0,
      rep: 'Souvent, on marchandait. À partir de 1852, Aristide Boucicaut affiche le prix dans son grand magasin : le même pour tous.', plus: 'On peut alors entrer, regarder, comparer, et repartir sans acheter. D’autres marchands l’ont fait aussi à cette époque : on ne sait pas bien qui fut le premier.', src: 'https://www.napoleon.org/histoire-des-2-empires/articles/les-grands-magasins-sous-le-second-empire' },
    { id: 'limonade', nom: 'Les limonadiers', date: 'Paris, 1676', q: 'À Paris, il y a 350 ans, où était la limonade du marchand ?', choix: ['Dans un réservoir, sur son dos', 'Dans une fontaine', 'Dans un bateau'], bon: 0,
      rep: 'Il la portait sur son dos, et la servait au verre, dans la rue.', plus: 'En 1676, dit-on, ces marchands se sont réunis : eux seuls avaient le droit d’en vendre. Sans personne d’autre à côté, le client ne peut plus comparer.', src: 'https://en.wikipedia.org/wiki/Lemonade' },
    { id: 'benefice', nom: 'Bénéfice', date: 'Années 1200', q: '« Bénéfice » vient du latin beneficium. Que voulait-il dire ?', choix: ['Un bienfait', 'Un gros sac', 'Une dispute'], bon: 0,
      rep: 'Un bienfait : bene, bien, et facere, faire.', plus: 'Le sens de « gain » est venu ensuite, par les mots du droit. Aujourd’hui, c’est ce qui reste quand on a tout payé.', src: 'https://dictionnaire-academie.fr/article/A9B0824' },
    { id: 'banque', nom: 'Banque', date: 'Fin des années 1400', q: '« Banque » vient de l’italien banca. Qu’est-ce que c’était ?', choix: ['La table du changeur', 'Un coffre en or', 'Une prison'], bon: 0,
      rep: 'La table, ou le banc, où un homme changeait les pièces d’un pays contre celles d’un autre.', plus: '« Banqueroute » vient de banca rotta, le banc cassé. On raconte que l’on brisait le banc de celui qui ne pouvait plus payer.', src: 'https://dictionnaire-academie.fr/article/DNP0583' },
    { id: 'salaire', nom: 'Salaire', date: 'Rome, il y a 2 000 ans', legende: true, q: 'On raconte que les soldats romains étaient payés en sel. Est-ce prouvé ?', choix: ['Oui, on a des textes', 'Non, aucun texte ne le dit'], bon: 1,
      rep: 'C’est une légende. Ils recevaient des pièces.', plus: '« Salaire » ressemble bien à sal, le sel en latin, et Pline, un savant romain, faisait déjà le lien. Mais aucun texte ancien ne parle d’une paie en sel. « L’argent du sel » vient de dictionnaires des années 1700.', src: 'https://kiwihellenist.blogspot.com/2017/01/salt-and-salary.html' },
    { id: 'pieces', nom: 'Les premières pièces', date: 'Il y a environ 2 600 ans', q: 'Quel animal voit-on sur de très vieilles pièces de Lydie ?', choix: ['Un lion', 'Un pingouin', 'Une girafe'], bon: 0,
      rep: 'Un lion qui rugit. La Lydie était dans la Turquie d’aujourd’hui.', plus: 'Ces pièces, parmi les plus anciennes connues, sont faites d’or et d’argent mêlés. Qui les a frappées ? On cherche encore.', src: 'https://www.worldhistory.org/image/5877/the-earliest-coins-from-lydia/' },
    { id: 'cent', nom: 'Pour cent', date: 'Italie, années 1400', q: 'D’où vient le signe % ?', choix: ['De « per cento », écrit très vite', 'D’un dessin de lunettes', 'De deux citrons'], bon: 0,
      rep: 'Les marchands italiens écrivaient « per cento », pour cent. Puis plus court, et encore plus court.', plus: 'Avant 1425, on ne connaît aucun signe pour cela. 20 %, c’est donc 20 pour chaque centaine.', src: 'https://en.wikipedia.org/wiki/Percent_sign' },
    { id: 'plage', nom: 'Échanger sans parler', date: 'Il y a environ 2 450 ans', q: 'Deux peuples ne parlent pas la même langue. Comment échanger ?', choix: ['On pose tout sur la plage, et on attend', 'On crie plus fort', 'On ne peut pas'], bon: 0,
      rep: 'Hérodote, un Grec, le raconte. Des marchands posent leurs affaires sur la plage, font de la fumée, et remontent dans leur bateau.', plus: 'Les habitants posent de l’or à côté, puis s’éloignent. Pas assez ? Les marchands attendent. Ils ne prennent l’or que si les deux sont d’accord. Hérodote le tenait des marchands : il ne l’a pas vu.', src: 'https://en.wikipedia.org/wiki/Silent_trade' },
    { id: 'concurrence', nom: 'Concurrence', date: 'Un mot des années 1300', q: 'Deux vendeurs côte à côte, c’est la « concurrence ». Que dit ce mot en latin ?', choix: ['Courir ensemble', 'Crier fort', 'Fermer la porte'], bon: 0,
      rep: 'Courir ensemble : concurrere. On y entend « courir », comme dans « concours ».', plus: 'En français, le mot a d’abord voulu dire « se rencontrer ». L’idée de rivaux est venue ensuite.', src: 'https://www.dictionnaire-academie.fr/article/A9C3420' },
    { id: 'aluminium', nom: 'Un métal rare', date: 'Vers 1855, puis 1886', q: 'Quel métal de la cuisine a coûté aussi cher que l’or ?', choix: ['L’aluminium', 'Le fer', 'Le cuivre'], bon: 0,
      rep: 'L’aluminium ! Il est partout dans le sol, mais on ne savait presque pas l’en sortir.', plus: 'En 1886, deux inventeurs trouvent chacun de leur côté comment en faire beaucoup. Il n’est plus rare, et son prix tombe. On en fait aujourd’hui des canettes.', src: 'https://www.sciencehistory.org/stories/magazine/aluminum-common-metal-uncommon-past/' }];

  var B = { NIVEAUX: NIVEAUX, journee: journee, sort: sort, paiement: paiement, eu: eu, rond: rond, malin: malin, MALIN: MALIN, BUTS: BUTS, jours: jours, CARTES: CARTES, ETAPES: ETAPES, HISTOIRES: HISTOIRES, melange: melange };
  racine.Boutique = B; if (typeof module === 'object' && module.exports) module.exports = B;
})(typeof window === 'object' ? window : globalThis);
