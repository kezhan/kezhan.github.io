/* The story of the bread: from the field to the table. Each stop: a question answered by going there, a gesture with the finger, then why it works.
 * It knows nothing of 3D: it talks to a view (village.js, or carte.js without WebGL) and to the interface, so the story is the same everywhere. */
(function (R) {
  'use strict';
  var ETAPES = [
    { id: 'ble', nom: 'Le blé', lieu: 'champ', q: 'Il n’y a plus de pain à la maison. On va en faire ! Le pain, ça commence où ?', indice: 'Le pain commence par une plante toute dorée. Cherche le grand champ jaune, après le pont.',
      arrive: 'Voilà le champ de blé !', gestes: [{ g: 'coupe', dit: 'Passe ton doigt sur le blé pour le couper.' }], effet: 'Un seul petit grain, semé dans la terre, devient une plante. En été, son épi est plein de nouveaux grains.', plus: 'Les racines boivent l’eau, les feuilles prennent la lumière du soleil : c’est avec cela que la plante fabrique ses grains.', porte: 'jeu-plante', porter: 'gerbe' },
    { id: 'farine', nom: 'La farine', lieu: 'moulin', q: 'Tu as du blé. Mais un grain, c’est tout dur ! Où va le blé, maintenant ?', indice: 'Il faut écraser le grain. Cherche la maison avec une grande roue, au bord de la rivière.',
      arrive: 'Voilà le moulin !', gestes: [{ g: 'monte', dit: 'Lève la porte en bois avec ton doigt : l’eau pourra passer.' }], effet: 'L’eau pousse les planches de la roue. La roue fait tourner la grosse pierre. Et la pierre écrase le grain : voilà la farine !', plus: 'La roue est debout, la pierre est couchée. Entre les deux, des roues à dents changent le sens du mouvement et le rendent plus rapide.', porte: 'jeu-engrenages', porter: 'farine' },
    { id: 'pate', nom: 'Le pain', lieu: 'fournil', q: 'Le sac est plein de farine. Où va la farine, maintenant ?', indice: 'Elle va chez celui qui fait le pain. Passe le pont et cherche la porte sous la cheminée qui fume.',
      arrive: 'Voilà le fournil, l’atelier du boulanger !', gestes: [{ g: 'tourne', dit: 'De la farine, de l’eau, un peu de sel et de la levure. Tourne avec ton doigt pour pétrir la pâte.' }, { g: 'horloge', dit: 'La pâte se repose sous un linge. Tourne ton doigt comme une horloge : une heure passe.' }, { g: 'pousse', dit: 'La pâte a gonflé ! Pousse la pelle vers le four.' }],
      effet: 'La levure est vivante. Elle mange le sucre de la farine et fait des petites bulles de gaz : la pâte gonfle. Les trous de la mie, ce sont ces bulles !', plus: 'La farine mouillée fait une sorte de filet élastique, le gluten : il retient les bulles. La chaleur du four le rend solide.', porte: 'jeu-patisserie', porter: null },
    { id: 'achat', nom: 'La boutique', lieu: 'boulangerie', q: 'Le pain est cuit, il sent bon ! Où va-t-on pour l’acheter ?', indice: 'La boutique du boulanger est de l’autre côté, sur la place, près de la fontaine.',
      arrive: 'Bonjour ! Voilà la boulangerie.', gestes: [{ g: 'paie' }], effet: 'Avec ces pièces, tu paies le blé, mais aussi le travail du meunier et du boulanger, le four et la boutique.', plus: 'Dans le prix d’une baguette, le blé ne compte que pour quelques centimes. Presque tout le reste, c’est du travail et du matériel.', porte: 'jeu-monnaie', porter: 'panier' },
    { id: 'table', nom: 'La table', lieu: 'maison', q: 'Le pain est dans ton panier. Où va-t-on le manger ?', indice: 'On rentre à la maison ! C’est la maison jaune, près du carrefour.',
      arrive: 'Tu es à la maison. Tout le monde a faim !', gestes: [{ g: 'tranche', dit: 'Vous êtes quatre. Coupe le pain : un trait, puis un autre.' }], effet: 'Quatre parts pareilles : c’est juste pour tout le monde. Du champ à la table, beaucoup de gens ont travaillé pour ce pain.', plus: 'Chaque part est un quart du pain. Quatre quarts, cela fait un pain entier.', porte: 'jeu-cuisine', porter: null }
  ];
  // the price: whole euros for the small ones, then coins to add up
  function prix(age) { return age < 6 ? { cents: 300, dit: 'Le pain coûte 3 euros. Donne 3 pièces de 1 euro.', pieces: [100, 100, 100, 100, 100] } : age < 8 ? { cents: 250, dit: 'Le pain coûte 2 euros 50. Choisis les bonnes pièces.', pieces: [200, 100, 100, 50, 50, 20] } : { cents: 370, dit: 'Le pain coûte 3 euros 70. Choisis les bonnes pièces.', pieces: [200, 100, 100, 50, 50, 20, 20, 10] }; }
  function euros(c) { var e = Math.floor(c / 100), r = c % 100, n = e + (e > 1 ? ' euros' : ' euro'); return !e ? r + ' centimes' : r ? n + ' ' + r : n; }
  // one house or another, the front of the bakery or its back: the child who has understood is not wrong
  function pareil(e, id) { return id === e.lieu || (e.lieu === 'fournil' && id === 'boulangerie') || (e.lieu === 'maison' && /^maison\d/.test(id)); }
  var VRAI = 'À faire avec un grand : mélangez trois verres de farine, un verre d’eau tiède, un peu de sel et un sachet de levure de boulanger. Pétris, couvre avec un linge, attends une heure, et regarde. La pâte est devenue toute grosse ! Un grand la met au four.';
  var VRAI2 = 'Et sur le paquet de farine, cherchez ensemble : d’où vient le blé ?';

  function creer(U, V, o) {      // U: interface, V: view, o: { age, memoire, payer(quoi, n) }
    var etat = { k: -1, moment: 'libre', fautes: 0, aides: 0 }, occupe = false, plus = o.age >= 8;
    function garder() { o.memoire({ k: etat.k, moment: etat.moment === 'effet' ? 'effet' : etat.moment === 'chaine' || etat.moment === 'vrai' ? 'chaine' : 'question', aides: etat.aides }); }
    function dire(t, boutons, opt) { U.bulle(t, boutons, opt); }
    function question(k) {
      etat.k = k; etat.moment = 'question'; etat.fautes = 0; garder(); var e = ETAPES[k], p = k ? ETAPES[k - 1].porter : null; V.porter(p); V.guider(null); U.pain('Montre-moi', montrer, k);
      dire(e.q, null, { question: true });
    }
    function montrer() { if (etat.moment !== 'question') return; etat.aides++; V.carte(false); V.guider(ETAPES[etat.k].lieu); garder(); dire(ETAPES[etat.k].indice + ' Suis les ronds dorés.', null, { question: true }); }
    // the child has chosen a place (true: the story takes care of it)
    function vers(id) {
      if (etat.moment === 'libre') return false; if (etat.moment !== 'question' || occupe) return true; var e = ETAPES[etat.k], bon = pareil(e, id); occupe = true; U.attend(true);
      V.allerA(bon ? e.lieu : id, function () { occupe = false; U.attend(false); if (bon) atelier(); else rate(id); }); return true;
    }
    function rate(id) {
      var e = ETAPES[etat.k], L = R.PORTES.lieux[id]; etat.fautes++; R.Son.bruit('non'); if (etat.fautes >= 2) V.guider(e.lieu);
      dire((L ? L.dit : 'Ce n’est pas ici.') + ' ' + e.indice + (etat.fautes >= 2 ? ' Suis les ronds dorés.' : ''), null, { question: true });
    }
    function atelier() {
      var e = ETAPES[etat.k]; etat.moment = 'atelier'; V.guider(null); U.pain(null); R.Son.bruit('porte'); U.attend(true);
      V.atelier(e.id).then(function (A) { U.attend(false); geste(e, A, 0); }, function (x) { U.attend(false); if (window.console) console.warn(x); effet(); });
    }
    function geste(e, A, n) {
      var g = e.gestes[n], debut = n ? '' : e.arrive + ' '; if (!g) return effet(); A.debut(n);
      function fini() { U.geste(null); R.Son.bruit('juste'); A.fin(n); U.attend(true); setTimeout(function () { U.attend(false); geste(e, A, n + 1); }, R.VITE ? 60 : A.duree(n)); }
      if (g.g === 'paie') { var p = prix(o.age); dire(debut + p.dit, null, { atelier: true }); return U.payer(p, function (l) { A.progres(0, l.length); }, fini); }
      dire(debut + g.dit, null, { atelier: true }); U.geste(g.g, function () { return A.cible(n); }, function (p, x, y) { A.progres(n, p, x, y); }, fini);
    }
    function effet() {
      var e = ETAPES[etat.k], j = R.PORTES.jeu(e.porte); etat.moment = 'effet'; garder();
      dire(e.effet + (plus ? ' ' + e.plus : ''), [{ t: 'Continuer', f: function () { V.sortir(e.lieu); if (etat.k + 1 < ETAPES.length) question(etat.k + 1); else chaine(); } }].concat(j ? [{ t: j[1], jeu: j[0] }] : []), { atelier: true });
    }
    function chaine() {
      etat.moment = 'chaine'; garder(); V.porter(null); V.guider(null); U.pain(null); var t = 'Tu as suivi le pain du début à la fin. Remets les images dans l’ordre : qu’est-ce qui vient d’abord ?'; dire(t, null, { grand: true });
      U.chaine(ETAPES, function () { o.payer('village pain', 3); if (!etat.aides) o.payer('village pain sans aide', 2); vrai(); });
    }
    function vrai() { etat.moment = 'vrai'; o.memoire(null); R.Son.bruit('fete'); dire(VRAI + (plus ? ' ' + VRAI2 : ''), [{ t: 'Me promener dans le village', f: quitter }], { grand: true, vrai: true }); }
    function quitter() { if (etat.moment === 'atelier' || etat.moment === 'effet') V.sortir(ETAPES[etat.k].lieu); U.geste(null); etat.moment = 'libre'; etat.k = -1; occupe = false; U.attend(false); V.porter(null); V.guider(null); U.libre(); }
    function reprendre(m) { etat.aides = m.aides || 0; var k = m.moment === 'effet' ? m.k + 1 : m.k; if (m.moment === 'chaine' || k >= ETAPES.length) return chaine(); question(Math.max(0, k)); }
    return { etat: etat, commencer: function () { etat.aides = 0; question(0); }, reprendre: reprendre, vers: vers, quitter: quitter, montrer: montrer };
  }
  var S = { ETAPES: ETAPES, prix: prix, euros: euros, pareil: pareil, creer: creer, VRAI: VRAI }; if (typeof module !== 'undefined' && module.exports) module.exports = S; else R.Histoire = S;
})(typeof window === 'undefined' ? this : window);
