// La boîte à mélodies : la série la plus difficile (9), chargée après donnees.js.
// Intervalles, accords majeurs et mineurs, notes changées d'un demi-ton, mélodies à l'envers, transposition, dictée de cinq notes.
(function (racine) {
'use strict';
var M = typeof module !== 'undefined' && module.exports ? require('./donnees.js') : racine.Melodies;
var G = M.G, NB = '\u00a0', MAJEUR = M.GAMMES.majeur.notes, PENTA = M.GAMMES.penta.notes, melange = M.melange, marche = M.marche;
function un(r, t) { return t[Math.floor(r() * t.length)]; }
function dit(s) { return '«' + NB + s + NB + '»'; }
function suite(hauteurs, fin) { return hauteurs.map(function (m, i) { return { m: m, d: i === hauteurs.length - 1 ? fin || 2 : 1 }; }); }

M.ACTIVITES[9] = [
  { id: 'intervalles', nom: 'Compter les pas', quoi: 'Tierce, quinte ou octave' + NB + '?', piece: 'manivelle', oreille: true },
  { id: 'accords', nom: 'Trois notes ensemble', quoi: 'Accord majeur ou mineur' + NB + '?', piece: 'ressort', oreille: true },
  { id: 'batir', nom: 'Bâtir un accord', quoi: 'Trouver la note qui manque', piece: 'clochettes' },
  { id: 'demiton', nom: 'À un cheveu près', quoi: 'Une note a bougé d’un rien', piece: 'roue', oreille: true },
  { id: 'envers', nom: 'Mélodie à l’envers', quoi: 'Rejouer de la fin au début', piece: 'miroir', oreille: true },
  { id: 'transpose', nom: 'L’air qui déménage', quoi: 'Le même air, plus haut ou plus bas', piece: 'cylindre', oreille: true },
  { id: 'dictee', nom: 'La dictée de Picot', quoi: 'Écrire les cinq notes entendues', piece: 'peigne' },
  { id: 'atelier', nom: 'Mon atelier', quoi: 'Composer, écouter, garder', piece: 'danseuse' }
];
M.GRADES[9] = [[0, 'Oreille d’apprenti'], [2, 'Oreille de musicien'], [4, 'Oreille de soliste'], [6, 'Oreille d’orchestre'], [8, 'Oreille de grand maestro']];

/* ── les intervalles : on compte toutes les notes, celle du départ et celle de l'arrivée ── */
M.INTERVALLES = { seconde: 2, tierce: 3, quarte: 4, quinte: 5, octave: 8 };
var EN = { 2: 'deux', 3: 'trois', 4: 'quatre', 5: 'cinq', 8: 'huit' };
// deux notes blanches à cet intervalle (jamais fa–si, qui est un intervalle à part)
function paire(r, nom) { var n = M.INTERVALLES[nom], l = []; MAJEUR.forEach(function (m, i) { var h = MAJEUR[i + n - 1]; if (h && h - m !== 6) l.push([m, h]); }); return un(r, l); }
function chemin(a, b) { var i = MAJEUR.indexOf(a), j = MAJEUR.indexOf(b), s = []; for (; ; i += j > i ? 1 : -1) { s.push(M.nom(MAJEUR[i])); if (i === j) return s.join(', '); } }
G.intervalles = function (r) {
  function nomme(noms, bon, descend, dite) {
    var p = paire(r, bon), o = noms.slice(); if (descend) p = [p[1], p[0]];
    return { t: 'choix', vue: 'ruban', quoi: 'intervalle', air: [{ m: p[0], d: 1 }, { m: p[1], d: 1 }, { m: null, d: 2 }], basse: [{ m: p[0], t: 2, d: 2 }, { m: p[1], t: 2, d: 2 }], bpm: 76, timbre: 'boite', bon: o.indexOf(bon),
      options: o.map(function (n) { return { img: 'i' + M.INTERVALLES[n], txt: n, dit: maj(n) + ' : ' + EN[M.INTERVALLES[n]] + ' notes' }; }), dit: dite,
      aide: 'Compte toutes les notes du chemin, avec celle du départ et celle de l’arrivée.', apres: 'Oui' + NB + '! ' + maj(chemin(p[0], p[1])) + NB + ': ' + EN[M.INTERVALLES[bon]] + ' notes, c’est une ' + bon + '.' };
  }
  function trouve(bon, descend) {
    var p = paire(r, bon), a = descend ? p[1] : p[0], b = descend ? p[0] : p[1], i = MAJEUR.indexOf(b), o = melange(r, [b].concat(melange(r, [i - 3, i - 2, i - 1, i + 1, i + 2, i + 3].map(function (k) { return MAJEUR[k]; }).filter(function (m, k, l) { return m && m % 12 !== a % 12 && m % 12 !== b % 12 && !l.slice(0, k).some(function (x) { return x && x % 12 === m % 12; }); })).slice(0, 2)));
    return { t: 'fin', quoi: 'intervalle', nomme: bon, descend: !!descend, air: suite([a, b]), bpm: 84, timbre: 'boite', bon: o.indexOf(b), options: o,
      dit: 'Pars de ' + M.nom(a) + ' et ' + (descend ? 'descends' : 'monte') + ' d’une ' + bon + '. Sur quelle note arrives-tu' + NB + '?', aide: 'Une ' + bon + ', c’est ' + EN[M.INTERVALLES[bon]] + ' notes en comptant ' + M.nom(a) + '. Récite-les sur tes doigts.',
      apres: 'Oui' + NB + '! ' + maj(chemin(a, b)) + '.' };
  }
  var b = melange(r, ['seconde', 'tierce', 'quinte']), c = un(r, ['tierce', 'quarte', 'quinte', 'octave']), d = un(r, ['quarte', 'quinte', 'octave']);
  return [
    nomme(['seconde', 'tierce', 'quinte'], b[0], false, 'De la première note à la deuxième, compte les notes, arrivée comprise. Est-ce une seconde, une tierce, une quinte' + NB + '?'),
    nomme(d === 'octave' ? ['quarte', 'quinte', 'octave'] : ['tierce', 'quarte', 'quinte', 'octave'], d, r() < 0.5, 'Écoute les deux notes, séparées, puis ensemble. Quel est cet intervalle' + NB + '?'),
    trouve('tierce', false), trouve(c === 'octave' ? 'quinte' : un(r, ['quarte', 'quinte']), false), trouve(un(r, ['tierce', 'quarte']), true)
  ];
};
function maj(s) { return s.charAt(0).toUpperCase() + s.slice(1); }

/* ── les accords : la note du milieu fait la couleur ── */
var TONIQUES = [72, 74, 77, 79];
function accord(m, clair) { return [m, m + (clair ? 4 : 3), m + 7]; }
function ensemble(notes, t) { return notes.map(function (m) { return { m: m, t: t, d: 2 }; }); }
G.accords = function (r) {
  var t = melange(r, TONIQUES), s; do { s = [0, 1, 2, 3].map(function () { return r() < 0.5; }); } while (s[0] === s[1] && s[1] === s[2] || s[1] === s[2] && s[2] === s[3]);
  return s.map(function (clair, k) {
    var a = accord(t[k], clair), l = k === 3 ? a.slice().reverse() : a;
    return { t: 'choix', vue: 'ruban', quoi: 'accord', air: suite(l, 1).concat({ m: null, d: 2 }), basse: ensemble(a, 3), bpm: 96, timbre: k % 2 ? 'guitare' : 'boite', bon: clair ? 0 : 1,
      options: [{ img: 'soleil', txt: 'majeur', dit: 'Majeur, comme le soleil' }, { img: 'lune', txt: 'mineur', dit: 'Mineur, comme la lune' }],
      dit: ['Un accord, c’est trois notes ensemble. Clair comme le soleil, il est majeur' + NB + '; plus sombre, il est mineur. Et celui-ci' + NB + '?', 'Un autre accord, qui part de ' + M.nom(t[k]) + '. Majeur ou mineur' + NB + '?', 'Écoute surtout la note du milieu. Majeur ou mineur' + NB + '?', 'Cette fois, l’accord s’égrène en descendant. Majeur ou mineur' + NB + '?'][k],
      aide: clair ? 'De la note du bas à celle du milieu, il y a quatre demi-tons' + NB + ': l’accord est clair.' : 'De la note du bas à celle du milieu, il n’y a que trois demi-tons' + NB + ': l’accord est plus sombre.',
      apres: 'Oui' + NB + '! ' + maj(a.map(M.nom).join(', ')) + NB + ': c’est ' + M.nom(t[k]) + (clair ? ' majeur.' : ' mineur.') };
  });
};
G.batir = function (r) {
  var t = melange(r, TONIQUES);
  function tierce(k, clair) {
    var a = accord(t[k], clair), o = melange(r, [t[k] + 3, t[k] + 4, t[k] + 5]);
    return { t: 'fin', quoi: 'accord', clair: clair, air: suite([a[0], a[2], a[1]]), accord: ensemble(a, 2), bpm: 92, timbre: 'boite', bon: o.indexOf(a[1]), options: o,
      dit: 'Il manque la note du milieu. Laquelle rend l’accord ' + (clair ? 'majeur, clair comme le soleil' : 'mineur, sombre comme la lune') + NB + '?', aide: clair ? 'Il faut quatre demi-tons au-dessus de ' + M.nom(a[0]) + '. Écoute la couleur de l’accord.' : 'Il faut trois demi-tons au-dessus de ' + M.nom(a[0]) + '. Écoute la couleur de l’accord.',
      apres: 'Oui' + NB + '! ' + maj(a.map(M.nom).join(', ')) + NB + ': voilà ' + M.nom(a[0]) + (clair ? ' majeur.' : ' mineur.') };
  }
  function quinte(k) {
    var a = accord(t[k], t[k] !== 74), i = MAJEUR.concat(MAJEUR.slice(1).map(function (m) { return m + 12; })), j = i.indexOf(a[2]), o = melange(r, [i[j - 1], i[j], i[j + 1]]);
    return { t: 'fin', quoi: 'quinte', air: suite(a), accord: ensemble(a, 2), bpm: 92, timbre: 'boite', bon: o.indexOf(a[2]), options: o,
      dit: 'Dans un accord, on prend une note et on en saute une. Quelle est la troisième note' + NB + '?', aide: 'Après ' + M.nom(a[1]) + ', saute une note, puis prends la suivante.', apres: 'Oui' + NB + '! ' + maj(a.map(M.nom).join(', ')) + NB + ': une note sur deux.' };
  }
  var clair = r() < 0.5; return [quinte(0), tierce(1, clair), tierce(2, !clair), tierce(3, r() < 0.5)];
};

/* ── une note a bougé d'un ton, puis d'un demi-ton ── */
var CHROMA = []; (function () { for (var m = 72; m <= 84; m++) if (m !== 73) CHROMA.push(m); })();
G.demiton = function (r) {
  function m(n, g, min, max, dite) {
    var air, b; do { air = marche(r, MAJEUR, n).map(function (x) { return { m: x.m, d: 1 }; }); b = M.bouge(r, air, g, min, max); } while (!b);      // certains airs ne laissent aucune place
    var e = b.air[b.i].m - air[b.i].m;
    return { t: 'intrus', fin: true, timbre: 'boite', bpm: 100, air: air, copie: b.air, bon: b.i, dit: dite, aide: 'Cette note-là n’a pas bougé. Chante les deux mélodies dans ta tête.', apres: 'Oui' + NB + '! La note ' + (b.i + 1) + ' est devenue plus ' + (e > 0 ? 'aiguë' : 'grave') + ', ' + (Math.abs(e) === 1 ? 'd’un demi-ton.' : 'd’un ton.') };
  }
  return [
    m(5, MAJEUR, 2, 2, 'Une note de la copie a glissé d’un ton, juste à côté. Laquelle' + NB + '?'),
    m(6, MAJEUR, 2, 2, 'Six notes, et encore une seule qui a glissé d’un ton.'),
    m(5, CHROMA, 1, 1, 'Le demi-ton, c’est le plus petit pas du piano. Quelle note a bougé d’un demi-ton' + NB + '?'),
    m(7, CHROMA, 1, 1, 'Sept notes, et un demi-ton de différence' + NB + '! Tends bien l’oreille.')
  ];
};

/* ── rejouer à l'envers : la dernière note entendue devient la première ── */
G.envers = function (r) {
  function m(n, lames, dite, apres) {
    var a; do { a = marche(r, lames, n); } while (a.map(function (x) { return x.m; }).join() === a.map(function (x) { return x.m; }).reverse().join());
    return { t: 'peigne', vue: 'modele', envers: true, timbre: 'boite', bpm: 100, lames: lames, modele: a, air: suite(a.map(function (x) { return x.m; }).reverse()), dit: dite, aide: 'Pas celle-là. Réécoute, puis remonte la mélodie depuis la fin.', apres: apres };
  }
  return [
    m(3, MAJEUR.slice(0, 4), 'Écoute, puis rejoue tout à l’envers' + NB + ': commence par la dernière note entendue.', 'Parfait' + NB + '! La fin est devenue le début.'),
    m(4, PENTA.slice(0, 5), 'Quatre notes. Retiens-les bien, et joue de la dernière à la première.', 'Bravo' + NB + '! Quelle mémoire.'),
    m(4, MAJEUR.slice(0, 6), 'Encore quatre notes, et plus de lames. À l’envers, toujours' + NB + '!', 'Oui' + NB + '! Tu lis la musique dans les deux sens.'),
    m(5, MAJEUR.slice(0, 5), 'Cinq notes à l’envers. Astuce' + NB + ': chante-les d’abord à l’endroit.', 'Magnifique' + NB + '! Bach aimait beaucoup ce jeu du miroir.')
  ];
};

/* ── transposer : le même air, qui commence sur une autre note ── */
M.AIRS_VOYAGE = ['do mi sol mi ré do:2', 'mi sol la sol mi do:2', 'do ré mi sol la sol:2', 'sol mi do mi sol la:2', 'sol la sol mi ré mi:2'].map(M.air);
G.transpose = function (r) {
  var airs = melange(r, M.AIRS_VOYAGE);
  return [['ok', 'bouge'], ['ok', 'bouge', 'miroir'], ['ok', 'bouge', 'mineur']].map(function (sortes, i) {
    var q = airs[i], k = i === 2 ? un(r, [7, -5]) : un(r, [5, 7, -5]), x = {}, o = melange(r, sortes);
    x.ok = M.transpose(q, k); x.bouge = M.transpose(M.bouge(r, q, PENTA, 4, 9).air, k); x.mineur = M.transpose(M.mineur(q), k);
    x.miroir = M.transpose(q.map(function (n) { var j = MAJEUR.indexOf(n.m), d = MAJEUR.indexOf(q[0].m), z = 2 * d - j; return { m: z < 0 ? MAJEUR[z + 7] - 12 : z > 7 ? MAJEUR[z - 7] + 12 : MAJEUR[z], d: n.d }; }), k);
    return { t: 'ecoute', vue: 'ruban', quoi: 'transpose', question: q, decale: k, timbre: 'boite', bpm: 126, bon: o.indexOf('ok'), sortes: o, options: o.map(function (y) { return { air: x[y], sorte: y }; }),
      dit: ['L’air de la boîte déménage' + NB + ': il part d’une autre note, mais garde tous ses pas. Où est-il resté le même' + NB + '?', 'L’air déménage encore. Une seule réponse monte et descend exactement comme lui. Laquelle' + NB + '?', 'Attention, l’une des réponses est passée en mineur. Laquelle est vraiment le même air' + NB + '?'][i],
      aides: { bouge: 'Presque' + NB + '! Une note n’a pas suivi le déménagement.', miroir: 'Celle-là descend quand l’air monte. Compare la forme.', mineur: 'La forme est la bonne, mais la couleur est plus sombre' + NB + ': elle est en mineur.' }, aide: '',
      apres: 'Oui' + NB + '! C’est le même air, ' + (k > 0 ? 'plus aigu' : 'plus grave') + '. On dit qu’il est transposé.' };
  });
};

/* ── la dictée : poser les notes que l'on entend ── */
G.dictee = function (r) {
  function m(notes, n, dite, apres) { return { t: 'bulles', n: n, notes: notes, modele: marche(r, notes, n), regle: 'modele', timbre: 'boite', bpm: 88, dit: dite, aide: 'Réécoute' + NB + ': à partir d’ici, la mélodie va ailleurs.', apres: apres }; }
  return [
    m(MAJEUR.slice(0, 4), 4, 'Écoute la mélodie, puis écris-la avec les bulles. La première note est déjà posée.', 'Oui' + NB + '! Ta première dictée est juste.'),
    m(PENTA.slice(0, 5), 5, 'Cinq notes, à présent. Réécoute autant de fois que tu veux.', 'Très bien' + NB + '! Tout est au bon endroit.'),
    m(MAJEUR.slice(0, 5), 5, 'Encore cinq notes, de do à sol. Demande-toi' + NB + ': ça monte, ou ça descend' + NB + '?', 'Bravo' + NB + '! Tu écris ce que tu entends.'),
    m(MAJEUR, 5, 'La grande dictée' + NB + ': cinq notes, et toute la gamme.', 'Magnifique' + NB + '! Les compositeurs travaillent leur oreille comme toi.')
  ];
};
if (typeof module !== 'undefined' && module.exports) module.exports = M;
})(typeof window !== 'undefined' ? window : this);
