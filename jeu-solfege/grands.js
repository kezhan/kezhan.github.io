// Les oiseaux sur le fil, troisième volière (série 9) : clé de fa, notes pointées, chiffrages, altérations, intervalles, accords, armures…
// Complète donnees.js (l'objet Solfege). Chaque « question » est une donnée : dessin, choix, bonne réponse, aide, sons ; verifier.js recompte tout.
(function (racine) {
'use strict';
var S = typeof module !== 'undefined' && module.exports ? require('./donnees.js') : racine.Solfege, tirer = S.tirer, melanger = S.melanger;
function ent(h, a, b) { return a + Math.floor(h() * (b - a + 1)); }
function maj(t) { return t.charAt(0).toUpperCase() + t.slice(1); }
var NOMS = ['do', 'ré', 'mi', 'fa', 'sol', 'la', 'si'], DEMIS = [0, 2, 4, 5, 7, 9, 11];
// n noms ou nombres au hasard autour du bon, rangés dans l'ordre de la liste
function choix(h, bon, liste, n) { var r = [bon].concat(melanger(liste.filter(function (x) { return x !== bon; }), h).slice(0, n - 1)); return liste.filter(function (x) { return r.indexOf(x) >= 0; }); }
function mots(l) { return l.map(function (x) { return { v: x, t: x }; }); }

/* la clé de fa : le fa est sur la quatrième ligne (place 6), une octave et demie sous la clé de sol */
function noteFa(pos) { var i = pos + 4, o = Math.floor(i / 7), d = ((i % 7) + 7) % 7; return { nom: NOMS[d], midi: 36 + 12 * o + DEMIS[d], pos: pos }; }
function cleDeFa(h) {
  var n = noteFa(ent(h, -1, 9)), pas = n.pos - 6;
  return { cle: 'fa' + n.pos, dessin: { k: 'note', clef: 'fa', pos: n.pos, nom: n.nom }, consigne: 'Attention, c’est la clé de fa ! Quelle note chante cet oiseau ?', options: mots(choix(h, n.nom, NOMS, 4)), bon: n.nom, sons: [{ m: n.midi, t: 0, d: 0.9 }],
    aide: pas === 0 ? 'Les deux points de la clé entourent la quatrième ligne : c’est la ligne du <b>fa</b>.' : 'La clé montre le <b>fa</b>, sur la quatrième ligne. Pars de lui et ' + (pas > 0 ? 'monte' : 'descends') + ' de ' + Math.abs(pas) + ' place' + (Math.abs(pas) > 1 ? 's' : '') + ', une ligne, un interligne : tu arrives sur <b>' + n.nom + '</b>.' };
}

/* le point, qui ajoute la moitié ; les doubles croches. Tout est compté en quarts de temps. */
var FIG = { ronde: [16, 'une ronde'], blanche: [8, 'une blanche'], noire: [4, 'une noire'], croche: [2, 'une croche'], double: [1, 'une double croche'], 'blanche.': [12, 'une blanche pointée'], 'noire.': [6, 'une noire pointée'], 'croche.': [3, 'une croche pointée'] };
function quarts(q) { var e = Math.floor(q / 4), r = ['', '¼', '½', '¾'][q % 4]; return (e || !r ? String(e) : '') + r; }
var GROUPES = [['blanche.'], ['noire.'], ['croche.'], ['double'], ['blanche.', 'noire'], ['noire.', 'croche'], ['croche.', 'double'], ['double', 'double'], ['double', 'double', 'double', 'double'], ['noire', 'noire.', 'croche'], ['croche', 'double', 'double'], ['blanche', 'noire.', 'croche'], ['noire.', 'noire.'], ['blanche', 'croche', 'croche'], ['blanche', 'croche.', 'double']];
function pointees(h) {
  var g = tirer(GROUPES, h), q = g.reduce(function (t, f) { return t + FIG[f][0]; }, 0), seul = g.length === 1, l = [1, 2, 3, 4, 6, 8, 12, 16], i = l.indexOf(q), pres = l.slice(Math.max(0, i - 2), i + 3), un = FIG[g[0]][1], t = 0;
  return { cle: g.join(), dessin: { k: 'figures', g: g }, consigne: seul ? 'Combien de temps dure cette note ?' : 'Combien de temps valent ces figures, toutes ensemble ?', options: choix(h, q, pres, 4).map(function (x) { return { v: String(x), t: quarts(x), s: 'temps' }; }), bon: String(q),
    sons: g.map(function (f) { var s = { m: 69, t: t, d: FIG[f][0] * 0.16 - 0.04 }; t += FIG[f][0] * 0.16; return s; }),
    aide: seul ? (g[0] === 'double' ? 'La <b>double croche</b> a deux crochets. Il en faut quatre pour faire 1 temps : elle dure ¼ de temps.' : 'Le <b>point</b> ajoute la moitié de la durée. ' + maj(un.replace(' pointée', '')) + ' vaut ' + quarts(FIG[g[0]][0] * 2 / 3) + ', la moitié vaut ' + quarts(FIG[g[0]][0] / 3) + ' : en tout, ' + quarts(q) + '.')
      : 'Le point ajoute la moitié, la double croche vaut ¼. Compte figure par figure : <b>' + g.map(function (f) { return quarts(FIG[f][0]); }).join(' + ') + ' = ' + quarts(q) + '</b>.' };
}

/* quel chiffrage pour cette mesure ? */
function chiffrage(h) {
  var n = ent(h, 2, 5), g = S.groupe(n, h, true);
  return { cle: n + g.join(), dessin: { k: 'mesure', g: g }, consigne: 'Une seule mesure est écrite. Quel <b>chiffrage</b> faut-il mettre au début ?', options: [2, 3, 4, 5].map(function (x) { return { v: String(x), t: x + '/4', s: x + ' temps' }; }), bon: String(n), sons: [],
    aide: 'Le chiffre du haut dit combien il y a de temps dans la mesure, le 4 du bas dit que l’on compte en noires. Ici : <b>' + g.map(function (f) { return S.FIGURES[f].temps; }).join(' + ') + ' = ' + n + '</b>, donc ' + n + '/4.' };
}

/* les altérations : cinq touches noires, deux noms chacune ; tons et demi-tons */
var NOIRES = [[1, 'do dièse', 'ré bémol', 'do', 'ré'], [3, 'ré dièse', 'mi bémol', 'ré', 'mi'], [6, 'fa dièse', 'sol bémol', 'fa', 'sol'], [8, 'sol dièse', 'la bémol', 'sol', 'la'], [10, 'la dièse', 'si bémol', 'la', 'si']];
function alterations(h) {
  var forme = tirer(['nom', 'nom', 'autre', 'ton'], h), n = tirer(NOIRES, h), k, a, b, demi, autres;
  if (forme === 'ton') {
    k = ent(h, 0, 6); a = NOMS[k]; b = k === 6 ? 'do' : NOMS[k + 1]; demi = k === 2 || k === 6;
    return { cle: 'ton' + k, dessin: { k: 'touches', on: [DEMIS[k], k === 6 ? 12 : DEMIS[k + 1]] }, consigne: 'Entre <b>' + a + '</b> et <b>' + b + '</b>, y a-t-il un ton ou un demi-ton ?', options: [{ v: 'demi', t: 'un demi-ton' }, { v: 'ton', t: 'un ton' }], bon: demi ? 'demi' : 'ton', cout: 2, sons: [{ m: 60 + DEMIS[k], t: 0, d: 0.6 }, { m: 60 + (k === 6 ? 12 : DEMIS[k + 1]), t: 0.7, d: 0.6 }],
      aide: demi ? 'Entre ' + a + ' et ' + b + ', il n’y a pas de touche noire : les deux touches se suivent, c’est un <b>demi-ton</b>.' : 'Entre ' + a + ' et ' + b + ', il y a une touche noire : deux demi-tons, donc <b>un ton</b>.' };
  }
  k = h() < 0.5 ? 1 : 2; a = n[k]; autres = []; NOIRES.forEach(function (x) { if (x !== n) autres.push(x[1], x[2]); });
  autres = melanger(autres, h).slice(0, 3);
  if (forme === 'autre') return { cle: 'autre' + n[0] + k, dessin: { k: 'touches', on: [n[0]], mot: a }, consigne: 'Cette touche s’appelle <b>' + a + '</b>. Quel est son autre nom ?', options: mots(melanger([n[3 - k]].concat(autres), h)), bon: n[3 - k], sons: [{ m: 60 + n[0], t: 0, d: 0.8 }],
    aide: 'Elle est entre ' + n[3] + ' et ' + n[4] + '. Un demi-ton au-dessus de ' + n[3] + ' : <b>' + n[1] + '</b>. Un demi-ton au-dessous de ' + n[4] + ' : <b>' + n[2] + '</b>. C’est la même touche !' };
  return { cle: 'nom' + n[0] + k, dessin: { k: 'touches', on: [n[0]] }, consigne: 'Comment peut s’appeler cette touche noire ?', options: mots(melanger([a].concat(autres), h)), bon: a, sons: [{ m: 60 + n[0], t: 0, d: 0.8 }],
    aide: 'Le <b>dièse</b> monte d’un demi-ton, le <b>bémol</b> descend d’un demi-ton. Cette touche est entre ' + n[3] + ' et ' + n[4] + ' : c’est ' + n[1] + ', ou ' + n[2] + '.' };
}

/* les intervalles : à l'œil, puis à l'oreille */
var INTER = ['', '', 'seconde', 'tierce', 'quarte', 'quinte', 'sixte', 'septième', 'octave'];
function intervalles(h) {
  var n = ent(h, 2, 8), i = ent(h, 0, 11 - n), a = S.NOTES[i], b = S.NOTES[i + n - 1], de = Math.max(2, Math.min(5, n - 1 - ent(h, 0, 1))), l = INTER.slice(de, de + 4);
  return { cle: 'i' + i + n, dessin: { k: 'deux', a: a.id, b: b.id }, consigne: 'Quel <b>intervalle</b> sépare ces deux oiseaux ?', options: mots(l), bon: INTER[n], sons: [{ m: a.midi, t: 0, d: 0.7, qui: 'a' }, { m: b.midi, t: 0.8, d: 0.7, qui: 'b' }],
    aide: 'On compte toutes les notes, la première et la dernière comprises : <b>' + S.NOTES.slice(i, i + n).map(function (x) { return x.nom; }).join(', ') + '</b>. Cela fait ' + n + ' notes : une ' + INTER[n] + '.' };
}
var OUIE = [[2, 'une seconde', 2, 'Deux notes voisines, serrées.'], [4, 'une tierce', 3, 'Elle ouvre « Frère Jacques » : de frè à jac, en sautant une note.'], [7, 'une quinte', 5, 'Un grand saut bien solide, comme au début de « Ah ! vous dirai-je, maman ».'], [12, 'une octave', 8, 'La même note, mais bien plus haut.']];
function ouie(h) {
  var n = tirer(OUIE, h), bas = tirer([60, 62, 65, 67], h), l = OUIE.filter(function (x) { return x === n || Math.abs(OUIE.indexOf(x) - OUIE.indexOf(n)) !== (h() < 0.5 ? 1 : 3); }).slice(0, 4);
  if (l.length < 3) l = OUIE;
  return { cle: 'o' + n[0] + bas, dessin: { k: 'ecoute' }, consigne: 'Écoute les deux notes, l’une après l’autre. Quel <b>intervalle</b> entends-tu ?', options: mots(l.map(function (x) { return x[1]; })), bon: n[1], ecoute: true, demis: n[0], bas: bas, plage: [58, 82],
    sons: [{ m: bas, t: 0, d: 0.8 }, { m: bas + n[0], t: 0.9, d: 0.8 }, { m: bas, t: 2, d: 1.1 }, { m: bas + n[0], t: 2, d: 1.1 }], muet: n[0] + ' demi-tons', aide: 'C’était <b>' + n[1] + '</b>, ' + n[0] + ' demi-tons. ' + n[3] + ' Chante la première note, puis monte jusqu’à la deuxième.' };
}

/* majeur ou mineur ? */
function accords(h) {
  var majeur = h() < 0.5, bas = ent(h, 57, 65), t = majeur ? 4 : 3;
  return { cle: 'a' + majeur + bas, dessin: { k: 'ecoute' }, consigne: 'Écoute les trois notes, puis l’accord. Est-il <b>majeur</b> ou <b>mineur</b> ?', options: [{ v: 'majeur', t: 'majeur', s: 'clair' }, { v: 'mineur', t: 'mineur', s: 'plus sombre' }], bon: majeur ? 'majeur' : 'mineur', cout: 2, ecoute: true, plage: [54, 76],
    sons: [{ m: bas, t: 0, d: 0.5 }, { m: bas + t, t: 0.55, d: 0.5 }, { m: bas + 7, t: 1.1, d: 0.5 }, { m: bas, t: 1.9, d: 1.6, v: 0.6 }, { m: bas + t, t: 1.9, d: 1.6, v: 0.6 }, { m: bas + 7, t: 1.9, d: 1.6, v: 0.6 }], muet: 'de la première note à la deuxième : ' + t + ' demi-tons',
    aide: 'Il était <b>' + (majeur ? 'majeur' : 'mineur') + '</b>. Tout se joue sur la note du milieu : ' + (majeur ? '4 demi-tons au-dessus de la première, le son est clair.' : '3 demi-tons seulement au-dessus de la première, le son est plus sombre.') };
}

/* les armures : les dièses et les bémols écrits à côté de la clé */
var ARMURES = [['d', 1, 'sol majeur'], ['d', 2, 'ré majeur'], ['d', 3, 'la majeur'], ['b', 1, 'fa majeur'], ['b', 2, 'si bémol majeur'], ['b', 3, 'mi bémol majeur'], ['', 0, 'do majeur']];
var PLACES = { d: [8, 5, 9], b: [4, 7, 3] }, ORDRE = { d: ['fa', 'do', 'sol'], b: ['si', 'mi', 'la'] };
function armures(h) {
  var a = tirer(ARMURES, h), l = ORDRE[a[0]] ? ORDRE[a[0]].slice(0, a[1]) : [], mot = a[0] === 'd' ? 'dièse' : 'bémol', forme = a[1] && h() < 0.4 ? 'quoi' : 'gamme', bon, tous;
  if (forme === 'quoi') {
    bon = l.join(' et '); tous = ORDRE[a[0]].slice(0, 3); bon = l.join(', ');
    return { cle: 'q' + a[0] + a[1], dessin: { k: 'armure', t: a[0], n: a[1] }, consigne: 'Dans cette armure, quelles notes sont ' + (a[0] === 'd' ? '<b>dièses</b>' : '<b>bémols</b>') + ' dans tout le morceau ?', options: [tous.slice(0, 1), tous.slice(0, 2), tous.slice(0, 3), a[0] === 'd' ? ['si'] : ['fa']].map(function (x) { return { v: x.join(', '), t: x.join(', ') }; }), bon: bon, sons: [],
      aide: 'Les ' + mot + 's arrivent toujours dans le même ordre : <b>' + tous.join(', ') + '</b>… Ici, il y en a ' + a[1] + ' : ' + bon + '.' };
  }
  return { cle: 'g' + a[0] + a[1], dessin: { k: 'armure', t: a[0], n: a[1] }, consigne: 'Quelle <b>gamme majeure</b> a cette armure ?', options: mots(melanger([a[2]].concat(melanger(ARMURES.filter(function (x) { return x !== a; }), h).slice(0, 3).map(function (x) { return x[2]; })), h)), bon: a[2], sons: [0, 2, 4, 5, 7, 9, 11, 12].map(function (d, i) { return { m: tonique(a[2]) + d, t: i * 0.3, d: 0.28 }; }),
    aide: !a[1] ? 'Ni dièse, ni bémol : c’est la gamme de <b>do majeur</b>, toutes les touches blanches.' : a[0] === 'd' ? 'Prends le dernier dièse, <b>' + l[l.length - 1] + ' dièse</b>, et monte d’un demi-ton : tu trouves <b>' + a[2].split(' ')[0] + '</b>.' : a[1] === 1 ? 'Un seul bémol, le si : c’est <b>fa majeur</b>. Celle-là, on l’apprend par cœur.' : 'Avec des bémols, regarde l’avant-dernier : c’est <b>' + l[l.length - 2] + ' bémol</b>. Il donne son nom à la gamme.' };
}
function tonique(nom) { var p = nom.split(' '), m = 60 + DEMIS[NOMS.indexOf(p[0])] - (p[1] === 'bémol' ? 1 : 0); return m > 67 ? m - 12 : m; }

/* les mots et les signes des partitions : [signe écrit, ce qu'il veut dire, deux autres sens, l'explication] */
var SIGNES = [['p', 'doucement', 'fort', 'vite', '« p » pour <b>piano</b>, qui veut dire doucement en italien.'], ['f', 'fort', 'doucement', 'lentement', '« f » pour <b>forte</b>, qui veut dire fort en italien.'], ['ff', 'très fort', 'un peu fort', 'très vite', 'Deux « f », c’est plus qu’un seul : <b>fortissimo</b>, très fort.'], ['pp', 'tout doucement', 'très lentement', 'très fort', 'Deux « p », c’est plus qu’un seul : <b>pianissimo</b>, tout doucement.'], ['mf', 'un peu fort', 'très fort', 'un peu vite', '« mf » pour <b>mezzo forte</b> : à moitié fort.'],
  ['<', 'de plus en plus fort', 'de plus en plus doux', 'de plus en plus vite', 'Les deux traits s’écartent : le son grandit. C’est un <b>crescendo</b>.'], ['>', 'de plus en plus doux', 'de plus en plus fort', 'de plus en plus lent', 'Les deux traits se rapprochent : le son diminue. C’est un <b>decrescendo</b>.'],
  ['Allegro', 'vite et gaiement', 'lentement', 'doucement', '<b>Allegro</b> veut dire gai en italien : le morceau va vite.'], ['Adagio', 'lentement', 'vite et gaiement', 'fort', '<b>Adagio</b> veut dire à l’aise : on prend son temps.'], ['Andante', 'comme on marche', 'comme on court', 'de plus en plus fort', '<b>Andante</b> veut dire en marchant : ni vite, ni lent.'],
  ['legato', 'en liant les notes', 'en détachant les notes', 'en frappant des mains', '<b>Legato</b> veut dire lié : aucun trou entre les notes.'], ['staccato', 'en détachant les notes', 'en liant les notes', 'en chantant', '<b>Staccato</b> veut dire détaché : des notes courtes, qui sautillent.'], ['da capo', 'reprendre au début', 'jouer plus fort', 'finir tout de suite', '<b>Da capo</b> veut dire depuis la tête : on recommence du début.']];
function signes(h) { var s = tirer(SIGNES, h); return { cle: 's' + s[0], dessin: { k: 'signe', t: s[0] }, consigne: 'Ce signe est écrit sur la partition. Comment faut-il jouer ?', options: mots(melanger(s.slice(1, 4), h)), bon: s[1], sons: [], aide: s[4], large: true }; }

/* ce que les exercices déjà connus ont en plus */
S.OREILLE[4] = [['do', 'mi', 'sol', 'do2'], ['do', 'fa', 'la', 'do2'], ['ré', 'sol', 'si', 'ré2'], ['do', 'ré', 'mi', 'fa'], ['mi', 'fa', 'sol', 'la'], ['sol', 'la', 'si', 'do2'], ['do', 'mi', 'fa', 'la'], ['ré', 'mi', 'sol', 'la']];
S.MELODIES9 = [S.mel('Ah ! vous dirai-je, maman', 'chanson traditionnelle', 'do:n do:n sol:n sol:n | la:n la:n sol:b | fa:n fa:n mi:n mi:n | ré:n ré:n do:b'), S.mel('J’ai du bon tabac', 'chanson traditionnelle', 'do:n ré:n mi:n do:n | ré:b ré:n mi:n | fa:b fa:b | mi:b mi:b'), S.mel('L’hymne à la joie', 'Beethoven, rythme simplifié', 'mi:n mi:n fa:n sol:n | sol:n fa:n mi:n ré:n | do:n do:n ré:n mi:n | mi:n ré:n ré:b'),
  S.mel('Le vent du nord', 'composée pour ce jeu', 'la:c si:c do2:n la:n mi:n | fa:c sol:c la:n fa:n ré:n | mi:n sol:c fa:c mi:n ré:n | do:n mi:n do:b'), S.mel('La course des hirondelles', 'composée pour ce jeu', 'sol:c la:c si:c la:c sol:n ré:n | mi:c fa:c sol:c fa:c mi:n do:n | ré:n sol:n la:c si:c do2:n | si:n sol:n do2:b')];
// quatre notes entre do et do, avec des sauts jusqu'à la quarte
S.dictee9 = function (h) { var i = ent(h, 0, 7), t = [i], pas, essais = 0; while (t.length < 4 && essais++ < 200) { pas = tirer([-3, -2, -1, 1, 2, 3], h); if (i + pas >= 0 && i + pas < 8) { i += pas; t.push(i); } } return t.map(function (k) { return S.NOTES[k].id; }); };

var TOUTES = S.NOTES.map(function (n) { return n.id; });
S.QUESTIONS = { 'cle-de-fa': cleDeFa, pointees: pointees, chiffrage: chiffrage, alterations: alterations, intervalles: intervalles, ouie: ouie, accords: accords, armures: armures, signes: signes };
S.G9 = { noteFa: noteFa, FIG: FIG, quarts: quarts, INTER: INTER, NOIRES: NOIRES, PLACES: PLACES, tonique: tonique };
function etapeQ(id, titre, but, lecon) { return { id: id, titre: titre, type: 'question', p: { id: id }, but: but, lecon: lecon }; }
S.ETAPES[9] = [
  { id: 'tout-lire', titre: 'Toute la portée', type: 'lecture', p: { notes: TOUTES, choix: 4 }, but: 7, lecon: 'Du <b>do</b> grave au <b>fa</b> aigu : onze oiseaux à reconnaître, sans aide. Sur les lignes : mi sol si ré fa. Dans les interlignes : fa la do mi.' },
  etapeQ('pointees', 'Points et doubles croches', 6, 'Un <b>point</b> derrière une note ajoute la moitié de sa durée : une blanche pointée dure 2 + 1 = 3 temps. La <b>double croche</b>, avec ses deux crochets, dure ¼ de temps.'),
  etapeQ('chiffrage', 'Trouver le chiffrage', 5, 'Une valse compte trois temps par mesure : elle s’écrit <b>3/4</b>. En haut, le nombre de temps ; en bas, le 4 veut dire que l’on compte en noires.'),
  { id: 'melodies', titre: 'Mélodies sans aide', type: 'clavier', p: { grands: true }, but: 3, lecon: 'Cinq nouvelles mélodies à lire et à jouer. Cette fois, les touches ne portent plus leur nom : repère-toi grâce aux touches noires.' },
  etapeQ('alterations', 'Dièses et bémols', 6, 'D’une touche à sa voisine, noire ou blanche, il y a un <b>demi-ton</b>. Le <b>dièse</b> monte une note d’un demi-ton, le <b>bémol</b> la descend d’un demi-ton. Une touche noire a donc deux noms !'),
  etapeQ('intervalles', 'Les intervalles', 6, 'Un <b>intervalle</b> est la distance entre deux notes. On compte toutes les notes, la première et la dernière comprises : do, ré, mi, cela fait trois, donc une <b>tierce</b>.'),
  etapeQ('cle-de-fa', 'La clé de fa', 6, 'Les sons graves, ceux de la main gauche du piano ou du violoncelle, s’écrivent en <b>clé de fa</b>. Ses deux points entourent la quatrième ligne : c’est la ligne du <b>fa</b>.'),
  { id: 'oreille-4', titre: 'À l’oreille : quatre oiseaux', type: 'oreille', p: { n: 4 }, but: 5, lecon: 'Quatre oiseaux se présentent, puis l’un d’eux chante derrière le nuage. Rechante la présentation dans ta tête pour le retrouver.' },
  etapeQ('signes', 'Les signes des musiciens', 6, 'Les notes disent quoi jouer ; les <b>signes</b> disent comment : fort ou doux, vite ou lent, lié ou détaché. Beaucoup viennent de l’italien.'),
  { id: 'dictee-4', titre: 'La dictée de quatre notes', type: 'dictee', p: { n: 4 }, but: 3, lecon: 'Quatre notes à écrire, avec des sauts. Écoute d’abord si le chant <b>monte</b> ou <b>descend</b>, puis si le saut est petit ou grand.' },
  etapeQ('ouie', 'Les intervalles à l’oreille', 6, 'Écoute la distance entre deux notes. La <b>seconde</b> est toute serrée, la <b>tierce</b> est douce, la <b>quinte</b> est large, l’<b>octave</b> donne la même note, plus haut.'),
  etapeQ('accords', 'Majeur ou mineur ?', 6, 'Trois notes ensemble forment un <b>accord</b>. En majeur, il sonne clair ; en mineur, plus sombre. Seule la note du milieu change, d’un demi-ton.'),
  etapeQ('armures', 'Les armures', 6, 'Au début de la portée, des dièses ou des bémols forment l’<b>armure</b> : ils valent pour tout le morceau, et ils disent dans quelle gamme on joue.')
];
if (typeof module !== 'undefined' && module.exports) module.exports = S;
})(typeof window !== 'undefined' ? window : this);
