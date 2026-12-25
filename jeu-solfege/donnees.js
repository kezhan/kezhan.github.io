// Les oiseaux sur le fil : la théorie et les étapes. Tout ce qui est « vrai ou faux » en musique est ici,
// pour que verifier.js puisse le relire sans ouvrir le jeu (node verifier.js).
(function (racine) {
'use strict';

/* ───────────── les notes ─────────────
   pos : la place sur la portée en clé de sol, 0 = première ligne (celle du bas), +1 à chaque demi-interligne.
         pair = sur une ligne, impair = dans un interligne ; -2 = la petite ligne supplémentaire du do grave.
   midi : la hauteur ; le la du deuxième interligne (la3 en France) est le midi 69 = 440 Hz. */
var LA = 440, MIDI_LA = 69;
var GAMME = [['do', 0], ['ré', 2], ['mi', 4], ['fa', 5], ['sol', 7], ['la', 9], ['si', 11]];
var NOTES = [], PAR_ID = {};
for (var o = 0; o < 2; o++) GAMME.forEach(function (d, i) {
  if (o === 1 && i > 3) return;                         // on s'arrête au fa de la cinquième ligne
  var n = { id: d[0] + (o ? '2' : ''), nom: d[0], long: d[0] + (d[0] === 'do' ? (o ? ' aigu' : ' grave') : o ? ' aigu' : ''), pos: i + 7 * o - 2, midi: 60 + 12 * o + d[1] };
  NOTES.push(n); PAR_ID[n.id] = n;
});
function freq(midi) { return LA * Math.pow(2, (midi - MIDI_LA) / 12); }
function ordinal(n, f) { return n === 1 ? (f ? 'première' : 'premier') : ['', '', 'deuxième', 'troisième', 'quatrième', 'cinquième'][n]; }
// où est une place : { genre: 'ligne' | 'interligne' | 'sous' | 'supp', n, texte }
function lieu(pos) {
  if (pos === -2) return { genre: 'supp', n: 0, texte: 'sur une petite ligne supplémentaire, sous la portée' };
  if (pos === -1) return { genre: 'sous', n: 0, texte: 'juste sous la première ligne' };
  if (pos % 2 === 0) return { genre: 'ligne', n: pos / 2 + 1, texte: 'sur la ' + ordinal(pos / 2 + 1, true) + ' ligne' };
  return { genre: 'interligne', n: (pos + 1) / 2, texte: 'dans le ' + ordinal((pos + 1) / 2) + ' interligne' };
}
var ASTUCES = {
  'do': 'Le <b>do</b> grave a sa petite ligne à lui, sous la portée.',
  'ré': 'Le <b>ré</b> se suspend juste sous la première ligne.',
  'mi': 'Le <b>mi</b> est sur la première ligne, celle du bas.',
  'fa': 'Le <b>fa</b> est dans le premier interligne, juste sous le sol.',
  'sol': 'Le <b>sol</b> est sur la deuxième ligne, celle que la clé de sol entoure.',
  'la': 'Le <b>la</b> est dans le deuxième interligne, juste au-dessus du sol.',
  'si': 'Le <b>si</b> est sur la troisième ligne, au milieu de la portée.',
  'do2': 'Le <b>do</b> aigu est dans le troisième interligne.',
  'ré2': 'Le <b>ré</b> aigu est sur la quatrième ligne.',
  'mi2': 'Le <b>mi</b> aigu est dans le quatrième interligne.',
  'fa2': 'Le <b>fa</b> aigu est sur la cinquième ligne, tout en haut.'
};
// les trois oiseaux de couleur des petits
var COULEURS = { 'do': '#e9503f', 'ré': '#f39a2b', 'mi': '#f4cf3a' };

/* ───────────── les durées, dans une mesure où la noire vaut un temps ───────────── */
var FIGURES = {
  ronde: { temps: 4, nom: 'ronde', une: 'une ronde', regle: 'La <b>ronde</b> a la tête vide et pas de hampe. Elle dure <b>4 temps</b> : toute une mesure à quatre temps.' },
  blanche: { temps: 2, nom: 'blanche', une: 'une blanche', regle: 'La <b>blanche</b> a la tête vide et une hampe (sa queue). Elle dure <b>2 temps</b>.' },
  noire: { temps: 1, nom: 'noire', une: 'une noire', regle: 'La <b>noire</b> a la tête pleine et une hampe. Elle dure <b>1 temps</b>.' },
  croche: { temps: 0.5, nom: 'croche', une: 'une croche', regle: 'La <b>croche</b> a la tête pleine, une hampe et un crochet. Elle dure <b>un demi-temps</b> : il en faut deux pour faire 1 temps.' },
  croches: { temps: 1, nom: 'deux croches', une: 'deux croches', regle: '<b>Deux croches</b> attachées par une barre durent <b>1 temps</b> à elles deux : un demi-temps chacune.' },
  soupir: { temps: 1, silence: true, nom: 'soupir', une: 'un soupir', regle: 'Le <b>soupir</b> est un silence de <b>1 temps</b>, comme une noire.' },
  demipause: { temps: 2, silence: true, nom: 'demi-pause', une: 'une demi-pause', regle: 'La <b>demi-pause</b> est posée sur la troisième ligne, comme un chapeau. C’est un silence de <b>2 temps</b>, comme une blanche.' },
  pause: { temps: 4, silence: true, nom: 'pause', une: 'une pause', regle: 'La <b>pause</b> est accrochée sous la quatrième ligne. C’est un silence de <b>4 temps</b>, comme une ronde.' }
};
var TEMPS_MESURE = 4;
function temps(liste) { return liste.reduce(function (t, x) { return t + FIGURES[x.f || x].temps; }, 0); }

/* ───────────── les mélodies du clavier : quatre mesures à quatre temps, de do à do ───────────── */
function mel(titre, origine, texte) {
  return { titre: titre, origine: origine, mesures: texte.split('|').map(function (m) {
    return m.trim().split(/\s+/).map(function (x) { var p = x.split(':'); return { n: p[0], f: { r: 'ronde', b: 'blanche', n: 'noire', c: 'croche' }[p[1]] }; });
  }) };
}
var MELODIES = [
  mel('Au clair de la lune', 'chanson traditionnelle', 'do:n do:n do:n ré:n | mi:b ré:b | do:n mi:n ré:n ré:n | do:r'),
  mel('Frère Jacques', 'chanson traditionnelle', 'do:n ré:n mi:n do:n | do:n ré:n mi:n do:n | mi:n fa:n sol:b | mi:n fa:n sol:b'),
  mel('Le réveil des moineaux', 'composée pour ce jeu', 'sol:n mi:n sol:n mi:n | la:n sol:n fa:b | mi:n ré:n mi:n fa:n | sol:b do:b'),
  mel('La balançoire', 'composée pour ce jeu', 'do:n mi:n sol:b | la:n sol:n mi:b | fa:n ré:n mi:n do:n | ré:b do:b'),
  mel('Le petit vol', 'composée pour ce jeu', 'mi:c fa:c sol:n sol:n mi:n | fa:c sol:c la:n la:b | sol:n fa:n mi:n ré:n | do:r'),
  mel('L’échelle du matin', 'composée pour ce jeu', 'do:n ré:n mi:n fa:n | sol:b sol:b | la:n si:n do2:b | sol:n mi:n do:b')
];

/* ───────────── les rythmes du pic-vert (4 ans) : l'écart, en temps, entre un coup et le suivant ───────────── */
var RYTHMES = {
  reguliers: [[1], [1, 1], [1, 1, 1]],                                         // 2, 3 ou 4 coups bien réguliers
  longscourts: [[1, 0.5], [0.5, 1], [1, 0.5, 0.5], [0.5, 0.5, 1], [0.5, 1, 1]]   // des longs et des courts
};
// L'écho d'un enfant : même nombre de coups, et chaque écart du bon côté (long ou court) par rapport au plus long.
var SEUIL_LONG = 0.72;
function juger(modele, ecarts) {
  if (ecarts.length !== modele.length) return { ok: false, nombre: true };
  var mm = Math.max.apply(null, modele), me = Math.max.apply(null, ecarts), contraste = modele.some(function (x) { return x < mm; });
  var ok = modele.every(function (x, i) { var r = ecarts[i] / me; return x === mm ? r >= (contraste ? SEUIL_LONG : 0.5) : r < SEUIL_LONG; });
  return { ok: ok, nombre: false };
}

/* ───────────── tirages (hasard fourni : on peut les rejouer dans verifier.js) ───────────── */
function tirer(t, h) { return t[Math.floor(h() * t.length)]; }
function melanger(t, h) { var a = t.slice(), i, j, x; for (i = a.length - 1; i > 0; i--) { j = Math.floor(h() * (i + 1)); x = a[i]; a[i] = a[j]; a[j] = x; } return a; }
// des figures qui font exactement « total » temps (2 à 5 figures)
function groupe(total, h, silences) {
  var choix = ['noire', 'noire', 'blanche', 'croches', 'ronde'].concat(silences ? ['soupir', 'demipause'] : []), g, reste, f, essais = 0;
  do {
    g = []; reste = total;
    while (reste > 0 && g.length < 6) { f = tirer(choix, h); if (FIGURES[f].temps <= reste) { g.push(f); reste -= FIGURES[f].temps; } }
  } while ((reste > 0 || g.length < 2 || g.length > 5 || g.every(function (x) { return FIGURES[x].silence; })) && ++essais < 200);
  return g;
}
var FAMILLES = [['noire', 'blanche', 'ronde'], ['croches', 'blanche', 'ronde'], ['soupir', 'demipause', 'pause']];
// une mesure à quatre temps avec un trou, et trois figures dont une seule la complète
function completer(h) {
  var m, i, essais = 0;
  do { m = groupe(TEMPS_MESURE, h, true); i = Math.floor(h() * m.length); } while (FIGURES[m[i]].temps > 2 && ++essais < 200);
  var manque = FIGURES[m[i]].temps, fam = tirer(FAMILLES, h);
  var reste = m.slice(); reste.splice(i, 1);
  return { avant: m.slice(0, i), apres: m.slice(i + 1), manque: manque, deja: temps(reste), options: melanger(fam, h), bonne: fam.filter(function (f) { return FIGURES[f].temps === manque; })[0] };
}
// trois notes à écrire : d'abord par notes voisines en partant de do, puis avec de petits sauts
var DICTEE = ['do', 'ré', 'mi', 'fa', 'sol'];
function dictee(h, niveau) {
  var i = niveau ? Math.floor(h() * 5) : 0, t = [i], pas, essais = 0;
  while (t.length < 3 && essais++ < 200) {
    pas = niveau ? tirer([-2, -1, 1, 2], h) : tirer([-1, 1, 1], h);
    if (i + pas >= 0 && i + pas < 5) { i += pas; t.push(i); }
  }
  return t.map(function (k) { return DICTEE[k]; });
}
// les groupes d'oiseaux à reconnaître à l'oreille : d'abord très éloignés, puis plus proches
var OREILLE = {
  2: [['do', 'do2'], ['do', 'sol'], ['mi', 'do2'], ['do', 'mi'], ['sol', 'do2'], ['ré', 'la'], ['fa', 'la'], ['mi', 'sol']],
  3: [['do', 'sol', 'do2'], ['do', 'mi', 'sol'], ['mi', 'sol', 'do2'], ['do', 'fa', 'la'], ['ré', 'sol', 'si'], ['do', 'ré', 'mi'], ['mi', 'fa', 'sol'], ['fa', 'sol', 'la']]
};

/* ───────────── les étapes ───────────── */
var ETAPES = {
  4: [
    { id: 'aigu-grave', titre: 'Aigu ou grave ?', type: 'ecoute', p: { q: 'hauteur' }, but: 5,
      lecon: 'Un oiseau chante, caché dans le buisson. Un chant <b>aigu</b> est tout fin, tout en haut. Un chant <b>grave</b> est gros, tout en bas.' },
    { id: 'fort-doux', titre: 'Fort ou doux ?', type: 'ecoute', p: { q: 'nuance' }, but: 5,
      lecon: 'L’oiseau peut chanter <b>fort</b>, à pleine voix, ou tout <b>doux</b>, comme un secret.' },
    { id: 'long-court', titre: 'Long ou court ?', type: 'ecoute', p: { q: 'duree' }, but: 5,
      lecon: 'Un son <b>long</b> dure longtemps. Un son <b>court</b> s’arrête tout de suite.' },
    { id: 'monte-descend', titre: 'Ça monte ou ça descend ?', type: 'ecoute', p: { q: 'sens' }, but: 5,
      lecon: 'Quand le chant <b>monte</b>, il grimpe comme sur un escalier. Quand il <b>descend</b>, il redescend les marches.' },
    { id: 'meme-note', titre: 'Le même chant', type: 'meme', but: 3,
      lecon: 'Touche l’oiseau à la couronne pour l’écouter. Puis écoute les trois autres : lequel chante <b>la même note</b> ?' },
    { id: 'echo', titre: 'L’écho du pic-vert', type: 'echo', p: { motifs: 'reguliers' }, but: 3,
      lecon: 'Le pic-vert frappe sur son arbre. Écoute, puis frappe <b>pareil</b> sur le tambour.' },
    { id: 'do-re-mi', titre: 'Do, ré, mi', type: 'noms', but: 4,
      lecon: 'Voici trois oiseaux. Ils s’appellent <b>do</b>, <b>ré</b> et <b>mi</b>. Do est en bas, mi est en haut.' },
    { id: 'chanson', titre: 'La chanson des trois oiseaux', type: 'simon', but: 3,
      lecon: 'Do, ré et mi chantent une petite chanson. Écoute, puis touche les oiseaux <b>dans le même ordre</b>.' },
    { id: 'echo-long-court', titre: 'L’écho long et court', type: 'echo', p: { motifs: 'longscourts' }, but: 3,
      lecon: 'Maintenant, après un coup, le pic-vert attend tantôt <b>longtemps</b>, tantôt <b>très peu</b>. Écoute bien, puis frappe pareil.' },
    { id: 'concert', titre: 'Le grand concert', type: 'ecoute', p: { q: 'tout' }, but: 5,
      lecon: 'C’est le grand concert ! Aigu ou grave, fort ou doux, long ou court : écoute bien chaque chant.' }
  ],
  7: [
    { id: 'portee', titre: 'La portée', type: 'portee', but: 5,
      lecon: 'Les cinq fils forment une <b>portée</b> : 5 lignes et, entre elles, 4 interlignes. On les compte toujours <b>de bas en haut</b>. Un oiseau se pose sur une ligne ou se blottit dans un interligne.' },
    { id: 'cle-de-sol', titre: 'La clé de sol', type: 'lecture', p: { notes: ['fa', 'sol', 'la'], choix: 3 }, but: 5,
      lecon: 'Au début de la portée, la <b>clé de sol</b> s’enroule autour de la deuxième ligne. Un oiseau posé sur cette ligne chante <b>sol</b>. Juste en dessous, c’est <b>fa</b> ; juste au-dessus, c’est <b>la</b>.' },
    { id: 'do-re-mi', titre: 'Do, ré, mi', type: 'lecture', p: { notes: ['do', 'ré', 'mi'], choix: 3 }, but: 5,
      lecon: 'Tout en bas, le <b>do</b> a sa petite ligne à lui, sous la portée. Le <b>ré</b> se suspend sous la première ligne. Le <b>mi</b> est posé dessus.' },
    { id: 'gamme', titre: 'De do à do', type: 'lecture', p: { notes: ['do', 'ré', 'mi', 'fa', 'sol', 'la', 'si', 'do2'], choix: 4 }, but: 6,
      lecon: 'Les notes montent comme une échelle, une ligne, un interligne, une ligne… <b>do ré mi fa sol la si do</b>. Astuce : dans les interlignes, de bas en haut, on lit <b>fa la do mi</b>.' },
    { id: 'pose', titre: 'Pose la note', type: 'pose', p: { notes: ['do', 'ré', 'mi', 'fa', 'sol', 'la', 'si', 'do2'] }, but: 5,
      lecon: 'À toi d’écrire ! Touche la portée ou les flèches pour déplacer l’oiseau, puis valide. Sur les lignes, de bas en haut : <b>mi sol si ré fa</b>.' },
    { id: 'oreille-2', titre: 'À l’oreille : deux oiseaux', type: 'oreille', p: { n: 2 }, but: 5,
      lecon: 'Plus un oiseau est haut sur la portée, plus son chant est <b>aigu</b>. Deux oiseaux se présentent, puis l’un d’eux chante derrière le nuage : lequel ?' },
    { id: 'oreille-3', titre: 'À l’oreille : trois oiseaux', type: 'oreille', p: { n: 3 }, but: 5,
      lecon: 'Même jeu avec trois oiseaux. Écoute bien leur présentation et compare avec le chant mystère.' },
    { id: 'durees', titre: 'Les durées', type: 'figures', p: { silences: false }, but: 5,
      lecon: 'La forme d’une note dit combien de temps elle dure. La <b>noire</b> vaut 1 temps. La <b>blanche</b> en vaut 2 et la <b>ronde</b> 4. La <b>croche</b> ne vaut qu’un demi-temps : deux croches font 1 temps.' },
    { id: 'silences', titre: 'Les silences', type: 'figures', p: { silences: true }, but: 5,
      lecon: 'En musique, on écrit aussi le silence. <b>Soupir</b> : 1 temps. <b>Demi-pause</b>, posée sur la troisième ligne : 2 temps. <b>Pause</b>, accrochée sous la quatrième ligne : 4 temps.' },
    { id: 'compter', titre: 'Compter les temps', type: 'compter', but: 5,
      lecon: 'La musique est rangée dans des <b>mesures</b>, séparées par des barres. Le chiffrage <b>4/4</b> annonce des mesures à quatre temps : chaque mesure contient exactement 4 temps.' },
    { id: 'completer', titre: 'Compléter la mesure', type: 'completer', but: 5,
      lecon: 'Il manque une figure dans la mesure. Compte les temps déjà écrits, puis choisis la figure qui complète pour arriver à <b>4 temps</b>.' },
    { id: 'melodie', titre: 'La mélodie au clavier', type: 'clavier', but: 3,
      lecon: 'Lis la mélodie et joue-la sur le clavier. Le <b>do</b> est la touche blanche juste à gauche des deux touches noires. Ensuite viennent ré, mi, fa, sol, la, si, et de nouveau do.' },
    { id: 'dictee', titre: 'La dictée de trois notes', type: 'dictee', but: 3,
      lecon: 'Écoute trois notes, puis écris-les en posant trois oiseaux sur la portée. Tu peux réécouter autant que tu veux, et chaque oiseau posé chante sa note.' }
  ]
};

var S = { LA: LA, NOTES: NOTES, PAR_ID: PAR_ID, freq: freq, lieu: lieu, ordinal: ordinal, ASTUCES: ASTUCES, COULEURS: COULEURS, FIGURES: FIGURES, TEMPS_MESURE: TEMPS_MESURE, temps: temps,
  mel: mel, MELODIES: MELODIES, RYTHMES: RYTHMES, SEUIL_LONG: SEUIL_LONG, juger: juger, tirer: tirer, melanger: melanger, groupe: groupe, FAMILLES: FAMILLES, completer: completer,
  DICTEE: DICTEE, dictee: dictee, OREILLE: OREILLE, ETAPES: ETAPES };
if (typeof module !== 'undefined' && module.exports) module.exports = S; else racine.Solfege = S;
})(typeof window !== 'undefined' ? window : this);
