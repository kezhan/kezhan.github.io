/* Le carnet de musique, sans l'écran : instruments, notes, clés, conseils, questions du professeur, règle du tempo, hauteur d'un son.
 * Relu par verifier.js. Une note écrite se nomme par son rang et son altération : « 28 » est le do du milieu du piano, « 31# » un fa dièse, « 34b » un si bémol
 * (7 rangs par octave). « ecart » d'un instrument : ce qu'on entend moins ce qui est écrit, en demi-tons. Sources : outils-jeux/sources.md. */
(function (R) {
  'use strict';
  var NOMS = ['do', 'ré', 'mi', 'fa', 'sol', 'la', 'si'], DEMIS = [0, 2, 4, 5, 7, 9, 11];
  var CLES = { sol: { nom: 'clé de sol', bas: 30 }, fa: { nom: 'clé de fa', bas: 18 }, ut: { nom: 'clé d’ut', bas: 24 } };      // bas : le rang de la première ligne

  // cordes : hauteurs MIDI des cordes à vide, de la plus grave à la plus aiguë. reperes : note à jouer (écrite) et hauteur entendue.
  var LA = { nom: 'la', midi: 69 };
  var INSTRUMENTS = [
    { id: 'piano', nom: 'Le piano', cle: 'sol', ecart: 0, notes: '28 29 30 31 32', son: 'pince', famille: 'clavier' },
    { id: 'violon', nom: 'Le violon', cle: 'sol', ecart: 0, notes: '29 30 31# 32 33', son: 'corde', cordes: [55, 62, 69, 76], famille: 'archet' },
    { id: 'alto', nom: 'L’alto', cle: 'ut', ecart: 0, notes: '29 30 31# 32 33', son: 'corde', cordes: [48, 55, 62, 69], famille: 'archet' },
    { id: 'violoncelle', nom: 'Le violoncelle', cle: 'fa', ecart: 0, notes: '22 23 24# 25 26', son: 'corde', cordes: [36, 43, 50, 57], famille: 'archet' },
    { id: 'guitare', nom: 'La guitare', cle: 'sol', ecart: -12, notes: '34 35 36 37 38', son: 'pince', cordes: [40, 45, 50, 55, 59, 64], famille: 'pince' },
    { id: 'ukulele', nom: 'Le ukulélé', cle: 'sol', ecart: 0, notes: '28 30 31 32 33', son: 'pince', cordes: [67, 60, 64, 69], famille: 'pince' },
    { id: 'flute', nom: 'La flûte traversière', cle: 'sol', ecart: 0, notes: '32 33 34 35', son: 'vent', reperes: [LA], famille: 'vent' },
    { id: 'bec', nom: 'La flûte à bec', cle: 'sol', ecart: 12, notes: '32 33 34 35', son: 'vent', reperes: [{ nom: 'la', midi: 81 }], famille: 'vent' },
    { id: 'clarinette', nom: 'La clarinette', cle: 'sol', ecart: -2, notes: '28 29 30 31 32', son: 'vent', reperes: [{ nom: 'ton si', midi: 69 }, { nom: 'ton do', midi: 70 }], famille: 'vent' },
    { id: 'saxophone', nom: 'Le saxophone alto', cle: 'sol', ecart: -9, notes: '32 33 34 35', son: 'vent', reperes: [{ nom: 'ton fa dièse', midi: 69 }, { nom: 'ton sol', midi: 70 }], famille: 'vent' },
    { id: 'trompette', nom: 'La trompette', cle: 'sol', ecart: -2, notes: '28 29 30 31 32', son: 'vent', reperes: [{ nom: 'ton si', midi: 69 }, { nom: 'ton do', midi: 70 }], famille: 'vent' },
    { id: 'batterie', nom: 'Les percussions', cle: 'sol', ecart: 0, notes: '28 29 30 31 32', son: 'pince', famille: 'frappe' },
    { id: 'voix', nom: 'Ma voix', cle: 'sol', ecart: 0, notes: '28 29 30 31 32', son: 'vent', reperes: [LA], famille: 'voix' },
    { id: 'autre', nom: 'Un autre', cle: 'sol', ecart: 0, notes: '28 29 30 31 32', son: 'pince', reperes: [LA], famille: 'autre' }
  ];
  function instrument(id) { return INSTRUMENTS.filter(function (i) { return i.id === id; })[0] || INSTRUMENTS[0]; }

  /* ---------- les notes ---------- */
  function note(id) {
    var m = /^(\d{1,2})([#b]?)$/.exec(String(id)); if (!m) return null; var n = +m[1], k = n % 7; if (n < 14 || n > 48) return null;
    return { id: id, n: n, alt: m[2], nom: NOMS[k] + (m[2] === '#' ? ' dièse' : m[2] === 'b' ? ' bémol' : ''), court: NOMS[k], midi: 12 * (Math.floor(n / 7) + 1) + DEMIS[k] + (m[2] === '#' ? 1 : m[2] === 'b' ? -1 : 0) };
  }
  function place(n, cle) { return n - CLES[cle].bas; }      // 0 : première ligne, 1 : premier interligne…
  function hz(m) { return 440 * Math.pow(2, (m - 69) / 12); }
  function ordinal(k, f) { return k === 1 ? (f ? 'première' : 'premier') : ['', '', 'deuxième', 'troisième', 'quatrième', 'cinquième'][k]; }
  function lieu(p) {
    if (p === -1) return 'juste sous la portée'; if (p === 9) return 'juste au-dessus de la portée';
    if (p < 0 || p > 8) return p < 0 ? 'sous la portée, avec une petite ligne en plus' : 'au-dessus de la portée, avec une petite ligne en plus';
    return p % 2 ? 'dans le ' + ordinal((p + 1) / 2) + ' interligne' : 'sur la ' + ordinal(p / 2 + 1, true) + ' ligne';
  }
  // le chemin pour retrouver une note : on part de la note que montre la clé, et on compte
  function chemin(x, cle) {
    var d = { sol: 32, fa: 24, ut: 28 }[cle], l = [], i, s = x.n > d ? 1 : -1, nom = { sol: 'La clé de sol montre le sol, sur la deuxième ligne', fa: 'La clé de fa montre le fa, sur la quatrième ligne', ut: 'La clé d’ut montre le do, sur la troisième ligne' }[cle];
    if (x.n === d) return nom + '. C’est elle !'; for (i = d; i !== x.n + s; i += s) l.push(NOMS[((i % 7) + 7) % 7]);
    return nom + '. ' + (s > 0 ? 'Monte' : 'Descends') + ' un cran à la fois : ' + l.join(', ') + '.' + (x.alt ? ' Et avec ' + (x.alt === '#' ? 'le dièse, un demi-ton plus haut' : 'le bémol, un demi-ton plus bas') + '.' : '');
  }
  // pour chanter, la note vient dans l'octave du milieu, facile pour une voix d'enfant
  function chantable(m) { while (m < 60) m += 12; while (m > 71) m -= 12; return m; }
  // une petite phrase à répéter : elle part et revient sur la première note, sans grand saut
  function phrase(notes, long, hasard) {
    var h = hasard || Math.random, l = notes.map(function (x) { return chantable(note(x).midi); }).filter(function (m, i, t) { return t.indexOf(m) === i; }).sort(function (a, b) { return a - b; }), k = 0, r = [l[0]];
    while (r.length < long - 1) { var pas = l.length < 2 ? 0 : (h() < 0.5 ? -1 : 1) * (h() < 0.25 ? 2 : 1), v = Math.max(0, Math.min(l.length - 1, k + pas)); if (v === k && l.length > 1) v = k ? k - 1 : 1; k = v; r.push(l[k]); }
    r.push(l[l.length > 1 && k === 0 ? 1 : 0]); return r;
  }
  // un rythme de quatre temps : 1 une noire, 2 deux croches, 0 un silence (un seul, jamais au début)
  function rythme(hasard, grand) { var h = hasard || Math.random, r = [1], i; for (i = 1; i < 4; i++) { var x = h(); r.push(x < 0.45 ? 1 : x < 0.8 || !grand ? 2 : 0); } var z = r.indexOf(0); r = r.map(function (x, k) { return x === 0 && k !== z ? 1 : x; }); if (r.indexOf(2) < 0) r[z === 2 ? 1 : 2] = 2; return r; }

  /* ---------- le tempo ---------- */
  var BPM_MIN = 40, BPM_MAX = 208;
  function borne(b) { return Math.max(BPM_MIN, Math.min(BPM_MAX, Math.round(b))); }
  // l'allure en mots de tous les jours : les livres ne donnent pas tous les mêmes chiffres aux mots italiens
  function allure(b) { return b < 60 ? 'très lent, comme une tortue' : b < 80 ? 'lent, comme un promeneur' : b < 112 ? 'tranquille, comme quelqu’un qui marche' : b < 144 ? 'vif, comme un petit trot' : 'très vite, comme un lapin'; }
  function tapes(t) { var l = [], i; for (i = 1; i < t.length; i++) l.push(t[i] - t[i - 1]); l = l.slice(-4).sort(function (a, b) { return a - b; }); if (l.length < 3) return 0; var m = Math.floor(l.length / 2), x = l.length % 2 ? l[m] : (l[m - 1] + l[m]) / 2; return borne(60000 / x); }
  /* Le petit escargot. avis : 2 sans faute, 1 une petite faute, 0 difficile. On n'accélère qu'après deux fois sans faute de suite ; difficile : on ralentit. */
  function suiteTempo(b, avis, bonnes, but) {
    if (avis === 2) { bonnes++; if (bonnes >= 2) return { bpm: Math.max(b, Math.min(but, borne(b + Math.max(3, b * 0.06)))), bonnes: 0 }; return { bpm: b, bonnes: bonnes }; }
    return { bpm: avis === 1 ? b : borne(b * 0.85), bonnes: 0 };
  }
  // le geste du chef, main droite, comme on le voit soi-même : où arrive la main à chaque temps
  var GESTES = { 2: [[0, 1], [0, -1]], 3: [[0, 1], [1, 0], [0, -1]], 4: [[0, 1], [-1, 0], [1, 0], [0, -1]] };
  var GESTES_DITS = { 2: 'En bas, en haut.', 3: 'En bas, à droite, en haut.', 4: 'En bas, à gauche, à droite, en haut.' };

  /* ---------- la hauteur d'un son (YIN) : rend une fréquence, ou 0 si ce n'est pas une note claire ---------- */
  function hauteur(son, taux) {
    function chercher(x, t, max) {
      var n = Math.min(1024, x.length - max - 2), min = Math.max(2, Math.floor(t / 2200)), c = new Float32Array(max + 2), somme = 0, i, k, s, d; if (n < 256) return 0; c[0] = 1;
      for (k = 1; k <= max + 1; k++) { s = 0; for (i = 0; i < n; i++) { d = x[i] - x[i + k]; s += d * d; } somme += s; c[k] = somme ? s * k / somme : 1; }
      for (k = min; k <= max; k++) if (c[k] < 0.15) { while (k < max && c[k + 1] < c[k]) k++; var q = c[k - 1] + c[k + 1] - 2 * c[k]; return t / (k + (q ? (c[k - 1] - c[k + 1]) / (2 * q) : 0)); }
      return 0;
    }
    var e = 0, i, m = son.length >> 1, y; for (i = 0; i < son.length; i++) e += son[i] * son[i]; if (Math.sqrt(e / son.length) < 0.006) return 0;
    y = new Float32Array(m); for (i = 0; i < m; i++) y[i] = (son[2 * i] + son[2 * i + 1]) / 2;
    var f = chercher(y, taux / 2, Math.ceil(taux / 2 / 60)); if (f > 300) f = chercher(son, taux, Math.ceil(taux / 280)) || f; return f;
  }
  function ecartCents(f, midi) { return 1200 * Math.log(f / hz(midi)) / Math.LN2; }
  function verdict(c, large) { var a = Math.abs(c); return a <= large ? 'juste' : a > 250 ? 'loin' : c < 0 ? 'bas' : 'haut'; }

  /* ---------- un seul point à la fois ---------- */
  var POINTS = [
    { id: 'notes', nom: 'Les bonnes notes', dit: 'Les bonnes notes', conseil: 'Dis le nom de la note avant de la jouer.', essais: ['Joue seulement les deux notes difficiles, l’une après l’autre.', 'Arrête-toi juste avant la note difficile, prépare-toi, puis joue-la.', 'Chante le passage avec le nom des notes, puis joue-le.'] },
    { id: 'rythme', nom: 'Le rythme', dit: 'Le rythme', conseil: 'Frappe le rythme dans tes mains avant de le jouer.', essais: ['Frappe le passage dans tes mains, puis joue-le.', 'Compte les temps tout haut pendant que tu joues.', 'Joue tout le passage sur une seule note, pour ne penser qu’au rythme.'] },
    { id: 'lent', nom: 'Jouer lentement', dit: 'Jouer lentement', conseil: 'Assez lentement pour ne pas te tromper.', essais: ['Joue encore plus lentement que tu n’en as envie.', 'Laisse le temps à tes doigts d’arriver avant la note.', 'Joue les yeux fermés, très lentement.'] },
    { id: 'son', nom: 'Un beau son', dit: 'Un beau son', conseil: 'Écoute le début, le milieu et la fin de chaque note.', essais: ['Joue une seule note, la plus belle possible. Puis le passage.', 'Joue doucement, sans que le son tremble.', 'Écoute la fin de ta note : elle s’éteint ou elle se casse ?'] },
    { id: 'corps', nom: 'Bien se tenir', dit: 'Bien se tenir', conseil: 'Les épaules basses, les mains souples. Si ça fait mal, on s’arrête et on le dit.', essais: ['Souffle, laisse tomber tes épaules, puis joue.', 'Joue devant un miroir et regarde tes mains.', 'Secoue doucement tes mains, puis recommence.'] },
    { id: 'suite', nom: 'Ne pas s’arrêter', dit: 'Ne pas s’arrêter', conseil: 'Une fausse note ? Continue, comme au concert.', essais: ['Joue du début à la fin sans t’arrêter, même si tu te trompes.', 'Commence deux notes avant l’endroit où tu t’arrêtes.', 'Joue la fin d’abord, puis ajoute ce qui vient avant.'] },
    { id: 'nuances', nom: 'Fort et doux', dit: 'Fort et doux', conseil: 'Choisis où c’est fort, et où c’est doux.', essais: ['Joue le passage une fois très doux, une fois fort.', 'Commence tout doux et grandis peu à peu.', 'Joue comme si quelqu’un dormait à côté.'] },
    { id: 'coeur', nom: 'Savoir par cœur', dit: 'Savoir par cœur', conseil: 'Apprends un petit morceau à la fois.', essais: ['Regarde deux mesures, cache-les, joue-les.', 'Joue dans ta tête, sans instrument, puis pour de vrai.', 'Commence par la fin : on la connaît souvent moins bien.'] }
  ];
  // [question, âge du niveau à partir duquel elle est posée, le point qu'elle travaille ('' : tous)]
  var QUESTIONS = [
    ['Où est-ce difficile ? Montre l’endroit avec ton doigt.', 0, ''], ['Peux-tu le jouer plus doucement ?', 0, 'nuances'], ['Peux-tu le jouer plus lentement ?', 0, 'lent'], ['Est-ce que cette musique est triste, joyeuse, ou autre chose ?', 0, ''],
    ['Quel moment préfères-tu ? Joue-le encore une fois.', 0, ''], ['Tes épaules sont-elles bien basses ?', 0, 'corps'], ['Peux-tu chanter le début ?', 0, 'notes'], ['Et si c’était un éléphant qui jouait ? Et une souris ?', 0, 'nuances'],
    ['Peux-tu frapper le rythme dans tes mains ?', 0, 'rythme'], ['À qui voudrais-tu le jouer ?', 0, 'suite'], ['As-tu entendu la fin de ta dernière note ?', 0, 'son'], ['Peux-tu jouer le tout début sans regarder ?', 0, 'coeur'],
    ['Qu’est-ce qui était mieux que la fois d’avant ?', 6, ''], ['Pourquoi est-ce difficile : les notes, le rythme, ou les doigts ?', 6, ''], ['Peux-tu commencer juste à l’endroit difficile, sans tout reprendre ?', 6, 'suite'], ['Quelle est la note la plus haute du morceau ? Et la plus basse ?', 6, 'notes'],
    ['Combien de temps y a-t-il dans chaque mesure ?', 6, 'rythme'], ['Peux-tu compter tout haut pendant que tu joues ?', 6, 'rythme'], ['Où respires-tu ? Où la musique respire-t-elle ?', 6, 'son'], ['Quelle différence y a-t-il entre ce que tu voulais jouer et ce que tu as entendu ?', 8, 'son'],
    ['Vois-tu un passage qui revient ? Est-il tout à fait pareil ?', 8, 'coeur'], ['Quel doigt prépares-tu pendant que tu joues la note d’avant ?', 8, 'notes'], ['Si tu étais le professeur, quel conseil te donnerais-tu ?', 8, ''], ['Où la musique avance-t-elle, et où se repose-t-elle ?', 8, 'nuances'],
    ['Qu’as-tu écouté en premier : les notes, le rythme, ou le son ?', 8, ''], ['Que veux-tu que ton public ressente à la fin ?', 8, 'nuances']
  ];
  function questions(niveau, point) { return QUESTIONS.filter(function (q) { return q[1] <= niveau; }).sort(function (a, b) { return (b[2] === point) - (a[2] === point); }); }
  var DEMANDES = ['Comment faire l’endroit difficile ?', 'À quelle vitesse dois-je le jouer ?', 'Est-ce que mes mains sont bien placées ?', 'Peux-tu me le jouer ?', 'Quel sera mon prochain morceau ?'];
  var ENDROITS = [['debut', 'Au début'], ['milieu', 'Au milieu'], ['fin', 'À la fin'], ['partout', 'Partout'], ['sais', 'Je ne sais pas']];

  /* ---------- les jours ---------- */
  function jour(d) { d = d || new Date(); return d.getFullYear() + '-' + ('0' + (d.getMonth() + 1)).slice(-2) + '-' + ('0' + d.getDate()).slice(-2); }
  function semaine(d) { d = new Date(d || new Date()); d.setHours(12, 0, 0, 0); d.setDate(d.getDate() - (d.getDay() + 6) % 7); var l = [], i; for (i = 0; i < 7; i++) { l.push(jour(d)); d.setDate(d.getDate() + 1); } return l; }

  /* Ce qui rapporte des points (joueurs.js en donne quand une clé nouvelle apparaît dans « faits ») : jamais le simple fait de toucher.
   * séances : de vraies séances, une par jour au plus, d'au moins quatre minutes. notes : des notes lues justes du premier coup, trois jours différents. */
  var SEANCE_MIN = 240, PALIERS = { s: [3, 7, 15, 30, 60, 100], n: [4, 8, 12, 16, 20] };
  function merites(seances, sues) { var f = {}; PALIERS.s.forEach(function (k) { if (seances >= k) f['s' + k] = 1; }); PALIERS.n.forEach(function (k) { if (sues >= k) f['n' + k] = 1; }); return f; }

  var M = { NOMS: NOMS, CLES: CLES, INSTRUMENTS: INSTRUMENTS, instrument: instrument, note: note, place: place, hz: hz, lieu: lieu, chemin: chemin, chantable: chantable, phrase: phrase, rythme: rythme, BPM_MIN: BPM_MIN, BPM_MAX: BPM_MAX, borne: borne, allure: allure, tapes: tapes, suiteTempo: suiteTempo,
    GESTES: GESTES, GESTES_DITS: GESTES_DITS, hauteur: hauteur, ecartCents: ecartCents, verdict: verdict, POINTS: POINTS, QUESTIONS: QUESTIONS, questions: questions, DEMANDES: DEMANDES, ENDROITS: ENDROITS, jour: jour, semaine: semaine, SEANCE_MIN: SEANCE_MIN, PALIERS: PALIERS, merites: merites };
  if (typeof module === 'object' && module.exports) module.exports = M; else R.Musique = M;
})(this);
