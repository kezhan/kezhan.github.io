/* Les exercices de français du CE1. Même forme que exos-fr.js : X.nom(k) rend une question, k de 0 (simple) à 4 (difficile). Les mots et les textes : mots-fr-ce1.js.
 * La voix ne dit jamais une lettre ni un son tout seul : quand l'explication écrite montre des lettres, aideVoix dit le mot entier.
 * secret : ce que l'enfant doit lire ou trouver lui-même ; la voix ne le dit pas avant la réponse (contrôlé par verifier.js). */
(function (monde) {
  'use strict';
  var O = monde.Exos, U = O.outils, X = O.X, C = monde.FrCE1, IM = monde.ImagesFr, P = O.fr, r = U.r, un = U.un, mel = U.mel, serie = U.serie, jusqua = U.jusqua, choix = U.choix, Cap = P.Cap, image = P.image, vue = P.vue;
  function txt(t) { return { t: t }; }
  function autres(L, x) { return L.filter(function (y) { return y !== x; }); }
  function uniques(L) { return L.filter(function (x, i) { return L.indexOf(x) === i; }); }
  function phrase(t) { return '<p class="phraselue grande">' + P.insec(t) + '</p>'; }
  var TROU = '<i class="trou">?</i>';
  function atrou(t) { return phrase(t.replace('*', TROU)); }      // « * » : l'endroit à remplir
  function marque(t) { return phrase(t.replace(/\*([^\s.!]+)/, '<mark>$1</mark>')); }      // « *mot » : le mot en jaune
  function sans(t) { return t.replace('*', ''); }
  function guil(t) { return '« ' + t + ' »'; }
  function boutons(t, plus) { return '<div class="motsatoucher' + (plus || '') + '">' + t.map(function (x, i) { return '<button type="button" class="cible" data-k="' + i + '">' + P.insec(x) + '</button>'; }).join('') + '</div>'; }
  function enphrase(t, plus) { return { v: '<span class="phraselue">' + P.insec(plus || t) + '</span>', n: t }; }
  function motlu(t) { return { v: '<span class="mot">' + t + '</span>', n: t }; }
  // relier des paires [gauche, droite] ; dit : la voix lit chaque étiquette touchée
  function relier(t, plus, muet) { var d = mel(serie(t.length, function (i) { return i; })); plus.type = 'relier'; plus.classe = plus.classe || 'enmots'; plus.gauche = t.map(function (x) { return typeof x[0] === 'string' ? { t: x[0], dit: muet ? '' : x[0] } : x[0]; }); plus.droite = d.map(function (i) { return { t: t[i][1], dit: muet ? '' : t[i][1] }; }); plus.bon = t.map(function (x, i) { return d.indexOf(i); }); return plus; }
  function depart(bon, mots) { return jusqua(function () { return mots.map(function (f) { return r(0, f.length - 1); }); }, function (d) { return d.join() !== bon.join(); }); }
  function accorder(mots, bon, plus) { plus.type = 'accorder'; plus.mots = mots; plus.bon = bon; plus.depart = depart(bon, mots); return plus; }
  // des mots écrits à ranger : seul, la voix ne les lit pas
  function ranger(boites, items, plus) { plus.type = 'ranger'; plus.boites = boites; plus.items = items; return plus; }
  function melanges(listes, combien, total) { return jusqua(function () { return mel([].concat.apply([], listes.map(function (l, b) { return mel(l).slice(0, combien).map(function (m) { return [m, b]; }); }))).slice(0, total); }, function (t) { return listes.every(function (l, b) { return t.some(function (x) { return x[1] === b; }); }); }); }
  function bilan(boites, t) { return boites.map(function (b, j) { return Cap(b) + ' : ' + t.filter(function (x) { return x[1] === j; }).map(function (x) { return x[0]; }).join(', ') + '.'; }).join(' '); }

  /* ---------- les sons plus rares ---------- */
  function famille(f) { return f.replace(/le$/, ''); }      // « eille » et « eil » : le même son
  X.soleilF = function (k) {
    var L = C.RARES.filter(function (x) { return IM[x[0] + x[1]]; });
    if (k < 3) { var t = jusqua(function () { return mel(L).slice(0, 3); }, function (t) { return uniques(t.map(function (x) { return famille(x[1]); })).length === 3; }); return relier(t.map(function (x) { var m = x[0] + x[1]; return [{ v: image(m), n: m, dit: Cap(m) + '.' }, x[1]]; }), { classe: 'finsdemots', dit: 'Relie chaque dessin à la fin de son nom.', voix: [['Relie chaque dessin à la fin de son nom.', '']].concat(t.map(function (x, i) { return [Cap(x[0] + x[1]) + '.', 'g' + i]; })), aide: Cap(t.map(function (x) { return x[0] + x[1]; }).join(', ')) + '.' }, true); }
    var x = un(k < 4 ? L : C.RARES), m = x[0] + x[1], le = /le$/.test(x[1]), f = mel(uniques(C.RARES.filter(function (y) { return famille(y[1]) !== famille(x[1]) && /le$/.test(y[1]) === le; }).map(function (y) { return y[1]; }))).slice(0, 2);
    return choix(x[1], f, { mot: m, dit: 'Quelle est la fin de ce mot ?', voix: Cap(m) + '. Quelle est la fin de ce mot, pour écrire ' + m + ' ?', secours: IM[m] ? '' : 'Quelle est la fin du mot ' + guil(m) + ' ?', vue: IM[m] ? vue(m, '<p class="mot atrou">' + x[0] + TROU + '</p>') : '<p class="mot atrou">' + x[0] + TROU + '</p>', aide: 'On écrit ' + guil(m) + '.', aideVoix: 'C’est comme ça qu’on écrit ' + m + '.' });
  };
  X.ailleF = function (k) {
    var L = C.RARES.filter(function (x) { return x[1] !== 'euille'; }), art = function (x) { return (x[2] === 'f' ? 'une ' : 'un ') + x[0]; };
    if (k > 1) { var t = melanges([L.filter(function (x) { return x[2] === 'm'; }), L.filter(function (x) { return x[2] === 'f'; })], 3, k < 4 ? 4 : 5); return ranger(['un … il', 'une … ille'], t.map(function (y) { var x = y[0]; return { t: art(x) + x[1].replace(/il(le)?$/, '…'), mot: x[0] + x[1], dit: Cap(art(x) + x[1]) + '.', b: y[1] }; }), { dit: 'Écoute « un » ou « une ». Quelle fin faut-il ?', voix: 'Écoute bien : un, ou une ? Range chaque mot. ' + Cap(art(t[0][0]) + t[0][0][1]) + '.', aide: Cap(t.map(function (y) { return art(y[0]) + y[0][1]; }).join(', ')) + '. Avec « une », la fin est plus longue : « lle ».', aideVoix: Cap(t.map(function (y) { return art(y[0]) + y[0][1]; }).join(', ')) + '. Avec une, la fin du mot est plus longue.' }); }
    var x = un(L.filter(function (y) { return IM[y[0] + y[1]]; })), m = x[0] + x[1], fin = x[2] === 'f' ? 'ille' : 'il'; return choix(fin, [fin === 'il' ? 'ille' : 'il'], { mot: m, dit: 'Quelle fin faut-il ?', voix: Cap(art(x) + x[1]) + '. Quelle fin faut-il ?', vue: vue(m, '<p class="mot atrou">' + art(x) + x[1].replace(/il(le)?$/, '') + TROU + '</p>'), aide: 'On écrit « ' + art(x) + x[1] + ' ». Avec « une », on ajoute « le ».', aideVoix: Cap(art(x) + x[1]) + '. Avec une, la fin du mot est plus longue.' });
  };
  X.tionF = function (k) {
    if (k > 2) { var p = un(C.TROUSTION); return choix(p[1], p.slice(2), { phrase: p, dit: 'Lis les mots. Lequel va dans la phrase ?', secret: [p[1]], vue: atrou(p[0]), aide: guil(p[0].replace('*', p[1])) }); }
    var t = melanges([autres(C.TION, 'potion'), autres(C.TI, 'tigre')], 3, k < 1 ? 4 : 5); return ranger(['comme dans potion', 'comme dans tigre'], t.map(function (x) { return { t: x[0], b: x[1] }; }), { seul: true, secret: t.map(function (x) { return x[0]; }), dit: 'Lis chaque mot. Comment se disent les lettres « ti » ?', voix: 'Lis chaque mot, et regarde le milieu. Range-le avec potion, ou avec tigre.', aide: bilan(['comme dans potion', 'comme dans tigre'], t) });
  };
  X.xF = function (k) { var b = Object.keys(C.X), t; if (k < 2) b = [b[0], b[2]]; t = melanges(b.map(function (x) { return C.X[x]; }), k < 2 ? 3 : 2, k < 1 ? 4 : 5); return ranger(b, t.map(function (x) { return { t: x[0], b: x[1] }; }), { seul: true, secret: t.map(function (x) { return x[0]; }), dit: 'Lis chaque mot. Comment se dit la lettre « x » ?', voix: 'Lis chaque mot tout bas. Range-le : ' + b.join(', ou ') + '.', aide: bilan(b, t), aideVoix: bilan(b, t) }); };

  /* ---------- les lettres qui changent de son ---------- */
  function trou(x, f, regle, plus) { var m = x.join(''), q = choix(x[1], f, { mot: m, trou: x, dit: 'Que faut-il écrire dans ce mot ?', voix: Cap(m) + '. Que faut-il écrire dans ' + m + ' ?', vue: IM[m] ? vue(m, '<p class="mot atrou">' + x[0] + TROU + x[2] + '</p>') : '<p class="mot atrou">' + x[0] + TROU + x[2] + '</p>', aide: 'On écrit ' + guil(m) + '. ' + regle[0], aideVoix: Cap(m) + '. ' + regle[1] }); Object.keys(plus || {}).forEach(function (c) { q[c] = plus[c]; }); return q; }
  function illustres(L, k) { return k < 2 ? L.filter(function (x) { return IM[x.join('')]; }) : L; }      // d'abord les mots qui ont un dessin
  function dephrase(p, dit) { return choix(p[1], p.slice(2), { phrase: p, dit: dit, secret: [p[1]], vue: atrou(p[0]), aide: guil(p[0].replace('*', p[1])) }); }
  X.poissonF = function (k) { if (k > 2) return dephrase(un(C.PAIRES), 'Lis bien les deux mots. Lequel va dans la phrase ?'); var x = un(illustres(C.S, k)); return trou(x, [x[1] === 's' ? 'ss' : 's'], x[1] === 's' ? ['Un seul « s » entre deux voyelles se dit comme dans « rose ».', 'On l’entend comme dans rose : une seule lettre suffit.'] : ['Entre deux voyelles, il faut deux « s » pour entendre comme dans « tasse ».', 'On l’entend comme dans tasse : il faut deux lettres.']); };
  X.cedilleF = function (k) {
    if (k > 2) { var b = ['comme dans carotte', 'comme dans citron'], t = melanges([C.C.filter(function (x) { return x[1] === 'c' && /^[aouàlr]/.test(x[2]); }), C.C.filter(function (x) { return x[1] === 'ç' || /^[eiéèy]/.test(x[2]); })].map(function (l) { return l.map(function (x) { return x.join(''); }).filter(function (m) { return m !== 'carotte' && m !== 'citron'; }); }), 3, k < 4 ? 4 : 5); return ranger(b, t.map(function (x) { return { t: x[0], b: x[1] }; }), { seul: true, secret: t.map(function (x) { return x[0]; }), dit: 'Lis chaque mot. Comment se dit la lettre « c » ?', voix: 'Lis chaque mot. Range-le avec carotte, ou avec citron.', aide: bilan(b, t) + ' La cédille change le son.', aideVoix: bilan(b, t) + ' La cédille change le son.' }); }
    var x = un(k < 2 ? C.C.filter(function (y) { return IM[y.join('')]; }) : C.C.filter(function (y) { return y[1] === 'ç' || r(0, 1); })); return trou(x, [x[1] === 'c' ? 'ç' : 'c'], x[1] === 'ç' ? ['Devant a, o, u, il faut une cédille pour l’entendre comme dans « citron ».', 'Avec la cédille, on l’entend comme dans citron.'] : /^[eiéèy]/.test(x[2]) ? ['Devant e, i, y, pas besoin de cédille.', 'On l’entend comme dans citron, sans cédille.'] : ['Sans cédille, on l’entend comme dans « carotte ».', 'Sans cédille, on l’entend comme dans carotte.']);
  };
  X.guitareF = function (k) { var x = un(illustres(C.G, k)), dur = x[1] === 'gu' || x[1] === 'g' && !/^[eiéèy]/.test(x[2]); return trou(x, ['g', 'gu', 'ge'].filter(function (y) { return y !== x[1]; }), [x[1] === 'gu' ? 'Devant e, i, il faut un « u » pour l’entendre comme dans « gâteau ».' : x[1] === 'ge' ? 'Devant a, o, il faut un « e » pour l’entendre comme dans « girafe ».' : dur ? 'Devant a, o, u, le « g » se dit comme dans « gâteau ».' : 'Devant e, i, le « g » se dit comme dans « girafe ».', 'On l’entend comme dans ' + (dur ? 'gâteau.' : 'girafe.')]); };
  X.jambeF = function (k) { var x = un(illustres(C.M, k)); return trou(x, [x[1] === 'm' ? 'n' : 'm'], /^[mbp]/.test(x[2]) ? ['Devant m, b, p, on écrit « m ».', 'Regarde la lettre juste après : elle commande.'] : ['Devant « ' + x[2][0] + ' », on écrit « n ».', 'Regarde la lettre juste après : elle commande.']); };
  X.accentsF = function (k) { var x = un(illustres(C.ACCENTS, k)), c = { 'é': 'bébé', 'è': 'chèvre', e: 'melon' }[x[1]]; if (x.join('') === c) return X.accentsF(k); return trou(x, ['é', 'è', 'e'].filter(function (y) { return y !== x[1]; }), ['Écoute : c’est comme dans « ' + c + ' ».', 'C’est comme dans ' + c + '.']); };

  /* ---------- lire vite et juste ---------- */
  X.eclairF = function (k) { var t = mel(un(C.ECLAIR)), q = choix(motlu(t[0]), t.slice(1).map(motlu), { type: 'eclair', mot: t[0], duree: [1700, 1400, 1100, 900, 700][k], secret: [t[0]], dit: 'Le mot passe comme un éclair. Lequel as-tu lu ?', aide: 'C’était ' + guil(t[0]) + '.' }); return q; };
  X.paquetsF = function (k) {
    var g = un(k < 2 ? C.PAQUETS.filter(function (x) { return x.length === 3; }) : C.PAQUETS), mots = g.join(' ').split(' '), bords = [], n = 0; g.slice(0, -1).forEach(function (x) { n += x.split(' ').length; bords.push(n); });
    function couper(b) { return mots.map(function (m, i) { return (b.indexOf(i) >= 0 ? '<i class="souffle">/</i> ' : '') + m; }).join(' '); } function lu(b) { return enphrase(mots.map(function (m, i) { return (b.indexOf(i) >= 0 ? '/ ' : '') + m; }).join(' '), couper(b)); }
    var f = jusqua(function () { return [0, 1].map(function () { return mel(serie(mots.length - 1, function (i) { return i + 1; }).filter(function (i) { return bords.indexOf(i) < 0; })).slice(0, Math.min(bords.length, 2)).sort(function (a, b) { return a - b; }); }); }, function (t) { return t[0].join() !== t[1].join(); });
    return choix(lu(bords), f.map(lu), { classe: 'enphrases', groupes: g, dit: 'Où faut-il souffler pour bien lire cette phrase ?', aide: 'On lit par petits paquets : « ' + g.join(' / ') + ' »', aideVoix: 'On lit par petits paquets. ' + g.join(' … ') });
  };
  X.clocheF = function (k) { var x = un(k < 2 ? C.CLOCHE.slice(0, 6) : C.CLOCHE), t = x[0].split(' '); return { type: 'touche', bon: t.map(function (m) { return m.replace('.', ''); }).indexOf(x[1]), phrase: x, secret: [x[1], x[2]], dit: 'Un mot cloche dans cette phrase ! Touche-le.', vue: boutons(t), aide: 'On voulait dire ' + guil(x[2]) + ', pas ' + guil(x[1]) + '.' }; };
  X.souffleF = function (k) { var x = C.SOUFFLE[k === 0 ? r(0, 1) : k < 3 ? r(1, 3) : r(2, 4)]; return choix(x[2], x.slice(3), { type: 'lecture', texte: x[0], question: x[1], dit: 'Lis ce texte d’une traite. Il va se cacher !', aide: x[1] + ' ' + Cap(x[2]) + '.' }); };

  /* ---------- la phrase ---------- */
  X.negationF = function (k) { var x = un(k < 2 ? C.NEGATION.slice(0, 5) : k < 4 ? C.NEGATION : C.NEGATION.slice(5)), v = /^[aeiouyéèêh]/.test(x[1]), b = [x[0], v ? 'n’' : 'ne', x[1], 'pas', x[2]]; return { type: 'poser', phrase: true, base: x, bon: b, tuiles: mel(k > 1 ? b.concat(v ? 'ne' : 'n’') : b), dit: 'Fais dire non à cette phrase.', voix: x.join(' ') + ' Fais dire non à cette phrase.', vue: phrase(x.join(' ')), aide: guil(b.join(' ').replace('’ ', '’')) + ' Les deux petits mots entourent le verbe.' }; };
  X.questionF = function (k) {
    if (k > 2) { var t = mel(C.REPONSES).slice(0, k > 3 ? 4 : 3); return relier(t, { classe: 'enmots serre', dit: 'Relie chaque question à sa réponse.', aide: t.map(function (x) { return x.join(' '); }).join(' ') }); }
    var x = un(C.QUESTIONS); return choix(enphrase(x[1]), x.slice(2).map(function (y) { return enphrase(y); }), { classe: 'enphrases', phrase: x, dit: 'Quelle phrase pose la question ?', vue: phrase(x[0]), aide: guil(x[1]) + ' Elle attend une réponse, et finit par un point d’interrogation.' });
  };
  function action(a, t) { return C.je(a[0], C.conj(a[2], a[1], t)) + ' ' + a[3]; }      // « je » devient « j’ »
  X.changeF = function (k) {
    var a = un(C.ACTIONS.filter(function (x) { return x[0] !== 'je' && (k > 1 || x[1] === 2 || x[1] === 1); })), t = un(k < 2 ? ['f'] : ['i', 'f']), mots = action(a, t).split(' '), v = C.conj(a[2], a[1], t); mots[mots.length - 1] += '.';
    return { type: 'touche', bon: mots.indexOf(v), action: a, temps: t, dit: 'Le moment a changé. Quel mot a changé avec lui ?', voix: C.QUAND.p + ', ' + action(a, 'p') + '. ' + C.QUAND[t] + ', ' + action(a, t) + '. Quel mot a changé ? Touche-le dans la deuxième phrase.', vue: '<div class="deuxphrases"><p class="phraselue">' + C.QUAND.p + ', ' + action(a, 'p') + '.</p><div class="motsatoucher"><b class="quand">' + C.QUAND[t] + ',</b>' + mots.map(function (x, i) { return '<button type="button" class="cible" data-k="' + i + '">' + x + '</button>'; }).join('') + '</div></div>', aide: '« ' + Cap(C.conj(a[2], a[1], 'p')) + ' » devient « ' + v + ' » : c’est le verbe.' };
  };
  X.sujetloinF = function (k) { var x = un(k < 2 ? C.SUJETS.slice(0, 4) : k < 4 ? C.SUJETS : C.SUJETS.slice(4)), s = x[0][x[1]].replace('.', ''); return { type: 'touche', bon: x[1], phrase: x, dit: x[2] + ' Touche le sujet.', voix: x[0].join(' ') + ' ' + x[2] + ' Touche le sujet.', vue: boutons(x[0], ' groupes'), aide: (/^(les|deux) /i.test(s) ? 'Ce sont ' : 'C’est ') + s.charAt(0).toLowerCase() + s.slice(1) + ' : c’est le sujet du verbe.' }; };
  X.naturesF = function (k) {
    var codes = k < 2 ? ['N', 'V'] : k < 4 ? ['D', 'N', 'V'] : ['N', 'A', 'V'], NOMS = { D: 'déterminant', N: 'nom', A: 'adjectif', V: 'verbe' }, p = un(C.NATURES), t = mel(p.filter(function (x) { return codes.indexOf(x[1]) >= 0; }));
    return ranger(codes.map(function (c) { return NOMS[c]; }), t.map(function (x) { return { t: x[0].toLowerCase(), dit: x[0], b: codes.indexOf(x[1]) }; }), { classe: 'natures', phrase: p, dit: 'Range chaque mot de la phrase.', voix: p.map(function (x) { return x[0]; }).join(' ') + '. Range chaque mot : ' + codes.map(function (c) { return NOMS[c]; }).join(', ou ') + ' ?', vue: phrase(p.map(function (x) { return x[0]; }).join(' ') + '.'), aide: codes.map(function (c) { return Cap(NOMS[c]) + ' : ' + p.filter(function (x) { return x[1] === c; }).map(function (x) { return x[0].toLowerCase(); }).join(', ') + '.'; }).join(' ') });
  };
  X.infinitifF = function (k) {
    var t = jusqua(function () { return mel(C.VERBES.concat(['manger', 'lancer'])).slice(0, k < 3 ? 3 : 2).concat(k < 3 ? [] : ['être', 'avoir']).map(function (v) { var n = v === 'être' || v === 'avoir' ? un([2, 3, 5]) : un([3, 4, 5]), T = k < 2 ? 'p' : un(['p', 'i', 'f']); return [C.PRONOMS[n] + ' ' + C.conj(v, n, T), v]; }); }, function (t) { return uniques(t.map(function (x) { return x[0]; })).length === t.length; });
    return relier(mel(t), { classe: 'enmots serre', dit: 'Relie chaque verbe à son nom, l’infinitif.', aide: Cap(t.map(function (x) { return guil(x[0]) + ', c’est le verbe ' + x[1]; }).join(' ; ')) + '.' });
  };

  /* ---------- le groupe du nom ---------- */
  X.femininF = function (k) {
    if (k > 2) { var a = C.ADJF.filter(function (x) { return C.AVANT.indexOf(x[0]) >= 0 && x[0] !== 'gros'; }), x = un(a), n = un(C.FEMININS.filter(function (y) { return !/^[aeiou]/.test(y[0]); })), f = r(0, 1), bon = [0, f, f], p = [f ? 'une' : 'un', x[f], n[f]].join(' '); return accorder([[f ? 'une' : 'un'], x.slice(), n.slice()], bon, { dit: 'Change les mots pour aller avec « ' + (f ? 'une' : 'un') + ' ».', voix: 'Change les mots pour aller avec le premier : ' + (f ? 'une' : 'un') + '.', piste: 'Dis-le à voix haute avec « ' + (f ? 'une' : 'un') + ' » : tout doit aller ensemble.', aide: guil(Cap(p)) + ' : tout le groupe est au ' + (f ? 'féminin' : 'masculin') + '.' }); }
    var L = k < 2 ? C.FEMININS : C.ADJF, t = mel(L).slice(0, k < 1 ? 3 : 4); return relier(t.map(function (x) { return ['un ' + x[0], 'une ' + x[1]].map(function (y) { return k < 2 ? y : y.split(' ')[1]; }); }), { dit: 'Relie chaque mot à son féminin.', aide: Cap(t.map(function (x) { return x[0] + ', ' + x[1]; }).join(' ; ')) + '.' });
  };
  function pluriel(m, b) { return b === '+ s' ? m + 's' : b === '+ x' ? m + 'x' : b === 'rien' ? m : m.replace(/al$/, 'aux'); }
  X.plurielF = function (k) { var b = k < 2 ? ['+ s', '+ x'] : k < 4 ? ['+ s', '+ x', 'rien'] : ['+ x', 'rien', 'al → aux'], t = melanges(b.map(function (x) { return C.PLUR[x]; }), k < 2 ? 3 : 2, k < 1 ? 4 : 5), l = t.map(function (x) { return 'des ' + pluriel(x[0], b[x[1]]); }).join(', '); return ranger(b, t.map(function (x) { return { v: k < 2 && IM[x[0]] ? image(x[0]) : undefined, t: x[0], dit: Cap(x[0]) + '.', b: x[1] }; }), { dit: 'Il y en a plusieurs : que faut-il ajouter ?', voix: 'Il y en a plusieurs. Que faut-il changer à la fin du mot ? ' + Cap(t[0][0]) + '.', aide: 'On écrit : ' + l + '.', aideVoix: 'On dit : ' + l + '. Regarde bien la fin de chaque mot.' }); };
  X.groupeF = function (k) {
    var m = un(['chat', 'lapin', 'robot', 'mouton', 'lion', 'poule', 'tortue', 'girafe', 'vache']), g = monde.MotsFr.MOTS[m].g === 'f' ? 1 : 0, a = un(k < 2 ? ['gentil', 'blanc'] : Object.keys(C.QUATRE)), n = k < 2 ? 1 : r(0, 1), A = C.QUATRE[a], F = uniques(A), av = C.AVANT.indexOf(a) >= 0, d = un([[g ? 'la' : 'le', 'les'], [g ? 'ma' : 'mon', 'mes']]), mots = [k < 3 ? [d[n]] : d, F, [m, m + 's']], bon = [k < 3 ? 0 : n, F.indexOf(A[g + 2 * n]), n]; if (!av) { mots = [mots[0], mots[2], mots[1]]; bon = [bon[0], bon[2], bon[1]]; } var p = mots.map(function (f, i) { return f[bon[i]]; }).join(' ');
    return accorder(mots, bon, { mot: m, adj: a, combien: n ? 3 : 1, dit: 'Regarde le dessin, et change les mots pour tout accorder.', vue: '<div class="lot">' + serie(n ? 3 : 1, function () { return image(m); }).join('') + '</div>', piste: (n ? 'Il y en a plusieurs.' : 'Il y en a ' + (g ? 'une seule.' : 'un seul.')) + ' Et dit-on « un ' + m + ' » ou « une ' + m + ' » ?', aide: guil(Cap(p)) + ' : le nom commande tout le groupe.' });
  };
  X.enleverF = function (k) { var x = un(k < 2 ? C.ENLEVER.slice(0, 5) : C.ENLEVER), t = x[0].split(' '), s = t.filter(function (m, i) { return i !== x[1]; }).join(' '); return { type: 'touche', bon: x[1], phrase: x, dit: 'Quel mot dit comment est ' + x[2] + ' ?', voix: x[0] + ' Quel mot dit comment est ' + x[2] + ' ? Touche-le.', vue: boutons(t), aide: guil(Cap(t[x[1]])) + ' est un adjectif. On peut l’enlever : ' + guil(s) }; };
  X.determF = function (k) {
    var d = un(C.DETS), t = [[d[0], un(C.GROUPES.mc)], [d[1], un(C.GROUPES.f)], [d[2], un(C.GROUPES.p)]]; if (k > 2) t = [['le', un(C.GROUPES.mc)], ['ma', un(C.GROUPES.f)], [un(['cet', 'l’']), un(C.GROUPES.mv)], [un(['des', 'les', 'ces']), un(C.GROUPES.p)]];
    return relier(mel(t), { dit: 'Relie chaque petit mot au groupe qui va avec lui.', aide: Cap(t.map(function (x) { return x[0] + (x[0] === 'l’' ? '' : ' ') + x[1]; }).join(', ')) + '.' });
  };

  /* ---------- le verbe et le temps ---------- */
  function etat() { var v = un(['être', 'avoir']), n = r(0, 5), s = n === 2 ? un(['il', 'elle']) : n === 5 ? un(['ils', 'elles']) : C.PRONOMS[n]; return [s, n, v, un(C.ETATS[v])]; }
  var JOURS = ['Hier', 'Maintenant', 'Demain'];
  X.tempsF = function (k) {
    var o = 'ipf', t = jusqua(function () { return serie(k < 1 ? 4 : 5, function () { var b = r(0, 2), a = k < 2 || r(0, 1) ? un(C.ACTIONS) : etat(); return [a, b]; }); }, function (t) { return [0, 1, 2].every(function (b) { return t.some(function (x) { return x[1] === b; }); }) && uniques(t.map(function (x) { return x[0][0] + x[0][2] + x[0][3]; })).length === t.length && uniques(t.map(function (x) { return action(x[0], o[x[1]]); })).length === t.length; });
    return ranger(JOURS, t.map(function (x) { return { t: Cap(action(x[0], o[x[1]])) + '.', court: C.conj(x[0][2], x[0][1], o[x[1]]), quoi: x[0], b: x[1] }; }), { classe: 'longues', dit: 'Quand est-ce que ça se passe ?', voix: 'Quand est-ce que ça se passe ? Hier, maintenant, ou demain ? ' + Cap(action(t[0][0], o[t[0][1]])) + '.', aide: JOURS.map(function (j, b) { return j + ' : ' + t.filter(function (x) { return x[1] === b; }).map(function (x) { return action(x[0], o[b]); }).join(', ') + '.'; }).join(' ') });
  };
  function formes(v, t) { return uniques([0, 1, 2, 3, 4, 5].map(function (n) { return C.conj(v, n, t); })); }
  function tourner(t, k) {      // on tourne la fin du verbe jusqu'à ce qu'elle aille avec le sujet
    var a = un(C.ACTIONS.filter(function (x) { return x[0] !== 'je' || t !== 'p' || r(0, 1); })), bon = C.conj(a[2], a[1], t), f = autres(formes(a[2], t), bon); f = mel(f).slice(0, k < 4 ? 2 : 4).concat(bon); f = formes(a[2], t).filter(function (x) { return f.indexOf(x) >= 0; }); var j = C.je(Cap(a[0]), bon), s = j.slice(0, j.length - bon.length).trim(), p = C.QUAND[t] + ', ' + action(a, t) + '.';
    return accorder([[C.QUAND[t] + ', ' + s.charAt(0).toLowerCase() + s.slice(1)], f, [a[3] + '.']], [0, f.indexOf(bon), 0], { action: a, temps: t, dit: 'Tourne le verbe « ' + a[2] + ' » pour qu’il aille dans la phrase.', voix: 'Tourne le verbe ' + a[2] + ' pour qu’il aille dans la phrase.', piste: 'Lis la phrase à voix haute. Qui fait l’action : un seul, ou plusieurs ?', aide: guil(p) });
  }
  function relierPersonnes(t, k) { var v = un(C.VERBES), n = mel(t === 'p' ? [1, 3, 4, 5] : [un([0, 1]), 2, 3, 4, 5]).slice(0, k < 1 ? 3 : 4), x = n.map(function (i) { return [i === 0 && t === 'f' ? 'je' : C.PRONOMS[i], C.conj(v, i, t)]; }); return relier(x, { verbe: v, temps: t, personnes: n, dit: C.QUAND[t] + ' : relie chaque personne au verbe « ' + v + ' ».', voix: C.QUAND[t] + '. Relie chaque personne au verbe ' + v + '.', aide: Cap(x.map(function (y) { return y.join(' '); }).join(', ')) + '.' }); }
  function trouver(t, k) {      // le bon verbe dans la phrase : jamais une forme qui pourrait aussi convenir (« demain, nous jouons » se dit)
    var a = un(C.ACTIONS), bon = C.conj(a[2], a[1], t), f = uniques(formes(a[2], t).concat(t === 'f' ? [C.conj(a[2], a[1], 'i')] : [C.conj(a[2], a[1], 'f')])).filter(function (x) { return x !== bon; }), temps = C.conj(a[2], a[1], t === 'f' ? 'i' : 'f'), s = C.je(a[0], bon).slice(0, -bon.length); f = [temps].concat(mel(autres(f, temps)).slice(0, k < 2 ? 1 : 2));
    return choix(bon, f, { action: a, temps: t, dit: 'Quel verbe va dans la phrase ?', vue: phrase(C.QUAND[t] + ', ' + s + TROU + ' ' + a[3] + '.'), aide: guil(C.QUAND[t] + ', ' + action(a, t) + '.') });
  }
  X.erpresentF = function (k) { return k < 2 ? relierPersonnes('p', k) : tourner('p', k); };
  X.erfuturF = function (k) { return k < 2 ? trouver('f', k) : k < 3 ? relierPersonnes('f', k) : tourner('f', k); };
  X.erimparfaitF = function (k) { return k < 2 ? trouver('i', k) : k < 3 ? relierPersonnes('i', 0) : tourner('i', k); };
  function auxiliaire(v) {
    return function (k) {
      var t = k < 1 ? 'f' : un(['i', 'f']), n = r(0, 5), s = n === 2 ? un(['il', 'elle']) : n === 5 ? un(['ils', 'elles']) : C.PRONOMS[n], bon = C.conj(v, n, t), autre = C.conj(v, n, t === 'f' ? 'i' : 'f'), f = mel(autres(formes(v, t), bon)), e = un(C.ETATS[v]), ph = C.je(s, bon); f = k < 2 ? [autre, f[0]] : k < 4 ? [autre, f[0], f[1]] : f.slice(0, 3);
      return choix(bon, f, { personne: n, verbe: v, temps: t, dit: 'Quel mot va dans la phrase ?', vue: phrase(C.QUAND[t] + ', ' + ph.slice(0, -bon.length) + TROU + ' ' + e + '.'), aide: guil(C.QUAND[t] + ', ' + ph + ' ' + e + '.') + ' C’est le verbe ' + v + '.' });
    };
  }
  X.etretempsF = auxiliaire('être'); X.avoirtempsF = auxiliaire('avoir');
  X.transformeF = function (k) {
    var a = k > 2 ? etat() : un(C.ACTIONS), t = un(['i', 'f']), T = t === 'i' ? 'f' : 'i', autreP = jusqua(function () { return r(0, 5); }, function (n) { return C.conj(a[2], n, t) !== C.conj(a[2], a[1], t); }), dire = function (n, u) { var v = C.conj(a[2], n, u); return C.QUAND[t] + ', ' + C.je(a[0], v) + ' ' + a[3] + '.'; };
    return choix(enphrase(dire(a[1], t)), [enphrase(dire(a[1], T)), enphrase(dire(autreP, t))], { classe: 'enphrases', action: a, temps: t, dit: 'Change le moment : ' + C.QUAND[t].toLowerCase() + '.', voix: C.QUAND.p + ', ' + action(a, 'p') + '. Et ' + C.QUAND[t].toLowerCase() + ' ? Lis les trois phrases.', vue: phrase(C.QUAND.p + ', ' + action(a, 'p') + '.'), aide: guil(dire(a[1], t)) });
  };
  X.mangeonsF = function (k) { var x = un(C.GECE.filter(function (y) { return k > 1 || y[2] === 'ge' || y[2] === 'ç' || r(0, 2) === 0; })), m = x[1] + x[2] + x[3], g = x[2][0] === 'g'; return choix(x[2], g ? ['g', 'ge', 'gu'].filter(function (y) { return y !== x[2] && (k > 1 || y !== 'gu'); }) : [x[2] === 'c' ? 'ç' : 'c'], { gece: x, dit: 'Que faut-il écrire dans ce verbe ?', voix: Cap(x[0]) + ' ' + m + '. Que faut-il écrire ?', vue: '<p class="mot atrou">' + x[0] + ' ' + x[1] + TROU + x[3] + '</p>', aide: 'On écrit « ' + x[0] + ' ' + m + ' » : ' + (/^[ao]/.test(x[3]) ? 'devant a, o, il faut ' + (g ? 'garder le « e »' : 'une cédille') + '.' : 'devant ' + x[3][0] + ', rien ne change.'), aideVoix: Cap(x[0]) + ' ' + m + '. On doit entendre comme dans ' + (g ? 'manger.' : 'lancer.') }); };

  /* ---------- les petits mots qui se ressemblent ---------- */
  var TEST = { a: 'avait', et: 'était', on: 'avaient', son: 'étaient' };
  // « Papi *a une canne *à pêche. » → Papi, *a, une canne, *à, pêche.
  function morceaux(t) { var l = []; t.split(' ').forEach(function (m) { if (m[0] === '*' || !l.length || l[l.length - 1][0] === '*') l.push(m); else l[l.length - 1] += ' ' + m; }); return l; }
  function homophone(p) {
    return function (k) {
      var F = C.PAIRE[p], VERBE = F[0];
      if (k > 2) { var ph = un(C.HOMO2[p]), mots = [], bon = [], texte = ''; morceaux(ph).forEach(function (x) { if (x[0] !== '*') { mots.push([x]); bon.push(0); } else { var m = x.slice(1), maj = /^[A-Z]/.test(m); mots.push(F.map(function (y) { return maj ? Cap(y) : y; })); bon.push(F.indexOf(m.toLowerCase())); } }); texte = ph.replace(/\*/g, ''); return accorder(mots, bon, { phrase: ph, dit: 'Choisis le bon petit mot à chaque endroit.', piste: 'Essaie avec « ' + TEST[p] + ' » : si la phrase va encore, c’est le verbe : « ' + VERBE + ' ».', aide: guil(texte) }); }
      var L = C.HOMO[p], x = un(k < 1 ? L.filter(function (y, i) { return i % 6 < 4; }) : L), verbe = x[1] === VERBE, tout = x[0] + ' ' + x[1] + ' ' + x[2]; return choix(x[1], autres(F, x[1]), { phrase: x, paire: p, dit: 'Quel petit mot va dans la phrase ?', vue: phrase(x[0] + ' ' + TROU + ' ' + x[2]), aide: guil(tout) + (verbe ? ' On peut dire « ' + x[0] + ' ' + TEST[p] + '… » : c’est le verbe.' : ' On ne peut pas dire « ' + TEST[p] + ' » : ce n’est pas le verbe.') });
    };
  }
  X.homoaF = homophone('a'); X.homoetF = homophone('et'); X.homoonF = homophone('on'); X.homosonF = homophone('son');

  /* ---------- les mots et leur sens ---------- */
  function enjaune(x) { return /\*([^\s.!]+)/.exec(x[0])[1]; }
  X.synonymesF = function (k) { var x = un(k < 2 ? C.VOISINS.slice(0, 6) : C.VOISINS), m = enjaune(x); return choix(x[1], x.slice(2), { phrase: x, dit: 'Quel mot peut remplacer « ' + m + ' » ?', voix: sans(x[0]) + ' Quel mot peut remplacer ' + m + ' ?', vue: marque(x[0]), aide: '« ' + Cap(m) + ' » et « ' + x[1] + ' » : presque le même sens.' }); };
  X.contrairephraseF = function (k) {
    if (k > 2) { var t = mel(C.CONTRAIRES).slice(0, 4); return relier(t.map(function (x) { return [enjaune(x), x[1]]; }), { dit: 'Relie chaque mot à son contraire.', aide: Cap(t.map(function (x) { return enjaune(x) + ' et ' + x[1]; }).join(', ')) + '.' }); }
    var x = un(C.CONTRAIRES), m = enjaune(x); return choix(x[1], x.slice(2), { phrase: x, dit: 'Quel mot dit le contraire de « ' + m + ' » ?', voix: sans(x[0]) + ' Quel mot dit le contraire de ' + m + ' ?', vue: marque(x[0]), aide: '« ' + Cap(m) + ' », le contraire de « ' + x[1] + ' ».' });
  };
  function sens(x) { return x[2] === 'a' ? 'pas ' + x[1] : x[0] === 're' ? x[1] + ' encore une fois' : 'faire le contraire de ' + x[1]; }
  X.prefixeF = function (k) {
    var x = un(k < 2 ? C.PREFIXES.filter(function (y) { return y[0] !== 'im'; }) : C.PREFIXES), m = x[0] + x[1], s = sens(x), v = x[2] === 'v';
    if (k % 2) { var f = v ? [x[1] + ' très vite', x[0] === 're' ? 'faire le contraire de ' + x[1] : x[1] + ' encore une fois'] : ['très ' + x[1], 'presque ' + x[1]]; return choix(s, f, { mot: m, base: x, dit: 'Que veut dire « ' + m + ' » ?', vue: '<p class="mot"><mark>' + x[0] + '</mark>' + x[1] + '</p>', aide: '« ' + Cap(m) + ' » veut dire « ' + s + ' ».' }); }
    return choix(x[0], ['re', 'dé', 'in', 'im'].filter(function (y) { return y !== x[0] && (k > 2 || y !== 'im'); }).slice(0, k > 2 ? 3 : 2), { mot: m, base: x, dit: 'Quel début faut-il pour dire « ' + s + ' » ?', voix: 'Quel début faut-il ajouter, pour dire : ' + s + ' ?', vue: '<p class="mot atrou">' + TROU + x[1] + '</p>', aide: '« ' + Cap(m) + ' » : ' + s + '.' + (x[0] === 'im' ? ' Devant m, b, p, on écrit « im ».' : ''), aideVoix: Cap(m) + ' : ' + s + '.' });
  };
  X.suffixeF = function (k) { var x = un(k < 2 ? C.SUFFIXES.slice(0, 11) : C.SUFFIXES), m = x[1] + x[2]; return choix(x[2], mel(autres(C.FINS, x[2])).slice(0, k < 2 ? 2 : 3), { mot: m, base: x, dit: 'Finis le mot qui veut dire « ' + x[0] + ' ».', voix: 'Finis le mot qui veut dire : ' + x[0] + '.', vue: '<p class="mot atrou">' + x[1] + TROU + '</p>', aide: '« ' + Cap(m) + ' » : ' + x[0] + '.' }); };
  X.intrusF = function (k) { var x = un(k < 2 ? C.INTRUS.slice(0, 6) : C.INTRUS), t = mel(x); return { type: 'touche', bon: t.indexOf(x[3]), famille: x, dit: 'Trois mots sont de la même famille. Touche l’intrus.', vue: boutons(t, ' famillesdemots'), aide: guil(Cap(x[3])) + ' n’est pas de la famille de « ' + x[0] + ' », même s’il lui ressemble.' }; };
  var ABC = 'abcdefghijklmnopqrstuvwxyz'; function nu(m) { return m.normalize('NFD').replace(/[\u0300-\u036f]/g, ''); } function abc(a, b) { a = nu(a); b = nu(b); return a < b ? -1 : a > b ? 1 : 0; }
  X.alphabetF = function (k) {
    var L = k < 2 ? C.ALPHA.seuls : k < 4 ? un([C.ALPHA.c, C.ALPHA.p, C.ALPHA.t]) : un([C.ALPHA.ma, C.ALPHA.ba]), t = jusqua(function () { return mel(L).slice(0, k < 1 ? 3 : 4); }, function (t) { return t.slice().sort(abc).join() !== t.join(); }), s = t.slice().sort(abc);
    return { type: 'ordre', haut: true, classe: 'histoire abc', items: t.map(txt), bon: s.map(function (m) { return t.indexOf(m); }), dit: 'Range ces mots dans l’ordre alphabétique.', vue: '<p class="alphabet">' + ABC.split('').join(' ') + '</p>', aide: Cap(s.join(', ')) + '.' + (k < 2 ? '' : k < 4 ? ' La première lettre est la même : on regarde la deuxième.' : ' Les deux premières lettres sont les mêmes : on regarde la troisième.') };
  };
  X.dicoF = function (k) {
    var L = (k < 2 ? C.ALPHA.seuls : C.ALPHA.c.concat(C.ALPHA.p, C.ALPHA.t, k > 3 ? C.ALPHA.ma : [])).slice().sort(abc), t = mel(serie(L.length, function (i) { return i; })).slice(0, 7).sort(function (a, b) { return a - b; }).map(function (i) { return L[i]; }), b = r(0, 2), m, p, page = function (x) { return { v: '<span class="page"><b>' + x[0] + '</b><i></i><b>' + x[1] + '</b></span>', n: 'de ' + x[0] + ' à ' + x[1] }; };
    m = t.splice(2 * b + 1, 1)[0]; p = [[t[0], t[1]], [t[2], t[3]], [t[4], t[5]]]; var q = choix(page(p[b]), p.filter(function (x, i) { return i !== b; }).map(page), { classe: 'pages', mot: m, dit: 'À quelle page du dictionnaire trouve-t-on « ' + m + ' » ?', vue: '<p class="alphabet">' + ABC.split('').join(' ') + '</p>', aide: '« ' + Cap(m) + ' » se range entre « ' + p[b][0] + ' » et « ' + p[b][1] + ' ».' });
    q.options.sort(function (x, y) { return abc(x.n.slice(3), y.n.slice(3)); }); q.bon = q.options.map(function (o) { return o.n; }).indexOf(page(p[b]).n); return q;      // les pages dans l'ordre du livre
  };
  X.sensF = function (k) { var x = un(k < 2 ? C.SENS.slice(4) : C.SENS.slice(0, 4)), i = r(0, x[1].length - 1), re = new RegExp(x[0]); return choix(x[1][i], autres(x[1], x[1][i]), { sens: [x[0], i], dit: 'Que veut dire « ' + x[0] + ' » dans cette phrase ?', voix: x[2][i] + ' Que veut dire ' + x[0] + ', dans cette phrase ?', vue: phrase(x[2][i].replace(re, '<mark>' + x[0] + '</mark>')), aide: 'Ici, « ' + x[0] + ' », c’est ' + x[1][i] + '.' }); };

  /* ---------- comprendre ---------- */
  function texte(t, r) { return '<div class="texte">' + t.map(function (p, i) { p = P.insec(p); return '<p>' + (r && i === r[1] ? p.replace(new RegExp('(^|\\s)(' + r[0] + ')(?=[\\s.,!])', 'i'), '$1<mark>$2</mark>') : p) + '</p>'; }).join('') + '</div>'; }
  function surtexte(x, q, dit, aide, r, doc) { return choix(q[1], q.slice(2), { classe: 'avectexte ce1', histoire: x, dit: dit, voix: 'Lis ' + (doc ? 'ce texte' : 'l’histoire') + '. Puis réponds : ' + dit, vue: texte(x.t, r), aide: aide }); }
  function finir(t) { return /[.!?]$/.test(t) ? t : t + '.'; }
  function recit(k) { return un(k < 2 ? C.RECITS.slice(0, 4) : C.RECITS); }
  X.recitF = function (k) { var x = recit(k); return surtexte(x, x.q, x.q[0], 'C’est écrit dans l’histoire : ' + finir(x.q[1])); };
  X.sousentenduF = function (k) { var x = recit(k); return surtexte(x, x.d, x.d[0], 'Ce n’est pas écrit, mais les indices le disent : ' + finir(x.d[1])); };
  X.repriseF = function (k) { var x = recit(k), p = x.r; return surtexte(x, p.slice(1), 'Dans l’histoire, qui est « ' + p[0] + ' » ?', guil(Cap(p[0])) + ', c’est ' + p[2] + '.', p); };
  X.titreF = function (k) { var x = recit(k); return surtexte(x, [0].concat(x.titres), 'Quel titre va le mieux à cette histoire ?', 'Toute l’histoire en parle : « ' + x.titres[0] + ' ».'); };
  X.ordrerecitF = function (k) { var x = un(C.RECITS.filter(function (y) { return y.o; })), h = x.o.slice(0, k < 2 ? 3 : 4), o = jusqua(function () { return mel(serie(h.length, function (i) { return i; })); }, function (t) { return t.some(function (y, i) { return y !== i; }); }); return { type: 'ordre', haut: true, classe: 'histoire', histoire: x, items: o.map(function (i) { return { t: h[i] }; }), bon: h.map(function (p, i) { return o.indexOf(i); }), dit: 'Remets « ' + x.titres[0] + ' » dans l’ordre.', aide: h.join(' ') }; };
  X.docF = function () { var x = un(C.DOCS); return surtexte(x, x.q, x.q[0], 'C’est écrit dans le texte : ' + finir(x.q[1]), null, true); };
  X.vraifauxF = function (k) { var x = un(C.DOCS), vrai = k % 2 === 0, B = vrai ? x.v : x.f, F = vrai ? x.f : x.v, b = un(B); return surtexte(x, [0, b].concat(mel(F).slice(0, 2)), vrai ? 'Quelle phrase est vraie ?' : 'Quelle phrase est fausse ?', vrai ? 'C’est vrai : ' + b : 'C’est faux : ' + b + ' Le texte dit autre chose.', null, true); };
  X.motnouveauF = function () { var x = un(C.DOCS), m = x.m, i = x.t.map(function (p) { return new RegExp('(^|\\s)' + m[0] + '(\\s|$)').test(p); }).indexOf(true); return surtexte(x, m, 'Que veut dire le mot « ' + m[0] + ' » ?', 'Le texte aide à deviner. « ' + Cap(m[0]) + ' » : ' + finir(m[1].charAt(0).toLowerCase() + m[1].slice(1)), [m[0], i], true); };

  /* ---------- écrire ---------- */
  X.invariablesF = function (k) {
    var x = un(k < 2 ? C.INVARIABLES.slice(0, 9) : k < 4 ? C.INVARIABLES.slice(6) : C.INVARIABLES.slice(12)), b = x[1].split('.'), plus = uniques(b.map(function (g) { return C.PAREILS[g]; }).filter(function (g) { return g && b.indexOf(g) < 0; })).slice(0, k < 2 ? 1 : 2); if (!plus.length) plus = [un(['z', 'l', 'f'])];
    return { type: 'poser', bon: b, tuiles: mel(b.concat(plus)), mot: x[0], dit: 'Écoute, et écris le mot.', voix: 'Écris le mot : ' + x[0] + '. ' + x[2], secours: 'Écris le mot ' + guil(x[0]) + '.', vue: phrase(P.insec(x[2]).replace(new RegExp(x[0], 'i'), TROU)), aide: 'On écrit toujours ' + guil(x[0]) + ' : ce mot ne change jamais.' };
  };
  X.dicteeF = function (k) { var x = un(k < 2 ? C.DICTEES.slice(0, 5) : C.DICTEES), b = x[0].split(' '); return { type: 'poser', phrase: true, bon: b, tuiles: mel(b.concat(x.slice(1, k < 1 ? 2 : 3))), dictee: x, dit: 'Écoute la phrase, et écris-la.', voix: 'Écris : ' + x[0], secours: 'Écris : ' + guil(x[0]), aide: guil(x[0]) + ' Regarde bien la fin des mots.' }; };
  X.legendeF = function (k) {
    var M = monde.MotsFr.MOTS, lui = function (m) { return Cap(P.le(m)); }, bon = P.ACTEURS.filter(function (m) { return M[m]; }), ou = un(['sur', 'sous']), b = un(Object.keys(P.DECORS).filter(function (d) { return P.DECORS[d][ou === 'sur' ? 1 : 2]; })), a = jusqua(function () { return mel(bon).slice(0, 2); }, function (t) { return monde.MotsFr.PROCHES.every(function (p) { return p.filter(function (x) { return x === t[0] || x === t[1] || x === b; }).length < 2; }); }), autre = un(Object.keys(P.DECORS).filter(function (d) { return d !== b && a.indexOf(d) < 0 && !monde.MotsFr.PROCHES.some(function (p) { return p.indexOf(d) >= 0 && p.indexOf(b) >= 0; }); })), s = [lui(a[0]), 'est', ou, P.le(b) + '.'], plus = [ou === 'sur' ? 'sous' : 'sur']; if (k > 0) plus.push(lui(a[1])); if (k > 2) plus.push(P.le(autre) + '.');
    return { type: 'poser', phrase: true, bon: s, tuiles: mel(s.concat(plus)), dessin: [a[0], ou, b], dit: 'Écris la phrase qui raconte ce dessin.', vue: '<div class="gros">' + P.scene(a[0], ou, b) + '</div>', aide: guil(s.join(' ')) };
  };
  X.troisdessinsF = function (k) { var x = un(C.DESSINS), im = x[0].split(' '), b = x.slice(1, 4); return { type: 'poser', phrase: true, classe: 'trois', bon: b, tuiles: jusqua(function () { return mel(k < 1 ? b : b.concat(x[4])); }, function (t) { return t.slice(0, 3).join() !== b.join(); }), trois: x, dit: 'Raconte les trois dessins, dans l’ordre.', vue: '<div class="bande">' + im.map(function (m, i) { return '<span><b>' + (i + 1) + '</b>' + image(m) + '</span>'; }).join('') + '</div>', aide: b.join(' ') }; };
  X.liensF = function (k) { var x = un(k < 2 ? C.LIENS.slice(0, 6) : C.LIENS); return choix(x[1], x.slice(3), { phrase: x, dit: 'Quel petit mot relie les deux idées ?', vue: phrase(x[0] + ' ' + TROU + ' ' + x[2]), aide: guil(x.slice(0, 3).join(' ')) }); };
  X.corrigerF = function (k) { var p = un(k < 2 ? C.CORRIGER.slice(0, 5) : C.CORRIGER), L = p.map(function (f) { return f.slice().sort(function (a, b) { return a < b ? -1 : 1; }); }), bon = p.map(function (f, i) { return L[i].indexOf(f[0]); }), q = accorder(L, bon, { correct: p, dit: 'Corrige cette phrase : touche les mots pour les changer.', voix: p.map(function (f) { return f[0]; }).join(' ') + ' Corrige la phrase : touche les mots pour les changer.', piste: 'Regarde la majuscule, la fin de chaque mot, et le point.', aide: guil(p.map(function (f) { return f[0]; }).join(' ')) }); q.depart = p.map(function (f, i) { return L[i].indexOf(f[f.length - 1]); }); return q; };

  /* ---------- la vignette de chaque ligne ---------- */
  function L(t) { return '<span class="tuiles">' + t.split(' ').map(function (x) { return '<b>' + x + '</b>'; }).join('') + '</span>'; }
  function F(t) { return '<span class="phrasette">' + t + '</span>'; }
  var V = { soleilF: image('soleil') + L('eil'), ailleF: image('abeille') + L('eille'), tionF: F('po<mark>ti</mark>on'), xF: image('taxi'), poissonF: image('poisson') + L('ss'), cedilleF: image('glaçon') + L('ç'), guitareF: image('guitare') + L('gu'), jambeF: image('champignon') + L('m'), accentsF: L('é è e'), eclairF: image('eclair-orage'), paquetsF: F('Le chat <mark>/</mark> dort'), clocheF: image('cloche'), souffleF: image('livre'),
    negationF: F('<mark>ne</mark> dort <mark>pas</mark>'), questionF: L('?'), changeF: F('danse, <mark>dansera</mark>'), sujetloinF: F('Ici dort <mark>un ogre</mark>.'), naturesF: L('nom verbe'), infinitifF: F('ils jouent, <mark>jouer</mark>'), femininF: F('lion, <mark>lionne</mark>'), plurielF: F('chev<mark>aux</mark>'), groupeF: image('vache') + image('vache'), enleverF: F('un <mark>gros</mark> chat'), determF: L('un une des'),
    tempsF: image('horloge'), erpresentF: F('nous jou<mark>ons</mark>'), erfuturF: F('je jouer<mark>ai</mark>'), erimparfaitF: F('je jou<mark>ais</mark>'), etretempsF: F('j’étais, je serai'), avoirtempsF: F('j’avais, j’aurai'), transformeF: F('hier <mark>→</mark> demain'), mangeonsF: F('nous man<mark>ge</mark>ons'), homoaF: L('a à'), homoetF: L('est et'), homoonF: L('on ont'), homosonF: L('son sont'),
    synonymesF: F('beau = joli'), contrairephraseF: image('tortue') + image('fusée'), prefixeF: F('<mark>in</mark>visible'), suffixeF: F('fill<mark>ette</mark>'), intrusF: image('dent') + F('dentiste'), alphabetF: L('a b c'), dicoF: image('dictionnaire'), sensF: image('glace'), recitF: image('hérisson'), sousentenduF: image('loupe'), repriseF: F('<mark>il</mark> = Hugo ?'), titreF: image('couronne'), ordrerecitF: L('1 2 3 4'), docF: image('baleine'), vraifauxF: L('vrai faux'), motnouveauF: F('butiner ?'),
    invariablesF: L('avec chez'), dicteeF: image('oreille'), legendeF: P.scene('hibou', 'sur', 'voiture'), troisdessinsF: image('lapin') + image('carotte') + image('lit'), liensF: L('mais puis'), corrigerF: image('crayon') };
  Object.keys(V).forEach(function (x) { O.vignettes[x] = V[x]; });
})(typeof window === 'undefined' ? global : window);
