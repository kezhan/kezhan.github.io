/* Le bureau des enquêtes : toute la logique et toutes les affaires tirées au sort, sans aucun dessin. verifier.js les refait dans node, avec une graine.
 * Règle d'or : une affaire n'est gardée que si, en essayant TOUS les cas possibles (L.mondes), une seule réponse convient. */
(function (R) {
  'use strict';
  var L = { source: Math.random };
  L.alea = function (g) { var a = ((g >>> 0) + 0x9e3779b9) | 0; return function () { a = (a + 0x6D2B79F5) | 0; var t = Math.imul(a ^ (a >>> 15), 1 | a); t = (t + Math.imul(t ^ (t >>> 7), 61 | t)) ^ t; return ((t ^ (t >>> 14)) >>> 0) / 4294967296; }; };
  L.entier = function (n) { return Math.floor(L.source() * n); };
  L.un = function (l) { return l[L.entier(l.length)]; };
  L.fois = function (n, f) { var l = [], i; for (i = 0; i < n; i++) l.push(f(i)); return l; };
  L.melange = function (l) { l = l.slice(); for (var i = l.length - 1; i > 0; i--) { var j = L.entier(i + 1), x = l[i]; l[i] = l[j]; l[j] = x; } return l; };
  // tous les mondes de n choses vraies (1) ou fausses (0) : 2 × 2 × 2…
  L.mondes = function (n) { return L.fois(Math.pow(2, n), function (m) { return L.fois(n, function (i) { return m >> i & 1; }); }); };
  L.compte = function (v) { return v.reduce(function (a, b) { return a + b; }, 0); };

  /* ---------- et, ou, non : une formule est une petite liste, ['et', a, b] ; un nombre est une lampe ---------- */
  L.vaut = function (f, v) {
    if (typeof f === 'number') return !!v[f]; var a = L.vaut(f[1], v), b = f.length > 2 && L.vaut(f[2], v);
    return f[0] === 'non' ? !a : f[0] === 'et' ? a && b : f[0] === 'ou' ? a || b : f[0] === 'xou' ? a !== b : f[0] === 'si' ? !a || b : a === b;      // 'pareil'
  };
  L.LAMPES = ['rouge', 'bleue', 'jaune', 'verte'];

  /* ---------- le coffre : des indices, une seule façon d'allumer les lampes ---------- */
  L.tient = function (q, v) { return q.f ? L.vaut(q.f, v) : L.compte(v) === q.n; };
  L.ouvre = function (l, n) { return L.mondes(n).filter(function (v) { return l.every(function (q) { return L.tient(q, v); }); }); };
  L.indices = function (n, direct) {
    var N = L.LAMPES, l = [], i, j; function maj(t) { return t.charAt(0).toUpperCase() + t.slice(1); }
    for (i = 0; i < n; i++) { if (direct) l.push({ f: ['non', i], t: 'La ' + N[i] + ' est éteinte.' }, { f: ['et', i, i], t: 'La ' + N[i] + ' est allumée.' });
      for (j = 0; j < n; j++) if (i !== j) { l.push({ f: ['si', i, j], t: 'Si la ' + N[i] + ' est allumée, alors la ' + N[j] + ' aussi.' }, { f: ['si', ['non', i], j], t: 'Si la ' + N[i] + ' est éteinte, alors la ' + N[j] + ' est allumée.' });
        if (i < j) l.push({ f: ['et', i, ['non', j]], t: maj('la ') + N[i] + ' est allumée et la ' + N[j] + ' est éteinte.', gros: 1 }, { f: ['ou', i, j], t: 'La ' + N[i] + ' ou la ' + N[j] + ' est allumée, ou les deux.' }, { f: ['xou', i, j], t: 'La ' + N[i] + ' ou la ' + N[j] + ' est allumée, mais pas les deux.' }, { f: ['pareil', i, j], t: 'La ' + N[i] + ' et la ' + N[j] + ' sont dans le même état.' }); } }
    l.push({ n: 1, t: 'Une seule lampe est allumée.' }); if (n > 2) l.push({ n: 2, t: 'Deux lampes sont allumées, pas plus.' }); return l;
  };
  // n lampes, k indices : une seule solution, et chaque indice est utile (sans lui, il y en aurait plusieurs)
  L.coffre = function (n, k, direct) {
    var P = L.indices(n, direct).filter(function (q) { return direct || !q.gros; }), l, s;
    for (;;) { l = L.melange(P).slice(0, k); s = L.ouvre(l, n); if (s.length === 1 && L.compte(s[0]) && l.every(function (_, i) { return L.ouvre(l.filter(function (_, j) { return j !== i; }), n).length > 1; })) return { n: n, l: l.map(function (q) { return q.f ? { f: q.f, t: q.t } : { n: q.n, t: q.t }; }), sol: s[0] }; }
  };

  /* ---------- si… alors : ce qu'on peut conclure, en regardant tous les mondes où la règle tient ---------- */
  // sait : 'p1' (la première chose est vraie), 'p0', 'q1', 'q0'. Rend 'oui', 'non' ou 'ignore' pour l'autre chose.
  L.conclure = function (sait) { var i = sait[0] === 'p' ? 0 : 1, l = L.mondes(2).filter(function (v) { return (!v[0] || v[1]) && v[i] === +sait[1]; }).map(function (v) { return v[1 - i]; }); return l.every(Boolean) ? 'oui' : l.some(Boolean) ? 'ignore' : 'non'; };
  // chaque règle : [la règle, dit vrai, dit faux, question] pour p puis pour q
  L.REGLES = [
    { r: 'Si la cloche sonne, alors Moka aboie.', p: ['La cloche sonne.', 'La cloche ne sonne pas.', 'La cloche sonne-t-elle ?'], q: ['Moka aboie.', 'Moka n’aboie pas.', 'Moka aboie-t-il ?'] },
    { r: 'Si le phare est allumé, alors le gardien est là.', p: ['Le phare est allumé.', 'Le phare est éteint.', 'Le phare est-il allumé ?'], q: ['Le gardien est là.', 'Le gardien n’est pas là.', 'Le gardien est-il là ?'] },
    { r: 'Si Zoé met ses bottes, alors Zoé prend son parapluie.', p: ['Zoé met ses bottes.', 'Zoé ne met pas ses bottes.', 'Zoé met-elle ses bottes ?'], q: ['Zoé prend son parapluie.', 'Zoé ne prend pas son parapluie.', 'Zoé prend-elle son parapluie ?'] },
    { r: 'Si le four est chaud, alors la lampe du four est rouge.', p: ['Le four est chaud.', 'Le four n’est pas chaud.', 'Le four est-il chaud ?'], q: ['La lampe est rouge.', 'La lampe n’est pas rouge.', 'La lampe est-elle rouge ?'] },
    { r: 'Si le train arrive, alors la barrière est baissée.', p: ['Le train arrive.', 'Aucun train n’arrive.', 'Un train arrive-t-il ?'], q: ['La barrière est baissée.', 'La barrière est levée.', 'La barrière est-elle baissée ?'] }
  ];
  L.regle = function (sait) { var i = L.entier(L.REGLES.length), g = L.REGLES[i], c = sait[0], a = c === 'p' ? 'q' : 'p'; return { r: g.r, sait: sait, fait: g[c][sait[1] === '1' ? 0 : 1], demande: g[a][2], rep: L.conclure(sait) }; };

  /* ---------- quelles cartes retourner ? Une face dit p ou non-p, l'autre q ou non-q ---------- */
  L.CARTES = [
    { r: 'Si un enfant va dans le grand bain, alors il a un bracelet.', bref: ['le grand bain', 'le petit bain', 'un bracelet', 'pas de bracelet'], im: ['grand', 'petit', 'bracelet', 'sans'], mots: ['grand bain', 'petit bain', 'bracelet', 'sans bracelet'] },
    { r: 'Si un colis est fragile, alors il a un ruban rouge.', bref: ['un colis fragile', 'un colis solide', 'un ruban rouge', 'un ruban bleu'], im: ['fragile', 'solide', 'rrouge', 'rbleu'], mots: ['fragile', 'solide', 'ruban rouge', 'ruban bleu'] },
    { r: 'Si une face montre un chat, alors l’autre face est jaune.', bref: ['un chat', 'un lapin', 'du jaune', 'du bleu'], im: ['chat', 'lapin', 'jaune', 'bleu'], mots: ['chat', 'lapin', 'jaune', 'bleu'] },
    { r: 'Si une face montre une étoile, alors l’autre face est un nombre pair.', bref: ['une étoile', 'une lune', 'le nombre 4', 'le nombre 7'], im: ['etoile', 'lune', 'n4', 'n7'], mots: ['étoile', 'lune', '4, pair', '7, impair'] }
  ];
  // une carte montre un côté (0 : p, 1 : q) et sa valeur ; elle est utile si, avec une face cachée possible, la règle serait fausse
  L.utile = function (c) { return [0, 1].some(function (h) { var p = c.cote ? h : c.v, q = c.cote ? c.v : h; return p && !q; }); };
  L.quatre = function (t) { var l = L.melange([{ cote: 0, v: 1 }, { cote: 0, v: 0 }, { cote: 1, v: 1 }, { cote: 1, v: 0 }]); l.forEach(function (c) { c.h = L.entier(2); }); return { t: t, l: l, pris: [0, 0, 0, 0], vue: 0 }; };
  L.face = function (cote, v) { return cote * 2 + (v ? 0 : 1); };      // l'indice dans bref, im et mots
  L.menteuse = function (c) { var p = c.cote ? c.h : c.v, q = c.cote ? c.v : c.h; return !!(p && !q); };

  /* ---------- l'île : chacun dit toujours vrai, ou ment toujours ---------- */
  L.NOMS = ['Ada', 'Milo', 'Lune', 'Taro', 'Nino', 'Inès', 'Sami', 'Rosa'];
  L.phrases = function (i, n) {      // ce que l'habitant i peut dire : genre, puis qui
    var l = [], j, k; for (j = 0; j < n; j++) if (j !== i) { l.push(['ment', j], ['vrai', j], ['deux', j], ['pareil', j], ['un', j]); for (k = j + 1; k < n; k++) if (k !== i) l.push(['oumentent', j, k], ['mentent', j, k]); } return l;
  };
  L.croire = function (i, q, v) { var a = v[q[1]], b = v[q[2]]; return { ment: !a, vrai: !!a, deux: !v[i] && !a, pareil: v[i] === a, un: v[i] !== a, oumentent: !a || !b, mentent: !a && !b }[q[0]]; };
  L.parole = function (q, N) { var a = N[q[1]], b = N[q[2]]; return { ment: a + ' ment.', vrai: a + ' dit vrai.', deux: a + ' et moi, nous mentons.', pareil: a + ' et moi, on est de la même sorte.', un: a + ' ou moi : un seul des deux ment.', oumentent: a + ' ment, ou ' + b + ' ment, ou les deux.', mentent: a + ' et ' + b + ' mentent.' }[q[0]]; };
  L.possible = function (dits, v) { return dits.every(function (q, i) { return !q || !!v[i] === L.croire(i, q, v); }); };
  L.habitants = function (dits) { return L.mondes(dits.length).filter(function (v) { return L.possible(dits, v); }); };
  L.ile = function (n, tour) { var N = L.melange(L.NOMS).slice(0, n), d, s; for (;;) { d = L.fois(n, function (i) { return L.un(L.phrases(i, n)); }); if (tour === 0) d = [['deux', 1], null]; s = L.habitants(d); if (s.length === 1 && (n < 3 || L.compte(s[0]) > 0 && L.compte(s[0]) < 3) && (tour === 0 || new Set(d.map(String)).size === n)) return { noms: N, dits: d, sol: s[0], v: L.fois(n, function () { return -1; }) }; } };

  /* ---------- une seule question au gardien ---------- */
  L.QUESTIONS = ['Le trésor est-il à gauche ?', 'Dis-tu toujours vrai ?', 'Si je te demandais « Est-il à gauche ? », dirais-tu oui ?'];
  L.repond = function (q, vrai, gauche) { function dit(t) { return vrai ? t : !t; } return q === 0 ? dit(gauche) : q === 1 ? dit(vrai) : dit(dit(gauche)); };
  L.GARDES = [[true, true], [true, false], [false, true], [false, false]];      // [dit vrai, le trésor est à gauche]
  L.sure = function (q) { return L.GARDES.every(function (g) { return L.repond(q, g[0], g[1]) === g[1]; }); };

  /* ---------- le gâteau : relier tous les points, compter les parts. On découpe vraiment. ---------- */
  L.ANGLES = [-1.45, 0.05, 1.25, 2.2, 3.05, 4.02];      // choisis pour que trois traits ne passent jamais par le même point
  L.parts = function (n, rayon) {
    var q = rayon || 100, l = [L.fois(120, function (i) { return [q * Math.cos(i * Math.PI / 60), q * Math.sin(i * Math.PI / 60)]; })], P = L.ANGLES.slice(0, n).map(function (a) { return [q * Math.cos(a), q * Math.sin(a)]; }), i, j;
    function couper(A, B) { var s = []; l.forEach(function (C) { var g = [], d = []; C.forEach(function (p, k) { var r = C[(k + 1) % C.length], a = cote(p), b = cote(r); if (a >= 0) g.push(p); if (a <= 0) d.push(p); if (a * b < 0) { var m = a / (a - b), x = [p[0] + m * (r[0] - p[0]), p[1] + m * (r[1] - p[1])]; g.push(x); d.push(x); } }); [g, d].forEach(function (z) { if (L.aire(z) > 1e-6 * q * q) s.push(z); }); }); l = s; function cote(p) { var v = (B[0] - A[0]) * (p[1] - A[1]) - (B[1] - A[1]) * (p[0] - A[0]); return Math.abs(v) < 1e-9 ? 0 : v; } }
    for (i = 0; i < n; i++) for (j = i + 1; j < n; j++) couper(P[i], P[j]); return l;
  };
  L.aire = function (l) { var s = 0; l.forEach(function (p, i) { var r = l[(i + 1) % l.length]; s += p[0] * r[1] - p[1] * r[0]; }); return Math.abs(s) / 2; };

  /* ---------- les paroles qui trompent. genre : raison (on peut vérifier, et cela parle du sujet), foule, vedette, apres, flatte, presse, personne ---------- */
  L.PUBS = [
    { nom: 'Les chaussettes Zimbulo', im: 'chaussettes', raison: 'Lavées 50 fois : aucun trou.', foule: 'Tout le monde en porte !', vedette: 'Un grand chanteur les adore.', apres: 'Lou les a mises, puis Lou a gagné.', presse: 'Vite, il n’en reste presque plus !' },
    { nom: 'La colle Gluboufi', im: 'colle', raison: 'Elle a tenu 5 kilos pendant un jour.', foule: 'Déjà un million de fans !', vedette: 'Une star du cinéma la conseille.', apres: 'Tim l’achète, et Tim a une bonne note.', presse: 'Achète-la avant ce soir !' },
    { nom: 'Le sac Patoufal', im: 'sac', raison: 'Il pèse 400 grammes, vérifie !', foule: 'Toute l’école veut le même !', vedette: 'Un champion de tennis l’a choisi.', apres: 'Ana l’a pris, puis Ana a eu un vélo.', presse: 'Demain, ce sera trop tard !' },
    { nom: 'La lampe Loupiglou', im: 'lampe', raison: 'Elle éclaire 20 heures sans recharge.', foule: 'Tes voisins l’ont tous !', vedette: 'La reine des clowns la trouve super.', apres: 'Max l’allume, et la pluie s’arrête.', presse: 'Dépêche-toi, l’offre finit !' }
  ];
  L.pub = function (i, genres) { var p = L.PUBS[i], g = L.melange(genres); return { nom: p.nom, im: p.im, g: g, t: g.map(function (k) { return p[k]; }) }; };
  L.POURQUOI = { raison: 'Cela parle du produit, et on peut le vérifier.', foule: 'Tout le monde peut se tromper ensemble. Le nombre de gens ne dit pas si c’est vrai.', vedette: 'Être célèbre ne fait pas de quelqu’un un spécialiste. Et une publicité, c’est souvent payé.', apres: 'Après ne veut pas dire à cause de. C’était peut-être un hasard.', presse: 'On te presse pour que tu n’aies pas le temps de réfléchir.', personne: 'Cette phrase attaque quelqu’un. Elle ne dit rien de l’idée.' };
  L.DEBATS = [
    { q: 'Faut-il planter un arbre dans la cour ?', raison: 'Oui : en été, il fera de l’ombre.', personne: 'Non : c’est Tortue qui le dit !', foule: 'Oui : toutes les autres écoles en ont.', apres: 'Non : un jour, on a planté, puis il a plu.' },
    { q: 'Faut-il ranger les jeux le soir ?', raison: 'Oui : sur le sol, on peut trébucher.', personne: 'Non : Tortue a peur de tout.', foule: 'Non : personne ne le fait.', apres: 'Oui : j’ai rangé, puis on a eu du gâteau.' },
    { q: 'Faut-il fermer la porte en hiver ?', raison: 'Oui : l’air froid entre par la porte.', personne: 'Non : Tortue est trop petite pour savoir.', foule: 'Non : chez les voisins, c’est ouvert.', apres: 'Oui : elle était fermée, et on a gagné.' }
  ];
  L.debat = function (i, genres) { var d = L.DEBATS[i], g = L.melange(genres); return { q: d.q, g: g, t: g.map(function (k) { return d[k]; }), qui: L.melange(['renard', 'lapin', 'ours', 'chat']) }; };

  /* ---------- la vitrine : des poissons et des crabes ---------- */
  L.TEINTES = ['rouge', 'bleu', 'jaune'];
  function bete(k, c, h) { return { k: k, c: c, h: h ? 1 : 0 }; }
  // « Tous les poissons sont rouges » : un seul poisson le contredit, et des crabes d'autres couleurs essaient de tromper
  L.contre = function () { var c = L.entier(3), a = (c + 1 + L.entier(2)) % 3, k = L.entier(2); return { k: k, c: c, l: L.melange(L.fois(5, function (i) { return bete(k, i ? c : a, L.entier(2)); }).concat(L.fois(5, function (i) { return bete(1 - k, i < 3 ? (c + 1 + i % 2) % 3 : c, L.entier(2)); }))) }; };
  // « Il existe un poisson bleu avec un chapeau » : un seul dans la vitrine
  L.existe = function () { var k = L.entier(2), c = L.entier(3), l = [bete(k, c, 1)]; while (l.length < 10) { var b = bete(L.entier(2), L.entier(3), L.entier(2)); if (b.k !== k || b.c !== c || !b.h) l.push(b); } return { k: k, c: c, l: L.melange(l) }; };

  R.Logique = L; if (typeof module !== 'undefined') module.exports = L;
})(typeof window !== 'undefined' ? window : globalThis);
