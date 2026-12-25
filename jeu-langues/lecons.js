// Les leçons : quels mots, quelles questions, dans quel ordre. Rien d'affiché ici ; verifier.js s'en sert dans Node.
// Chaque mot est rangé dans une boîte de 0 à 6 : juste, il monte et revient plus tard ; faux, il redescend et revient demain.
(function (r) {
  'use strict';
  if (typeof module !== 'undefined' && module.exports) { require('./vraies.js'); require('./histoires.js'); }
  var D = typeof module !== 'undefined' && module.exports ? require('./donnees.js') : r.Cours, M = D.MOTS, L = {};
  var DELAI = [0, 1, 2, 4, 8, 16, 30], LETTRES = 'ABCDEFGHIJ', ABSTRAITS = { salut: 1, parler: 1, jours: 1 };
  L.LANGUES = { lb: { nom: 'luxembourgeois', titre: 'Lëtzebuergesch', salut: 'Moien !', code: 'lb-LU', ami: 'leiwchen' }, de: { nom: 'allemand', titre: 'Deutsch', salut: 'Hallo !', code: 'de-DE', ami: 'barli' }, en: { nom: 'anglais', titre: 'English', salut: 'Hello !', code: 'en-GB', ami: 'plumix' }, zh: { nom: 'chinois', titre: '中文', salut: '你好！', code: 'zh-CN', ami: 'long' } };
  L.TOUTES = ['lb', 'de', 'en', 'zh'];
  // les amis évoluent avec les chapitres finis ; après la dernière forme, ils deviennent légendaires
  L.FORMES = { lb: [[0, 'Léiwchen'], [3, 'Léiwor'], [9, 'Melusino'], [13, 'Sonneléiw']], de: [[0, 'Bärli'], [3, 'Bärfurst'], [9, 'Kaiserbär'], [13, 'Sternbär']], en: [[0, 'Plumix'], [3, 'Plumator'], [9, 'Plumo-Céleste'], [13, 'Plumoon']], zh: [[0, 'Xiaolong', '小龙, le petit dragon'], [2, 'Yulong', '玉龙, le dragon de jade'], [6, 'Feilong', '飞龙, le dragon qui vole'], [11, 'Tianlong', '天龙, le dragon du ciel']] };
  L.LEGENDE = 16;
  L.stade = function (l, faits) {
    var n = D.CHAPITRES.filter(function (c) { return L.fini(c, faits); }).length, F = L.FORMES[l], f = F.filter(function (x) { return n >= x[0]; }).length, or = n >= L.LEGENDE, apres = or ? 0 : f < F.length ? F[f][0] : L.LEGENDE;
    return { forme: f, legende: or, rang: f + (or ? 1 : 0), reste: apres ? apres - n : 0, nom: F[f - 1][1] };
  };
  L.chapitre = function (id) { return D.CHAPITRES.filter(function (c) { return c.id === id; })[0]; };
  L.abstrait = function (id) { return !!ABSTRAITS[L.duChapitre(id)]; };
  var CHEZ = {}; D.CHAPITRES.forEach(function (c) { c.mots.forEach(function (m) { CHEZ[m] = c.id; }); }); L.duChapitre = function (m) { return CHEZ[m]; };
  // les chapitres montrés à ce niveau (un niveau se lit comme un âge) ; un chapitre commencé reste montré
  L.visibles = function (d, commence) { return D.CHAPITRES.filter(function (c) { var a = c.verbe ? 8.5 : c.genre === 'phrases' ? c.id === 'phrases1' ? 6.5 : c.id === 'phrases2' ? 7.5 : 8.5 : c.id === 'grands' || c.id === 'parler' ? 6 : 0; return d >= a || commence && commence(c.id); }); };
  // les leçons d'un chapitre : trois à cinq mots chacune, puis « Z », le défi
  L.parties = function (c) {
    if (c.verbe) return ['A']; var n = c.genre === 'phrases' ? Math.ceil(c.phrases.length / 5) : Math.ceil(c.mots.length / 4), l = []; for (var i = 0; i < n; i++) l.push(LETTRES[i]); l.push('Z'); return l;
  };
  L.contenu = function (c, p) { var t = c.genre === 'phrases' ? c.phrases : c.mots, n = L.parties(c).length - 1, i = LETTRES.indexOf(p); return p === 'Z' ? t.slice() : t.slice(Math.round(i * t.length / n), Math.round((i + 1) * t.length / n)); };
  L.fini = function (c, faits) { var p = L.parties(c); return (faits[c.id + 'Z'] || 0) >= 2 || p.every(function (x) { return x === 'Z' || faits[c.id + x]; }); };
  L.suite = function (c, faits) { return L.parties(c).filter(function (x) { return !faits[c.id + x]; })[0] || 'Z'; };

  // ---- les mots
  L.nu = function (id, l) { return M[id][l].replace(/^(d’|d'|de |den |der |die |das )/, ''); };                 // sans son petit mot
  L.article = function (id, l) {
    var t = M[id][l], x; if (l === 'zh') return ''; if (l === 'en') return M[id].fr.match(/^(les|le raisin|le pain|le lait|le riz|le fromage|l’eau|le chocolat|la pluie|la neige|le vent|l’école|le soleil|la lune|la glace|les nouilles)/) || !/^(le |la |l’)/.test(M[id].fr) || /s$/.test(t) && t !== 'bus' || /^(mum|dad|hair)$/.test(t) ? '' : /^[aeiou]/i.test(t) ? 'an' : 'a';
    x = /^(d’|d'|de |den |der |die |das )/.exec(t); return x ? x[1].trim().replace("'", '’') : '';
  };
  L.ARTICLES = { lb: ['de', 'den', 'd’'], de: ['der', 'die', 'das'], en: ['a', 'an'] };
  L.epelable = function (id, l, d) { if (l === 'zh') return /^[\u4e00-\u9fff]{2,4}$/.test(M[id].zh) ? M[id].zh : ''; var t = L.nu(id, l).replace(/[!?.]/g, ''); return !/[\s’'-]/.test(t) && t.length > 1 && t.length <= (d < 7.5 ? 6 : d < 9 ? 8 : 12) ? t : ''; };
  L.phrase = function (t, l) { return l === 'zh' ? t.replace(/[_ ]/g, '') : t.replace(/_/g, ' '); };
  // les étiquettes d'une phrase : la ponctuation reste au bout, « D'Kaz » ne se coupe pas
  L.etiquettes = function (t) { return t.replace(/[.!?。！？]$/, '').split(' ').map(function (x) { return x.replace(/_/g, ' '); }); };

  // ---- les questions
  function melange(a, h) { a = a.slice(); for (var i = a.length - 1; i > 0; i--) { var j = Math.floor(h() * (i + 1)), x = a[i]; a[i] = a[j]; a[j] = x; } return a; }
  L.melange = melange;
  function voisins(id, l, n, h, cle) {      // d'autres mots du même chapitre, jamais un mot qui se dit ou s'écrit pareil
    var pris = {}; pris[L.nu(id, l).toLowerCase()] = 1; pris['·' + M[id].e] = 1; return melange(L.chapitre(CHEZ[id]).mots, h).filter(function (x) { var k = L.nu(x, l).toLowerCase(), e = '·' + M[x].e; if (x === id || pris[k] || pris[e]) return false; pris[k] = pris[e] = 1; return true; }).slice(0, n);
  }
  // les tons du chinois : la même syllabe, quatre mélodies ; on en change une
  var TONS = ['aāáǎà', 'eēéěè', 'iīíǐì', 'oōóǒò', 'uūúǔù', 'üǖǘǚǜ'];
  L.tons = function (p, h) {
    var s = p.split(' '), r = [p], k = melange(s.map(function (x, i) { return i; }).filter(function (i) { return /[āáǎàēéěèīíǐìōóǒòūúǔùǖǘǚǜ]/.test(s[i]); }), h), n = 0; if (!k.length) return r;
    while (r.length < 3 && n++ < 40) { var i = k[n % k.length], t = 1 + Math.floor(h() * 4), y = s.slice(); y[i] = y[i].replace(/[āáǎàēéěèīíǐìōóǒòūúǔùǖǘǚǜ]/, function (c) { return TONS.filter(function (g) { return g.indexOf(c) > 0; })[0][t]; }); y = y.join(' '); if (r.indexOf(y) < 0) r.push(y); }
    return melange(r, h);
  };
  L.question = function (id, l, force, d, h) {
    var type, n, t = L.epelable(id, l, d), a = L.article(id, l);
    if (d < 6) type = 'image';
    else if (d < 9) type = force <= 0 ? 'image' : force === 1 ? h() < .5 ? 'mot' : 'ecoute' : force === 2 ? t ? 'lettres' : 'mot' : a && h() < .4 ? 'article' : t && h() < .6 ? 'lettres' : 'traduire';
    else type = force <= 0 ? h() < .5 ? 'image' : 'ecoute' : force === 1 ? h() < .5 ? 'traduire' : 'sens' : a && h() < .35 ? 'article' : t ? 'lettres' : 'traduire';
    if (l === 'zh' && d >= 7 && force >= 1 && type !== 'image' && h() < .3) return { t: 'ton', id: id, choix: L.tons(M[id].p, h), bon: M[id].p };
    if (type === 'article') return { t: type, id: id, choix: L.ARTICLES[l], bon: a };
    if (type === 'lettres') { var p = t.split(''), plus = l === 'zh' ? melange(voisins(id, l, 9, h).map(function (x) { return M[x].zh[0]; }), h).filter(function (x, i, a) { return p.indexOf(x) < 0 && a.indexOf(x) === i; }).slice(0, d < 9 ? 1 : 3) : d < 9 ? [] : melange('aeinrstoulmgk'.split('').filter(function (x) { return p.indexOf(x) < 0; }), h).slice(0, 2); return { t: type, id: id, mot: t, tuiles: melange(p.concat(plus), h), dicte: force >= 4 && d >= 9 }; }
    n = d < 6 ? Math.min(3, 1 + Math.max(0, force) + (d >= 5 ? 1 : 0)) : 3; return { t: type, id: id, choix: melange([id].concat(voisins(id, l, n, h)), h), bon: id };
  };
  L.questionPhrase = function (id, l, d, h) {
    var p = D.PHRASES[id], m = L.etiquettes(p[l][0]), x = d >= 9 && p.x ? [p.x[l]] : []; return { t: 'phrase', id: id, mots: m, tuiles: melange(m.concat(x), h), ecoute: (l === 'zh' || l !== 'lb' && p.son) && d >= 9 && h() < .4 };
  };
  L.phraseJuste = function (id, l, suite) { var dit = suite.join(' ').toLowerCase(); return D.PHRASES[id][l].some(function (t) { return L.etiquettes(t).join(' ').toLowerCase() === dit; }); };
  // une leçon entière ; mots : { id: [boîte, jour] } ; dus : des mots d'autres chapitres à revoir
  L.lecon = function (l, c, p, d, mots, dus, h) {
    var s = [], w = L.contenu(c, p), b = function (x) { return mots[x] ? mots[x][0] : 0; }, i;
    if (c.verbe) {
      s.push({ t: 'tableau', verbe: c.id }); [0, 1].forEach(function () { melange([0, 1, 2, 3, 4, 5], h).forEach(function (k) { var v = c.verbe[l].map(function (x) { x = x.split('|'); return l === 'zh' ? [x[1], x[0]] : x; }), f = []; v.forEach(function (x) { if (f.indexOf(x[1]) < 0) f.push(x[1]); }); s.push({ t: 'verbe', verbe: c.id, k: k, choix: melange(f, h), bon: v[k][1] }); }); }); return s;
    }
    if (c.genre === 'phrases') { (p === 'Z' ? melange(w, h).slice(0, 8) : w).forEach(function (x) { if (p !== 'Z') s.push({ t: 'modele', id: x }); s.push(L.questionPhrase(x, l, d, h)); }); return s; }
    if (p === 'Z') { melange(w, h).slice(0, d < 6 ? 6 : 12).forEach(function (x) { s.push(L.question(x, l, Math.max(2, b(x)), d, h)); }); return s; }
    for (i = 0; i < w.length; i += 2) { var deux = w.slice(i, i + 2); deux.forEach(function (x) { if (b(x) < 2) s.push({ t: 'carte', id: x }); }); melange(deux, h).forEach(function (x) { s.push(L.question(x, l, b(x), d, h)); }); }
    melange(w, h).forEach(function (x) { s.push(L.question(x, l, b(x) + 1, d, h)); });
    if (d >= 6) { melange(w, h).slice(0, 3).forEach(function (x) { s.push(L.question(x, l, b(x) + 2, d, h)); }); (dus || []).slice(0, 2).forEach(function (x) { s.push(L.question(x, l, b(x), d, h)); }); }
    if (d >= 5) s.push({ t: 'parle', id: w[Math.floor(h() * w.length)] });
    return s;
  };
  L.revision = function (l, dus, d, mots, h) { return melange(dus.slice(0, d < 6 ? 6 : 10), h).map(function (x) { return L.question(x, l, mots[x][0], d, h); }); };
  L.dus = function (mots, jour) { return Object.keys(mots).filter(function (x) { return M[x] && mots[x][1] <= jour; }).sort(function (a, b) { return mots[a][1] - mots[b][1] || mots[a][0] - mots[b][0]; }); };
  L.range = function (mots, id, juste, jour, sait) { var b = mots[id] ? mots[id][0] : 0; b = juste ? Math.min(6, Math.max(b + 1, sait ? 3 : 0)) : Math.max(0, b - 1); mots[id] = [b, jour + (juste ? DELAI[b] : 1)]; };
  L.etoiles = function (justes, total) { var x = total ? justes / total : 1; return x >= .9 ? 3 : x >= .7 ? 2 : 1; };
  // ---- les vraies phrases de lod.lu (vraies.js), dites en entier par ses voix : en luxembourgeois seulement
  var V = D.VRAIES || {}, SES = {}; Object.keys(V).forEach(function (v) { (SES[V[v][0]] = SES[V[v][0]] || []).push(v); });
  L.calcul = function (v) { return /=/.test(V[v][2]); };
  L.vraiesDe = function (mots, d) { return [].concat.apply([], mots.map(function (m) { return SES[m] || []; })).filter(function (v) { return d >= 6.5 || !L.calcul(v) && !L.abstrait(V[v][0]); }); };
  function dedans(m, t) { return t.toLowerCase().indexOf(L.nu(m, 'lb').toLowerCase()) >= 0 || (' ' + t.toLowerCase().replace(/[’',.!?]/g, ' ')).indexOf(' ' + L.nu(m, 'lb').toLowerCase().slice(0, 4)) >= 0; }
  L.vraie = function (v, d, h) {
    var p = V[v], m = p[0], c;
    // petit : quel mot de la phrase as-tu reconnu ? les autres images ne sont jamais dans la phrase. Plus grand : que veut dire la phrase ?
    if (d < 6.5) return { t: 'vraieimage', id: v, m: m, choix: melange([m].concat(voisins(m, 'lb', 9, h).filter(function (x) { return !dedans(x, p[1]); }).slice(0, d < 5 ? 1 : 2)), h), bon: m };
    c = melange(Object.keys(V).filter(function (x) { return x !== v && L.calcul(x) === L.calcul(v) && V[x][0] !== m && V[x][2] !== p[2]; }), h);
    if (!L.calcul(v)) c.sort(function (a, b) { return Math.abs(V[a][2].length - p[2].length) - Math.abs(V[b][2].length - p[2].length); }), c = melange(c.slice(0, 12), h);
    return { t: 'vraie', id: v, choix: melange([v].concat(c.slice(0, 2)), h), bon: v, cache: d >= 9 };
  };
  // toute une leçon de vraies phrases, avec les mots déjà appris
  L.ecoutes = function (mots, d, h) { return melange(L.vraiesDe(Object.keys(mots), d), h).slice(0, d < 6.5 ? 5 : 8).map(function (v) { return L.vraie(v, d, h); }); };
  var lecon = L.lecon; L.lecon = function (l, c, p, d, mots, dus, h) {
    var s = lecon(l, c, p, d, mots, dus, h), v = l === 'lb' && !c.verbe && c.genre !== 'phrases' ? melange(L.vraiesDe(L.contenu(c, p), d), h).slice(0, d < 6.5 ? 1 : 2).map(function (x) { return L.vraie(x, d, h); }) : [];
    if (v.length) s.splice.apply(s, [s.length && s[s.length - 1].t === 'parle' ? s.length - 1 : s.length, 0].concat(v)); return s;
  };
  // ---- les petites histoires (histoires.js) : on l'écoute image par image, on reconnaît ses phrases, puis on répond à des questions
  L.histoires = function (l) { return (D.HISTOIRES || {})[l] || []; };
  L.pages = function (l, H) { return H.ph.map(function (x) { var i = x.indexOf(' '); return i < 0 ? { id: x, e: D.PHRASES[x].e } : { id: x.slice(0, i), e: x.slice(i + 1) }; }); };
  L.histoire = function (l, H, d, h) {
    var P = L.pages(l, H), s = P.map(function (p, i) { return { t: 'page', id: p.id, e: p.e, n: i + 1, sur: P.length, cache: d >= 8 }; });
    melange(P, h).slice(0, d < 6.5 ? 3 : 2).forEach(function (p) { s.push({ t: 'scenes', id: p.id, e: p.e, choix: melange([p].concat(melange(P.filter(function (x) { return x !== p; }), h).slice(0, d < 5 ? 1 : 2)), h), bon: p.id }); });
    melange(H.q, h).slice(0, d < 5 ? 2 : d < 8 ? 3 : 4).forEach(function (q) { s.push({ t: 'compris', q: q[0], choix: melange([q[1]].concat(melange(q.slice(2), h).slice(0, d < 5 ? 1 : 2)), h), bon: q[1] }); });
    // les plus avancés réécrivent une phrase de l'histoire
    if (d >= 7 && l !== 'lb') s.push(L.questionPhrase(P[Math.floor(h() * P.length)].id, l, d, h));
    return s;
  };
  if (typeof module !== 'undefined' && module.exports) module.exports = L; else r.Lecons = L;
})(typeof window !== 'undefined' ? window : globalThis);
