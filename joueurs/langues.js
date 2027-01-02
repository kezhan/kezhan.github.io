/* Les langues : le jeu reste écrit en français, ce fichier traduit ce qui se voit et ce qui se dit. Chargé par joueurs.js, avant le reste de la page si la langue choisie n'est pas le français, après coup sinon.
 * Rien à changer dans un jeu : ses textes vont dans joueurs/textes/LANGUE/jeu-x.js, { "la phrase française": "the English sentence" }. Le mode d'emploi : outils-jeux/tickets/SAVOIR.md, « Traduire un jeu ». Le contrôle : outils-jeux/langues.js.
 * Une page sans son fichier reste en français, voix comprise. Une phrase sans traduction reste en français tout entière.
 * Le code du jeu ne voit que le français : textContent, getAttribute, document.title rendent la phrase d'origine ; innerText rend ce qui est affiché.
 * Une langue de plus : un dossier dans joueurs/textes/ (fiche.json et ses textes), puis « node outils-jeux/langues.js --ecrire ». */
(function (W) {
  'use strict';
  if (W.Langues) return;
  var D = document, L = W.LANGUES || { langues: {}, pages: {}, fichiers: {} }, ICI = D.currentScript ? D.currentScript.src.replace(/langues\.js.*$/, '') : '../joueurs/', J = W.Joueurs;
  var langue = J && J.langue ? J.langue() : 'fr', fiche = L.langues[langue] || null, actif = false, exact = Object.create(null), modeles = [], cache = Object.create(null), taille = 0, attendus = 0, gardes = Object.create(null), charges = {}, entendre = [], prononcer = [], lecteurs = [], citations = false, nomsSeuls = false, sages = false;
  var LETTRES = /[A-Za-z\u00c0-\u024f]{2}|[\u00e0-\u00f6\u00f8-\u00ff]|\u00c0(?= )/, FORMULE = /^[\s\d.,+\u2212\u2013\u00d7\u00f7=%\u20ac()?:<>/-]*(?:km|m|cm|mm|kg|g|mg|l|L|cl|ml|\u00b0C|\u00b0|min|s|h|m\u00b2|cm\u00b2|km\/h|m\/s)?\s*$/;
  var MOIS = 'janvier février mars avril mai juin juillet août septembre octobre novembre décembre'.split(' '), JOURS = 'dimanche lundi mardi mercredi jeudi vendredi samedi'.split(' ');
  var NOMBRE = '[\u2212-]?\\d+(?: \\d{3})*(?:,\\d+)?', HEURE = '\\d{1,2} ?h(?: ?\\d{1,2})?', DATE = '(?:(?:' + JOURS.join('|') + ')(?: (?:1er|\\d{1,2}) (?:' + MOIS.join('|') + ')(?: \\d{4})?)?|(?:1er|\\d{1,2}) (?:' + MOIS.join('|') + ')(?: \\d{4})?)', LADATE = new RegExp('^' + DATE + '$', 'i');

  /* ---------- le dictionnaire ---------- */
  function propre(t) { return String(t).replace(/[\s\u00a0\u202f\u2009]+/g, ' ').replace(/[\u2060\u200b\u00ad]/g, '').replace(/'/g, '\u2019').trim(); }
  function nombre(t) {      // « 1 234,5 » à la façon de la langue
    var f = fiche.nombre || [' ', ','];
    return t.replace(/(^|[^\d,])(\d[\d.,\u00a0]*\d|\d),(\d+)(?![\d,])/g, function (m, a, b, c) { return a + b + f[1] + c; }).replace(/(\d{1,3}(?:[ \u00a0\u202f]\d{3})+)(?!\d)/g, function (m) { return m.replace(/[ \u00a0\u202f]/g, f[0]); }).replace(/(\d)[ \u00a0\u202f]%/g, '$1' + (f[2] === undefined ? '\u00a0' : f[2]) + '%');
  }
  function heure(t) { var m = /^(\d+) ?h(?: ?(\d+))?$/.exec(t); return m ? (fiche.heure || '{h}:{m}').replace('{h}', m[1]).replace('{m}', ('0' + (m[2] || 0)).slice(-2)) : t; }
  function date(t) {
    var m = t.toLowerCase().split(' '), j = JOURS.indexOf(m[0]), o = {}, d; if (j >= 0) { o.weekday = 'long'; m.shift(); d = new Date(2023, 0, 1 + j); }
    if (m.length) { d = new Date(+m[2] || 2024, MOIS.indexOf(m[1]), parseInt(m[0], 10)); o.day = 'numeric'; o.month = 'long'; if (m[2]) o.year = 'numeric'; }
    var mot = d.toLocaleDateString(fiche.locale || langue, o); if (j < 0 || !m.length) return mot;
    delete o.weekday; return new Date(2023, 0, 1 + j).toLocaleDateString(fiche.locale || langue, { weekday: 'long' }) + ' ' + d.toLocaleDateString(fiche.locale || langue, o);
  }
  function rang(n) { try { return new Intl.PluralRules(langue).select(n); } catch (e) { return n === 1 ? 'one' : 'other'; } }
  function modele(cle, valeur, dujeu) {      // « Encore {n} points » : {n} un nombre, {h} une heure, {d} une date, {x} un texte traduit à son tour, {=x} un texte gardé tel quel, {{=x}} un mot étranger que le jeu écrit entre accolades ; à longueur égale, le modèle du jeu passe avant celui de commun.js
    var noms = [], brut = cle.replace(/[.*+?^$()|[\]\\]/g, '\\$&').replace(/\{\{=([a-z]\d*)\}\}|\{(=?)([a-z]\d*)\}/g, function (m, mot, garde, n, ou, tout) { if (mot) { noms.push([mot, '=']); return '\\{([^{}]+)\\}'; } noms.push([n, garde, garde && !/«\s*$/.test(tout.slice(0, ou))]); return '(' + (garde ? '.+?' : /^n\d*$/.test(n) ? NOMBRE : /^h\d*$/.test(n) ? HEURE : /^d\d*$/.test(n) ? DATE : '.+?') + ')'; });
    return { re: new RegExp('^' + brut + '$'), large: /\.\+\?.*\.\+\?/.test(brut) ? new RegExp('^' + brut.replace(/\.\+\?/g, '.+') + '$') : null, noms: noms, liste: /^(,|et|ou|puis|\s)*$/.test(cle.replace(/\{[^}]*\}/g, '')), v: valeur, poids: cle.replace(/\{[^}]*\}/g, '').length * 4 - noms.length + (dujeu ? .5 : 0) + (/\{h\d*\}/.test(cle) ? .1 : 0), debut: cle.slice(0, cle.indexOf('{')) };
  }
  function remplir(m, r) {
    var v = {}, manque = false; m.noms.forEach(function (n, i) { var t = r[i + 1], x; if (/^n\d*$/.test(n[0])) { v[n[0]] = nombre(t); v['#' + n[0]] = parseFloat(t.replace(/ /g, '').replace(',', '.').replace('\u2212', '-')); } else if (n[1]) { if (nomsSeuls && n[2] && /[.!?\u2026] \S/.test(t)) manque = true; v[n[0]] = t; } else if (/^h\d*$/.test(n[0])) v[n[0]] = heure(t); else { x = chercher(t); if (x === null) manque = true; v[n[0]] = x === null ? t : x; } });
    if (manque) return null;
    return m.v.replace(/\{([a-z]\d*)([\^_]?)(?:\?([^}]*))?\}/g, function (s, n, casse, formes) {
      if (formes !== undefined) { var f = formes.split('|'), k = rang(v['#' + n]), l = { 2: ['one', 'other'], 3: ['one', 'few', 'other'], 4: ['one', 'few', 'many', 'other'] }[f.length] || ['other'], i = l.indexOf(k); return f[i < 0 ? f.length - 1 : i]; }
      var t = v[n]; return t === undefined ? s : casse === '^' ? t.charAt(0).toUpperCase() + t.slice(1) : casse === '_' ? t.charAt(0).toLowerCase() + t.slice(1) : t;
    });
  }
  var horloges = false, HORLOGE = /^\d{1,2}\sh\s\d{1,2}$/, prix = null, PRIX = /^(\d[\d\s]*(?:,\d+)?)\s€$/;      // un jeu qui traduit « {h} » tout seul montre ses heures à l'anglaise : « 8 h 05 » → « 8:05 » (jeu-aeroport) ; un jeu qui traduit « {n} € » tout seul, ses prix : « 5 € » → « €5 » (jeu-metro)
  function direct(t) {      // t est propre ; null si l'on ne sait pas
    if (t in exact) return exact[t];
    if (horloges === '{h}' && HORLOGE.test(t.replace(/\.$/, ''))) return heure(t.replace(/\.$/, '')) + (/\.$/.test(t) ? '.' : '');
    if (prix && PRIX.test(t)) return prix.replace('{n}', nombre(PRIX.exec(t)[1]));
    if ((!LETTRES.test(t) || FORMULE.test(t)) && !(horloges && HORLOGE.test(t))) return (prix ? nombre(t).replace(/(\d[\d.,]*)\s€/g, function (m, n) { return prix.replace('{n}', n); }) : nombre(t)).replace(/\(([^()]*) ; ([^()]*)\)/g, '($1' + (fiche.couple || ' ; ') + '$2)').replace(/([^ ×÷+=\u2212]) ([!?:;])/g, '$1$2');
    if (t in gardes) return t;
    for (var i = 0; i < modeles.length; i++) { var m = modeles[i], r; if (t.lastIndexOf(m.debut, 0) !== 0 || sages && m.liste && /[.!?\u2026:] \S/.test(t) || !(r = m.re.exec(t))) continue; if ((r = remplir(m, r)) !== null || m.large && (r = remplir(m, m.large.exec(t))) !== null) return r; }      // deux {x} de suite : coupés au plus tôt, puis au plus tard
    return LADATE.test(t) ? date(t) : null;
  }
  function seul(t) {      // la phrase, ou la même à une majuscule, un point ou deux points près : « La cuisine. », « Rouge : »
    var r = direct(t), m; if (r !== null) return r;
    if (/^[a-zà-ÿ]/.test(t) && (r = direct(t.charAt(0).toUpperCase() + t.slice(1))) !== null) return /^I\b/.test(r) ? r : r.charAt(0).toLowerCase() + r.slice(1);
    if (/^[A-ZÀ-Ý][a-zà-ÿ’]/.test(t) && (m = t.charAt(0).toLowerCase() + t.slice(1)) in exact) return exact[m].charAt(0).toUpperCase() + exact[m].slice(1);
    if ((m = /^(.*[^.:!?\s])(\.| [:!?])$/.exec(t)) && (r = seul(m[1])) !== null) return r + (/[.!?\u2026]$/.test(r) ? '' : m[2].trim()); return null;
  }
  function chercher(brut) {
    var t = propre(brut); if (t in cache) return cache[t]; if (++taille > 6000) { cache = Object.create(null); taille = 0; }
    var r = seul(t);
    if (r === null && (r = morceaux(t)) === null) r = titre(t); return cache[t] = r;
  }
  function titre(t) {      // « Un vol de nuit Un avion part à 17 h… » : un titre dit à la suite de son texte, sans point entre les deux
    var re = /[a-zà-ÿ0-9] (?=[A-ZÀ-Ý])/g, m, a, b; if (t.length < 25 || t.length > 900) return null;
    while ((m = re.exec(t))) { a = t.slice(0, m.index + 1); b = t.slice(m.index + 2); if (a.length < 4 || !/ \S+ /.test(b) || (a = seul(a) || morceaux(a)) === null || (b = seul(b) || morceaux(b) || titre(b)) === null) continue; return a + (/[.!?\u2026:]$/.test(a) ? ' ' : '. ') + b; }
    return null;
  }
  function morceaux(t) {      // plusieurs phrases à la suite, chacune connue
    var l = t.match(/[^.!?\u2026:]+(?:[.!?\u2026:]+[\u00bb\u201d)]*|$)(?=\s|$)|\S+/g), i, k, r, dit = []; if (!l || l.length < 2 || l.length > 60) return null;
    var p = [], re = /[.!?\u2026:](?: ?\u00bb|[\u201d)])* (?=[^\s\u00bb])/g, a = 0, m; while ((m = re.exec(t))) { p.push(t.slice(a, m.index + m[0].length - 1)); a = m.index + m[0].length; } p.push(t.slice(a)); if (p.length < 2) return null;
    for (i = 0; i < p.length;) { for (k = p.length - (i ? 0 : 1); k > i; k--) { r = seul(p.slice(i, k).join(' ')); if (r !== null) break; } if (k <= i) return null; dit.push(r); i = k; }
    return dit.join(' ');
  }
  var muet = false; function noter(sorte, t) { if (W.LANGUE_JOURNAL && !muet) W.LANGUE_JOURNAL(sorte, propre(t)); }
  var entiers = [];      // demandés entiers par Langues.t avant d'être coupés en lignes dans un canvas : leurs morceaux sont déjà traduits
  var tels = new Map();      // pour un robot : la même phrase, avec ses espaces insécables
  var sortis = new Map();      // ce que l'on a déjà écrit : un jeu qui recopie son écran le redonne
  function traduire(t, sorte) {      // le texte, ses blancs de bord gardés
    var s = String(t), r; if (!s.trim()) return s; r = chercher(s); if (r === null) { if (!sortis.has(propre(s))) noter(sorte || 'texte', s); return s; } if (sortis.size > 9000) sortis.clear(); sortis.set(propre(r).replace(/<[^>]*>/g, ''), propre(s).replace(/<[^>]*>/g, '')); if (W.LANGUE_JOURNAL) tels.set(propre(r).replace(/<[^>]*>/g, ''), s.trim().replace(/<[^>]*>/g, '').replace(/&nbsp;/g, '\u00a0'));
    return /^\s*/.exec(s)[0] + r + /\s*$/.exec(s)[0];
  }
  var livres = {};      // un même mot peut se traduire autrement d'une page à l'autre (« pile » : tails en maths, battery en sciences) : les fichiers de la page ouverte ont le dernier mot
  function remettre(noms) { noms.forEach(function (n) { Object.keys(livres[n] || {}).forEach(function (k) { var c = propre(k); if (c in exact) exact[c] = livres[n][k]; }); }); cache = Object.create(null); taille = 0; }
  function textes(l, nom, mots, plus) {
    if (l !== langue) return; if (plus && plus.consignes) { apprendre(plus.consignes, mots); return; } livres[nom] = mots; Object.keys(mots).forEach(function (k) { var c = propre(k); if (c === '{h}') horloges = mots[k]; if (c === '{n} €') prix = mots[k]; if (/\{=?[a-z]\w*\}/.test(c)) modeles.push(modele(c, mots[k], nom !== 'commun')); else if (!(c in exact) || nom !== 'commun') exact[c] = mots[k]; });
    modeles.sort(function (a, b) { return b.poids - a.poids; }); plus = plus || {}; (plus.garde || []).forEach(function (g) { gardes[propre(g)] = 1; }); cache = Object.create(null); taille = 0; J.liste().forEach(function (j) { exact[propre(j.nom)] = j.nom; });      // un enfant qui s'appelle Rose ne devient pas Pink
    Object.keys(plus.entendre || {}).forEach(function (k) { entendre.push([k, plus.entendre[k]]); }); Object.keys(plus.prononcer || {}).forEach(function (k) { prononcer.push([k, plus.prononcer[k]]); }); if (typeof plus.lire === 'function') lecteurs.push(plus.lire);      // « lire » : une fonction, pour ce qu'un simple remplacement ne sait pas mettre en mots (3/4, x²)
    if (plus.citations) citations = true; if (plus.listes) sages = true; if (plus.noms) nomsSeuls = true;      // « listes » : « {x}, {x2} » et « {x} et {x2} » ne traduisent qu'une liste, jamais plusieurs phrases d'un coup ; « noms » : {=x} hors guillemets garde un nom, jamais un nom et la phrase d'après
    if (plus.css) { var s = D.createElement('style'); s.textContent = plus.css; D.head.appendChild(s); }
    if (attendus && !--attendus) commencer(); else if (actif) traiter(D.documentElement);
  }

  /* ---------- la page : les phrases, même coupées par des balises ----------
   * « Il reste <b>3</b> pommes » se cherche « Il reste <1>3</1> pommes ». TEXTE et SUITE gardent le français de chaque morceau : on retraduit toujours depuis lui. */
  var TEXTE = new WeakMap(), SUITE = new WeakMap(), ATTR = new WeakMap(), N = Node.prototype, E = Element.prototype, C = CharacterData.prototype;
  function natif(o, p) { return Object.getOwnPropertyDescriptor(o, p); }
  var nTexte = natif(N, 'textContent'), nValeur = natif(N, 'nodeValue'), nData = natif(C, 'data'), nHtml = natif(E, 'innerHTML'), nPoser = E.setAttribute, nLire = E.getAttribute, nInserer = E.insertAdjacentHTML, nTitre = natif(Document.prototype, 'title');
  var DANS = /^(b|i|em|strong|span|small|a|u|s|sub|sup|mark|q|cite|abbr|var|time|br|img|svg|tspan|input|output|bdi|wbr)$/i, SANS = /^(script|style|noscript|template|textarea|code|iframe)$/i, NOMS = ['aria-label', 'title', 'alt', 'placeholder', 'aria-valuetext', 'aria-description', 'aria-roledescription', 'label', 'content'];
  function data(n) { return nData.get.call(n); }
  function source(n) { var x = TEXTE.get(n), d = data(n); return x && x[1] === d ? x[0] : d; }
  function sources(e) {      // les morceaux français de cet élément : des textes et des éléments
    var x = SUITE.get(e), l = [], n, i = 0; if (x) { for (n = e.firstChild; n && x.la[i] === n && (n.nodeType !== 3 || data(n) === x.dit[i]); n = n.nextSibling) i++; if (!n && i === x.la.length) return x.fr; SUITE.delete(e); }
    for (n = e.firstChild; n; n = n.nextSibling) if (n.nodeType === 3) l.push(source(n)); else if (n.nodeType === 1) l.push(n);
    return l;
  }
  function francais(e) { return e.nodeType === 3 ? source(e) : sources(e).map(function (x) { return typeof x === 'string' ? x : francais(x); }).join(''); }
  function etranger(e) { return SANS.test(e.nodeName) || e !== D.documentElement && (e.hasAttribute('lang') || nLire.call(e, 'translate') === 'no'); }
  function phrase(e) {      // un texte direct, et au moins un autre morceau à lire, rien que des balises de ligne
    var l = sources(e), direct = 0, autres = 0, i, x; if (l.length < 2) return null;
    for (i = 0; i < l.length; i++) { x = l[i]; if (typeof x === 'string') { if (/\S/.test(x)) LETTRES.test(x) ? direct++ : autres++; } else { if (!DANS.test(x.nodeName) || etranger(x)) return null; if (/\S/.test(francais(x))) autres++; } }
    return direct && direct + autres > 1 ? l : null;
  }
  function serie(l, els) {
    var a = 0, z = l.length; function vide(x) { return typeof x === 'string' ? !/\S/.test(x) : !/\S/.test(francais(x)) && !/^br$/i.test(x.nodeName); }
    if (!els.dedans) { while (a < z && vide(l[a])) a++; while (z > a && vide(l[z - 1])) z--; els.avant = l.slice(0, a); els.apres = l.slice(z); els.dedans = 1; }
    return l.slice(a, z).map(function (x) {
      if (typeof x === 'string') return x; els.push(x); var k = els.length; if (/^br$/i.test(x.nodeName)) { els.br = (els.br || []).concat(x); els.pop(); return ' <br> '; }
      return /\S/.test(francais(x)) ? '<' + k + '>' + serie(sources(x), els) + '</' + k + '>' : '<' + k + '/>';
    }).join('');
  }
  function poser(e, r, l, els) {      // r : la phrase traduite, avec ses balises numérotées
    var br = (els.br || []).slice(), pile = [{ e: e, l: els.avant.filter(function (x) { return typeof x !== 'string'; }) }], vus = 0;
    r.split(/(<\/?\d+\/?>|\s*<br>\s*)/).forEach(function (m) {
      var h = pile[pile.length - 1], k; if (!m) return; if (/^\s*<br>\s*$/.test(m)) { if (br[0]) h.l.push(br.shift()); return; }
      if (/^<\/\d/.test(m)) { pile.pop(); if (pile.length) ecrire(h.e, h.l); return; } k = /^<(\d+)(\/?)>$/.exec(m); if (k) { k[1] = els[k[1] - 1]; if (!k[1]) return; vus++; h.l.push(k[1]); if (!k[2]) pile.push({ e: k[1], l: [] }); return; } h.l.push(m);
    });
    pile[0].l = pile[0].l.concat(els.apres.filter(function (x) { return typeof x !== 'string'; })); ecrire(e, pile[0].l);
  }
  function ecrire(e, l) {      // met ces morceaux dans l'élément, en gardant ses nœuds, et retient le français
    var fr = sources(e), libres = [], n = e.firstChild, la = [], frT = fr.filter(function (x) { return typeof x === 'string'; }), k = 0; [].forEach.call(e.childNodes, function (x) { if (x.nodeType === 3) libres.push(x); });
    var but = l.map(function (x) { if (typeof x !== 'string') return x; var t = libres.shift() || D.createTextNode(''); if (data(t) !== x) nData.set.call(t, x); return t; }); libres.forEach(function (x) { e.removeChild(x); });
    n = e.firstChild; but.forEach(function (x) { while (n && n.nodeType !== 3 && n.nodeType !== 1) n = n.nextSibling; if (x === n) n = n.nextSibling; else e.insertBefore(x, n); });
    var memes = but.filter(function (x) { return x.nodeType === 3; }).length === frT.length; for (n = e.firstChild; n; n = n.nextSibling) { la.push(n); if (n.nodeType === 3) { if (memes) TEXTE.set(n, [frT[k++], data(n)]); else TEXTE.delete(n); } }
    SUITE.set(e, { fr: fr, la: la, dit: la.map(function (x) { return x.nodeType === 3 ? data(x) : ''; }) });
  }
  function balises(t) { return (t.match(/<\d+\/?>|<br>/g) || []).sort().join(); }
  function texte(n) {
    if (D.readyState === 'loading' && dernier(n)) return; var s = source(n), r; if (!/\S/.test(s)) return; r = traduire(s); if (r === data(n)) return;
    if (r === s) TEXTE.delete(n); else TEXTE.set(n, [s, r]); nData.set.call(n, r);
  }
  function dernier(n) { for (; n && n !== D.body && n !== D.documentElement; n = n.parentNode) if (n.nextSibling) return false; return !!n; }      // la page arrive encore : ce texte n'est peut-être pas fini
  function traiter(e) {
    if (e.nodeType === 3) { if (e.parentNode && !(e.parentNode.nodeType === 1 && etranger(e.parentNode))) texte(e); return; }
    if (e.nodeType === 1) { if (etranger(e)) { if (e.hasAttribute('data-consignes')) { instruire(e, nLire.call(e, 'data-consignes')); return; } if (e.nodeName === 'TEXTAREA' && !e.hasAttribute('lang') && nLire.call(e, 'translate') !== 'no') attributs(e); return; } attributs(e); var l = phrase(e), els, cle, r; if (l) { if (D.readyState === 'loading' && dernier(e)) return;
      els = []; cle = serie(l, els); r = chercher(cle); if (r !== null && balises(r) === balises(cle)) { poser(e, r, l, els); els.forEach(attributs); return; }
      if (l.some(function (x) { var t = typeof x === 'string' ? x : phrase(x) ? 'aa' : francais(x); return /\S/.test(t) && chercher(t) === null; })) { noter('phrase', cle); revenir(e, l); els.forEach(attributs); return; }
    } }
    for (var n = e.firstChild, s; n; n = s) { s = n.nextSibling; if (n.nodeType === 3) texte(n); else if (n.nodeType === 1) traiter(n); }
    if (e.shadowRoot) traiter(e.shadowRoot);
  }
  function revenir(e, l) { [].forEach.call(e.childNodes, function (n) { if (n.nodeType === 3) { var s = source(n); if (s !== data(n)) { nData.set.call(n, s); TEXTE.delete(n); } } }); l.forEach(function (x) { if (typeof x !== 'string') revenir(x, sources(x)); }); }      // une phrase ne se montre pas à moitié traduite
  function attributs(e) { if (!e.attributes || !e.attributes.length) return; for (var i = 0; i < 7; i++) if (e.hasAttribute(NOMS[i])) attribut(e, NOMS[i]); }
  function attribut(e, n) {
    var v = nLire.call(e, n), a = ATTR.get(e), s, r; if (!v || !/\S/.test(v)) return; s = a && a[n] && a[n][1] === v ? a[n][0] : v; r = traduire(s, 'attribut'); if (r === v) return;
    if (!a) ATTR.set(e, a = {}); a[n] = [s, r]; nPoser.call(e, n, r); if (n === 'aria-label') nPoser.call(e, 'data-fr', s);
  }
  function racine(e) { for (var p = e.nodeType === 1 ? e.parentNode : null, k = 0; p && p.nodeType === 1 && k < 3 && DANS.test(e.nodeName); p = p.parentNode, k++) { if (phrase(p)) e = p; else if (!DANS.test(p.nodeName)) break; } return e; }
  function dehors(e) { for (; e; e = e.parentNode || e.host) if (e.nodeType === 1 && etranger(e)) return true; return false; }
  function passer(n) { var e = n.nodeType === 3 ? n.parentNode : n, c; if (!e) return; if (dehors(e)) { if ((c = enClasse(e))) instruire(n, c); return; } if (n.nodeType === 3 && e.nodeType === 1 && !phrase(e) && !phrase(racine(e))) { texte(n); return; } traiter(e.nodeType === 1 ? racine(e) : e); }
  function voir(l) {
    var s = new Set(); l.forEach(function (m) { if (m.type === 'attributes') { if (m.attributeName === 'aria-label' && enClasse(m.target)) instruire(m.target, enClasse(m.target)); else if (!dehors(m.target)) attribut(m.target, m.attributeName); } else if (m.type === 'characterData') s.add(m.target); else { [].forEach.call(m.addedNodes, function (n) { if (n.nodeType === 1 || n.nodeType === 3) s.add(n); }); if (m.removedNodes.length && !m.addedNodes.length && m.target.nodeType === 1 && phrase(m.target)) s.add(m.target); } });
    s.forEach(function (n) { if (n.isConnected) passer(n); });
  }
  var guet = null, REGARDER = { childList: true, characterData: true, subtree: true, attributes: true, attributeFilter: NOMS.slice(0, 7) };
  function utile(v) { return LETTRES.test(v) || horloges && HORLOGE.test(String(v).trim()) || prix && PRIX.test(String(v).trim()) || /\d,\d|\d[\u00a0\u202f][\d%]/.test(v); }
  function guetter() {
    // un robot (LANGUE_JOURNAL) lit aussi innerText : on lui redonne le français, comme partout ailleurs
    if (W.LANGUE_JOURNAL) { var it = Object.getOwnPropertyDescriptor(W.HTMLElement.prototype, 'innerText'); Object.defineProperty(W.HTMLElement.prototype, 'innerText', { configurable: true, set: it.set, get: function () { return it.get.call(this).split('\n').map(function (l) { return tels.has(propre(l)) ? tels.get(propre(l)) : l; }).join('\n'); } }); }
    guet = new MutationObserver(voir); guet.observe(D, REGARDER);
    var ombre = E.attachShadow; if (ombre) E.attachShadow = function () { var r = ombre.apply(this, arguments); guet.observe(r, REGARDER); return r; };
    function change(o, p, nat, apres, lit) { Object.defineProperty(o, p, { configurable: true, enumerable: nat.enumerable, get: lit || nat.get, set: function (v) { nat.set.call(this, v); try { apres(this, v); } catch (e) { noter('erreur', e.message); } } }); }
    ['alert', 'confirm', 'prompt'].forEach(function (f) { var o = W[f]; if (o) W[f] = function (t) { var a = [].slice.call(arguments); if (t != null) a[0] = traduire(t, 'boîte'); return o.apply(W, a); }; });      // les boîtes du navigateur ne sont pas dans la page
    // tout de suite, sans attendre le guetteur : bien des jeux mesurent un texte juste après l'avoir écrit
    function ecrit(e, v) { if (e.nodeType === 3) { if (utile(v)) passer(e); } else if (utile(v) || e.parentNode && SUITE.has(e.parentNode)) passer(e); }
    change(N, 'textContent', nTexte, ecrit, function () { return this.nodeType === 3 ? source(this) : this.nodeType === 1 || this.nodeType === 11 ? francais(this) : nTexte.get.call(this); });
    change(N, 'nodeValue', nValeur, ecrit, function () { return this.nodeType === 3 ? source(this) : nValeur.get.call(this); });
    change(C, 'data', nData, ecrit, function () { return this.nodeType === 3 ? source(this) : data(this); });
    change(E, 'innerHTML', nHtml, ecrit); if (W.ShadowRoot && natif(ShadowRoot.prototype, 'innerHTML')) change(ShadowRoot.prototype, 'innerHTML', natif(ShadowRoot.prototype, 'innerHTML'), ecrit);
    E.insertAdjacentHTML = function (ou, h) { nInserer.apply(this, arguments); if (utile(h)) passer(/^(before|after)$/i.test(ou.slice(0, -5)) && /^(beforebegin|afterend)$/i.test(ou) && this.parentNode ? this.parentNode : this); };
    E.setAttribute = function (n, v) { nPoser.apply(this, arguments); if (NOMS.indexOf(n) >= 0 && NOMS.indexOf(n) < 7 && !dehors(this)) attribut(this, n); };
    E.getAttribute = function (n) { var v = nLire.apply(this, arguments), a = ATTR.get(this); return a && a[n] && a[n][1] === v ? a[n][0] : v; };
    Object.defineProperty(D, 'title', { configurable: true, get: function () { var t = D.querySelector('title'); return t ? nLire.call(t, 'data-nom') || francais(t).trim() : nTitre.get.call(D); }, set: function (v) { var t = D.querySelector('title'); if (t) t.removeAttribute('data-nom'); nTitre.set.call(D, v); } });      // data-nom : le nom français du jeu, sous le titre anglais posé au déploiement (trouver.js)
    var P = W.CanvasRenderingContext2D && CanvasRenderingContext2D.prototype; if (P) ['fillText', 'strokeText', 'measureText'].forEach(function (f) { var o = P[f]; P[f] = function (t) { var a = [].slice.call(arguments); if (utile(t) && !entiers.some(function (x) { return x.indexOf(' ' + t + ' ') >= 0; })) a[0] = traduire(t, 'dessin'); return o.apply(this, a); }; });
  }

  /* ---------- un jeu qui apprend le français : les consignes se traduisent, les mots et les textes que l'on apprend restent en français ----------
   * L'option « consignes: 'question' » (ou un autre nom) d'un fichier de textes en fait une table à part, jamais mêlée aux autres : « {x} » y est toujours du français gardé tel quel.
   * Langues.consigne(texte, 'question') : les morceaux [texte, est-ce du français ?], phrase par phrase ; null si rien n'est connu. Dans la page, sous data-consignes="gestes", seuls les textes connus de cette table changent. */
  var tables = {};
  function apprendre(nom, mots) { var t = tables[nom] = tables[nom] || { exact: Object.create(null), modeles: [] }; Object.keys(mots).forEach(function (k) { var c = propre(k); if (!/\{[a-z]\d*\}/.test(c)) { t.exact[c] = mots[k]; return; } var m = modele(c.replace(/\{([a-mo-z]\d*)\}/g, '{=$1}'), mots[k], true); m.cites = (c.match(/(« )?\{[a-z]\d*\}/g) || []).map(function (x) { return x[0] === '«'; }); t.modeles.push(m); }); t.modeles.sort(function (a, b) { return b.poids - a.poids; }); }
  function connue(t, nom) {
    var T = tables[nom], i, m, r; t = propre(t); if (!T || !t) return null; if (t in T.exact) return T.exact[t];
    for (i = 0; i < T.modeles.length; i++) { m = T.modeles[i]; if (t.lastIndexOf(m.debut, 0) === 0 && (r = m.re.exec(t)) && m.cites.every(function (c, k) { return !(c ? /[«»]/ : /[«»]|[.!?\u2026:;] \S/).test(r[k + 1]); })) return remplir(m, r); }
    return null;
  }
  function decouper(t) {      // en phrases, sans jamais couper dans « … »
    var l = [], a = 0, i, dans = 0; for (i = 0; i < t.length; i++) { if (t[i] === '«') dans++; else if (t[i] === '»') dans = 0; else if (t[i] === ' ' && !dans && /[.!?\u2026:;](?: ?»)?$/.test(t.slice(a, i)) && !/^[:;!?»]/.test(t.slice(i + 1))) { l.push(t.slice(a, i)); a = i + 1; } } l.push(t.slice(a)); return l.filter(Boolean);
  }
  function consigne(t, nom) {
    var p = decouper(propre(t)), dit = [], i, k, r, su = false; for (i = 0; i < p.length; i = k) { for (k = Math.min(p.length, i + 6); k > i; k--) if ((r = connue(p.slice(i, k).join(' '), nom)) !== null) break; if (k > i) { su = true; dit.push([r, false]); } else { k = i + 1; if (dit.length && dit[dit.length - 1][1]) dit[dit.length - 1][0] += ' ' + p[i]; else dit.push([p[i], true]); } }
    return su ? dit : null;
  }
  function enClasse(e) { for (; e; e = e.parentNode) if (e.nodeType === 1 && e.hasAttribute('data-consignes')) return nLire.call(e, 'data-consignes'); return ''; }
  function instruire(e, nom) {      // e : un texte ou un élément, sous data-consignes
    var s, r, n; if (e.nodeType === 3) { s = source(e); r = connue(s, nom); if (r !== null && r !== data(e)) { TEXTE.set(e, [s, r]); nData.set.call(e, r); if (e.parentNode.childNodes.length === 1 && !e.parentNode.hasAttribute('data-consignes')) nPoser.call(e.parentNode, 'lang', langue); } return; } if (e.nodeType !== 1) return;
    s = nLire.call(e, 'aria-label'); n = ATTR.get(e); /* déjà écrit, ou pareil dans les deux langues (« place 1 ») : réécrire réveillerait le guet sans fin */ if (s && !(n && n['aria-label'] && n['aria-label'][1] === s) && (r = connue(s, nom)) !== null && r !== s) { if (!n) ATTR.set(e, n = {}); n['aria-label'] = [s, r]; nPoser.call(e, 'aria-label', r); nPoser.call(e, 'data-fr', s); } for (n = e.firstChild; n; n = n.nextSibling) instruire(n, nom);
  }

  /* ---------- la voix ---------- */
  function voixDe(l, s) { var v = s.getVoices().filter(function (x) { return x.lang.replace('_', '-').toLowerCase().indexOf(l.slice(0, 2)) === 0; }); return v.filter(function (x) { return x.lang.replace('_', '-') === l; })[0] || v[0] || null; }
  function mets(t, l) { l.forEach(function (x) { t = t.split(x[0]).join(x[1]); }); return t; }
  var oreille = {};         // ce que la voix dit → ce qui est écrit : un jeu qui lit « km/h » en toutes lettres le signale par Langues.dit(écrit, dit)
  function dit(ecrit, d) { if (actif) oreille[propre(String(d).replace(/([!?\u2026])\./g, '$1'))] = propre(String(ecrit).replace(/<br ?\/?>|<\/p>/g, ' ').replace(/<[^>]+>/g, '').replace(/([!?\u2026])\./g, '$1')); return d; }
  function parole(t) {      // la voix ne dit pas toujours ce qui est écrit : « 3 fois 4 » pour 3 × 4, « Maoui » pour Māui (l'option « entendre »)
    t = String(t).replace(/([!?\u2026])\./g, '$1'); var r = chercher(t), s = t; if (r === null && oreille[propre(t)]) r = chercher(oreille[propre(t)]); if (r === null) { s = mets(propre(t), entendre); if (s !== t) r = chercher(s); }
    if (r === null) { s = s.replace(/ (?:fois|multipliés? par) (?=[\d?])/g, ' × ').replace(/ divisés? par (?=[\d?])/g, ' ÷ ').replace(/ (?:égale?|égalent) (?=[\d?])/g, ' = ').replace(/(\d) moins (?=\d)/g, '$1 − ').replace(/(\d) plus (?=\d)/g, '$1 + '); if (propre(s) !== propre(t)) r = chercher(s); }
    return r;
  }
  function parler() {
    var s = W.speechSynthesis, o; if (!s || !s.speak) return; o = s.speak;
    s.speak = function (u) {
      if (!/^(fr|$)/i.test(u.lang || '')) return o.call(s, u); if (u.consigne !== undefined) { if (!u.consigne || W.LANGUE_JOURNAL || !fiche.voix) return o.call(s, u); if (/\u201c/.test(u.consigne) && voixDe('fr-FR', s)) return enDeuxVoix(u, u.consigne, s, o); habiller(u, u.consigne, s); return o.call(s, u); } var r = parole(u.text); if (r === null) { noter('voix', u.text); return o.call(s, u); } if (W.LANGUE_JOURNAL || propre(u.text) in gardes && LETTRES.test(u.text)) return o.call(s, u);      // un robot compare ce qu'il entend avec le français des boutons ; un mot français gardé se dit en français
      if (!fiche.voix) { setTimeout(function () { try { u.dispatchEvent(new Event('end')); } catch (e) { if (u.onend) u.onend({}); } }, 0); return; }      // une langue sans bonne voix : jamais celle de l'appareil
      if (citations && /\u201c/.test(r) && voixDe('fr-FR', s)) return enDeuxVoix(u, r, s, o);
      habiller(u, r, s); return o.call(s, u);
    };
  }
  function habiller(u, r, s) { u.text = mets(mets(lecteurs.reduce(function (t, f) { return f(t); }, r), prononcer), Object.keys(fiche.dit || {}).map(function (k) { return [k, fiche.dit[k]]; })); u.lang = fiche.voix; try { u.voice = voixDe(fiche.voix, s); } catch (e) { /* l'appareil choisira */ } }
  // l'option « citations » : dans un jeu qui apprend le français, ce qui est écrit entre \u201c \u201d est du français, et c'est la voix française qui le dit. La phrase part en morceaux ; l'énoncé du jeu est le dernier : sa fin est celle de la phrase.
  function enDeuxVoix(u, r, s, o) {
    var l = r.split(/\u201c([^\u201d]*)\u201d/).map(function (t, i) { return [t, i % 2]; }).filter(function (m) { return /[^\s.,;:!?\u2026()]/.test(m[0]); }), fr = voixDe('fr-FR', s), debut = false;
    l.forEach(function (m, i) {
      var v = i === l.length - 1 ? u : new W.SpeechSynthesisUtterance(m[0]); if (v !== u) { v.rate = u.rate; v.pitch = u.pitch; v.volume = u.volume; }
      if (m[1]) { v.text = m[0]; v.lang = 'fr-FR'; v.voice = fr; } else habiller(v, m[0].replace(/^[\s.,;:!?]+/, ''), s);
      if (!i && v !== u) v.onstart = function () { if (debut) return; debut = true; try { u.dispatchEvent(new Event('start')); } catch (e) { if (u.onstart) u.onstart({}); } };
      o.call(s, v);
    });
  }

  // au déploiement, trouver.js ajoute au titre des mots pour les moteurs, en français (« nom | mots ») : on n'en garde que le nom, qui a sa traduction
  function titreNu() { var t = D.querySelector('title'), x = t && t.firstChild, v = x && nValeur.get.call(x); if (v && !t.hasAttribute('data-nom') && v.indexOf(' | ') > 0) nValeur.set.call(x, v.split(' | ')[0]); }
  function commencer() { actif = true; titreNu(); D.documentElement.lang = langue; guetter(); parler(); traiter(D.documentElement); D.addEventListener('readystatechange', function () { if (D.readyState !== 'loading') { titreNu(); traiter(D.documentElement); } }); }
  function chemin() { return location.pathname.replace(/index\.html$/, '').split('/').slice(-2).join('/'); }
  function page() { var c = chemin(), d = c.split('/')[0] + '/', p = (L.pages[langue] || {}); return p[c] || p[d] || null; }
  function demander(n) { charges[n] = 1; return ICI + 'textes/' + langue + '/' + n + '.js'; }
  // des textes en plus, pour un module qui arrive après la page (creuser, la grande question…) ; en français, ou page non traduite : tout de suite
  function avec(noms, suite) {
    var l = [].concat(noms).filter(function (n) { return !charges[n] && (L.fichiers[langue] || []).indexOf(n) >= 0; }), k = l.length; if (!actif || !k) { suite(); return; }
    l.forEach(function (n) { var s = D.createElement('script'); s.src = demander(n); s.onload = s.onerror = function () { if (!--k) suite(); }; D.head.appendChild(s); });
  }

  /* ---------- choisir sa langue : des drapeaux, le nom de la langue dans sa langue, et sa voix ---------- */
  function drapeau(l) { return (L.langues[l] || L.langues.fr).drapeau; }
  function bonjour(l) { var f = L.langues[l], s = W.speechSynthesis, u; if (!f.voix || !s || !W.SpeechSynthesisUtterance) return; try { s.cancel(); u = new SpeechSynthesisUtterance(f.bonjour); u.lang = f.voix; u.voice = voixDe(f.voix, s); (Object.getPrototypeOf(s).speak || s.speak).call(s, u); } catch (e) { /* pas de voix */ } }
  function choisir() {
    if (D.getElementById('joueurs-langues')) return; muet = true; var v = D.createElement('div'), r, avant = D.activeElement, z; v.id = 'joueurs-langues'; v.lang = 'mul'; v.style.cssText = 'position:fixed;inset:0;z-index:2147482600'; r = v.attachShadow ? v.attachShadow({ mode: 'open' }) : v;
    function fermer() { D.removeEventListener('keydown', touche, true); v.remove(); if (avant && avant.focus) avant.focus(); } function touche(e) { if (e.key === 'Escape') { e.stopPropagation(); fermer(); } }
    r.innerHTML = '<style>.f{position:absolute;inset:0;display:flex;align-items:center;justify-content:center;padding:12px;background:rgba(20,24,50,.72);font:800 22px/1.15 "Baloo 2",Nunito,system-ui,sans-serif;color:#1d2340}.b{position:relative;box-sizing:border-box;max-width:720px;max-height:100%;overflow:auto;padding:64px 20px 22px;border-radius:28px;background:#fff8ec;border:3px solid #1d2340}.g{display:flex;flex-wrap:wrap;justify-content:center;gap:14px}.g>div{display:flex;flex-direction:column;align-items:center;gap:8px}'
      + 'button{font:inherit;color:inherit;cursor:pointer;min-height:48px;box-sizing:border-box;border:3px solid #1d2340;border-radius:20px;background:#fff}.l{width:158px;padding:14px 10px 10px}.l svg{display:block;width:126px;height:84px;margin:0 auto 8px;border-radius:10px;box-shadow:0 0 0 2px #1d2340}.l[aria-pressed=true]{background:#ffe08a;box-shadow:0 0 0 4px #f2a52b}.v,.x{width:52px;height:48px;padding:0;display:grid;place-items:center}.x{position:absolute;top:10px;right:12px}button:focus-visible{outline:4px solid #f2a52b;outline-offset:2px}@media(max-width:400px){.l{width:138px}.l svg{width:108px;height:72px}}@media(max-height:430px){.b{padding:14px 74px 14px 20px}.l svg{width:96px;height:64px}}</style>'
      + '<div class="f"><div class="b" role="dialog" aria-modal="true" aria-label="' + Object.keys(L.langues).map(function (l) { return L.langues[l].nom; }).join(' / ') + '"><button type="button" class="x" aria-label="✕"><svg viewBox="0 0 24 24" width="26" height="26" fill="none" stroke="currentColor" stroke-width="3" stroke-linecap="round"><path d="M6 6l12 12M18 6L6 18"/></svg></button><div class="g"></div></div></div>';
    z = r.querySelector('.g'); Object.keys(L.langues).forEach(function (l) {
      var f = L.langues[l], d = D.createElement('div'), b = D.createElement('button'), e; d.lang = l; b.type = 'button'; b.className = 'l'; b.setAttribute('aria-pressed', String(l === langue)); b.innerHTML = f.drapeau + '<span></span>'; b.lastChild.textContent = f.nom; b.onclick = function () { if (l === langue) { fermer(); return; } J.langue(l); if (J.possible && !/[?&]langue=/.test(location.search)) location.reload(); else location.search = J.possible ? location.search.replace(/([?&])langue=[a-z]+&?/, '$1').replace(/[?&]$/, '') : '?langue=' + l; }; d.appendChild(b);
      if (f.voix && W.SpeechSynthesisUtterance) { e = D.createElement('button'); e.type = 'button'; e.className = 'v'; e.setAttribute('aria-label', f.bonjour); e.innerHTML = '<svg viewBox="0 0 24 24" width="28" height="28" aria-hidden="true"><path d="M3.500 9.500h3.600L12 5.400v13.200l-4.900-4.100H3.500z" fill="currentColor"/><path d="M15.500 9a4.200 4.200 0 0 1 0 6M18 6.500a7.800 7.800 0 0 1 0 11" fill="none" stroke="currentColor" stroke-width="2.200" stroke-linecap="round"/></svg>'; e.onclick = function () { bonjour(l); }; d.appendChild(e); } z.appendChild(d);
    });
    r.querySelector('.x').onclick = fermer; r.querySelector('.f').onclick = function (e) { if (e.target === this) fermer(); }; D.addEventListener('keydown', touche, true); D.body.appendChild(v); r.querySelector('[aria-pressed=true]').focus();
  }

  W.Langues = { langue: langue, textes: textes, dit: dit, t: function (t) { if (!actif) return String(t); var r = traduire(t); if (/ /.test(r)) { if (entiers.length > 300) entiers = []; if (entiers.indexOf(' ' + r + ' ') < 0) entiers.push(' ' + r + ' '); } return r; }, a: function (n) { return (L.fichiers[langue] || []).indexOf(n) >= 0; }, avec: avec, remettre: remettre, choisir: choisir, drapeau: drapeau, traduite: function (l, p) { return l === 'fr' || !!(L.pages[l] || {})[p]; }, get active() { return actif; }, affiche: function (n) { return n.nodeType === 3 ? data(n) : nTexte.get.call(n); }, attribut: function (e, n) { return nLire.call(e, n); }, sait: function (t) { return chercher(t) !== null; }, consigne: function (t, nom) { return actif ? consigne(t, nom) : null; } };
  var noms = langue !== 'fr' && fiche && page(); if (!noms) return;
  noms = ['commun'].concat(noms); attendus = noms.length; noms.forEach(function (n) { D.write('<script src="' + demander(n) + '"><\/script>'); });
})(window);
