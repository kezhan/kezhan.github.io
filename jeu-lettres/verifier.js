// Vérifie « L'école des lettres » en y jouant pour de vrai, dans Chromium piloté par Playwright.
//   node jeu-lettres/verifier.js                  (code de sortie 0 si tout est bon)
//   node jeu-lettres/verifier.js --questions         (seulement les questions : chaque réponse est recalculée, une seconde)
//   node jeu-lettres/verifier.js --captures DOSSIER   (garde en plus une image de chaque écran, à cinq tailles)
// Ce qui est joué : toutes les pages des 4 ans et des 7 ans, tracées trait par trait à la souris ; les erreurs d'un enfant
// (mauvais sens, mauvais départ, gribouillage, petits coups répétés) ; le rechargement en pleine page ; un navigateur sans
// mémoire, sans voix, sans le fichier des cartes ; et la mise en page à cinq tailles d'écran (cibles d'au moins 44 px, rien qui dépasse).
// Rien à installer : il faut seulement que « require('playwright') » marche.
'use strict';
var http = require('http'), fs = require('fs'), path = require('path');
var RACINE = path.join(__dirname, '..'), JEU = '/jeu-lettres/';
var CAPTURES = process.argv.indexOf('--captures') > 0 ? process.argv[process.argv.indexOf('--captures') + 1] : '';
var TAILLES = [[1180, 820], [1024, 768], [820, 1180], [390, 844], [844, 390]];
var ok = true, nbOk = 0;
function dit(bon, txt) { if (bon) nbOk++; else ok = false; console.log((bon ? '  ✓ ' : '  ✗ ') + txt); }

function serveur() {
  var TYPES = { '.html': 'text/html; charset=utf-8', '.js': 'application/javascript; charset=utf-8', '.css': 'text/css; charset=utf-8', '.jpg': 'image/jpeg', '.png': 'image/png', '.svg': 'image/svg+xml' };
  return new Promise(function (res) {
    var s = http.createServer(function (q, r) {
      var p = decodeURIComponent(q.url.split('?')[0]); if (/\/$/.test(p)) p += 'index.html';
      var f = path.join(RACINE, p);
      if (f.indexOf(RACINE) !== 0) { r.writeHead(403); r.end(); return; }
      fs.readFile(f, function (e, d) { if (e) { r.writeHead(404); r.end('absent'); return; } r.writeHead(200, { 'Content-Type': TYPES[path.extname(f)] || 'application/octet-stream', 'Cache-Control': 'no-store' }); r.end(d); });
    });
    s.listen(0, '127.0.0.1', function () { res(s); });
  });
}

// Ce qui cloche dans la mise en page de l'écran affiché : petites cibles, éléments hors de l'écran, page qui déborde en largeur.
function examiner() {
  var W = innerWidth, H = innerHeight, soucis = [];
  function visible(e) { var s = getComputedStyle(e), r = e.getBoundingClientRect(); return r.width > 0 && r.height > 0 && s.visibility !== 'hidden' && s.display !== 'none' && +s.opacity > 0.05 && !e.closest('[hidden]'); }
  function nom(e) { return (e.id ? '#' + e.id : e.className && e.className.baseVal === undefined ? '.' + String(e.className).split(' ')[0] : e.tagName.toLowerCase()) + ' « ' + (e.getAttribute('aria-label') || e.textContent || '').trim().slice(0, 24) + ' »'; }
  [].forEach.call(document.querySelectorAll('button, a[href], [role="button"], [role="slider"]'), function (e) {
    if (!visible(e) || e.disabled) return; var r = e.getBoundingClientRect();
    if (r.width < 43.5 || r.height < 43.5) soucis.push('cible trop petite (' + Math.round(r.width) + '×' + Math.round(r.height) + ') : ' + nom(e));
    if (r.left < -1 || r.right > W + 1) soucis.push('hors de l’écran en largeur : ' + nom(e));
  });
  if (document.documentElement.scrollWidth > W + 1) soucis.push('la page déborde en largeur (' + document.documentElement.scrollWidth + ' > ' + W + ')');
  [].forEach.call(document.querySelectorAll('p, b, span, h1, h2, h3, small'), function (e) {
    if (!visible(e) || !e.textContent.trim() || e.children.length) return; var r = e.getBoundingClientRect();
    if (r.left < -1 || r.right > W + 1) soucis.push('texte coupé : ' + nom(e));
    if (e.scrollWidth > e.clientWidth + 2 && getComputedStyle(e).overflow !== 'visible') soucis.push('texte rogné : ' + nom(e));
  });
  return soucis;
}

// Les questions des séries « tout petits » et « grands » : chaque réponse est refaite ici, à partir de la question telle qu'elle s'affiche, et il ne doit y en avoir qu'une.
function questions() {
  var w = {}, vm = require('vm'), bac = vm.createContext({ window: w }), pb = [], nb = 0, ABC = 'abcdefghijklmnopqrstuvwxyz';
  ['lettres.js', 'petits.js', 'grands.js', 'annees.js', 'english.js'].forEach(function (f) { vm.runInContext(fs.readFileSync(path.join(__dirname, f), 'utf8'), bac, f); });
  var L = w.Lettres, V = /[aeiouyéèêà]/, P9 = {};
  function faux(cond, t) { nb++; if (cond) pb.push(t); }
  function tri(m) { return m.split('').sort().join(''); }
  function envers(m) { return m.split('').reverse().join(''); }
  function entre(t) { return (t.match(/« ([^»]+) »/g) || []).map(function (x) { return x.slice(2, -2); }); }
  function sonS(av, c, ap) { var d = ap[0], doux = /[eiyéèê]/.test(d), voy = V.test(av.slice(-1)) && V.test(d); return c === 'c' ? (doux ? 's' : 'k') : c === 'ç' ? (doux ? 'faute' : 's') : c === 'ss' ? (voy ? 's' : 'faute') : c === 's' ? (voy ? 'z' : 's') : 'g'; }
  function sonG(c, ap) { var doux = /[eiyéèê]/.test(ap[0]); return c === 'g' ? (doux ? 'j' : 'g') : c === 'gu' ? (doux ? 'g' : 'faute') : doux ? 'faute' : 'j'; }
  var SONG = { guitare: 'g', pigeon: 'j', bague: 'g', girafe: 'j', nageoire: 'j', gomme: 'g' };
  // pour chaque page : les choix qui répondent vraiment à la question
  var JUSTE = {
    alphabet: function (f, q, c) { var l = entre(q.texte)[0]; return ABC.indexOf(c) === ABC.indexOf(l) + (/après/.test(q.texte) ? 1 : -1); },
    muettes: function (f, q, c) { var debut = entre(q.texte)[0].replace('…', ''), famille = entre(q.oui)[1]; faux(debut + q.bon !== f.nom || !/^s?[aeiouê]/.test(famille.slice(f.nom.length)), f.nom + ' : ' + famille + ' ne fait pas entendre la lettre'); return famille.indexOf(debut + c) === 0; },
    mbp: function (f, q, c) { var t = entre(q.texte)[0].split('…'); return t[0] + c + t[1] === 'bonbon' || t[0] + c + t[1] !== 'bombon' && (c === 'm') === /^[mbp]/.test(t[1]); },
    change: function (f, q, c) { var d = entre(q.texte)[0], n = 0; q.choix.forEach(function (m) { var k = 0; for (var i = 0; i < d.length; i++) if (d[i] !== m[i]) k++; if (k !== 1 || m.length !== d.length) n++; }); faux(n, f.nom + ' : un choix ne change pas une seule lettre de ' + d); return c === f.nom; },      // le sens de l'indice, lui, se relit à l'œil
    sons: function (f, q, c) { var t = entre(q.texte)[0].split('…'); return sonS(t[0], c, t[1]) === 's'; },
    sonsg: function (f, q, c) { var t = entre(q.texte)[0].split('…'); return sonG(c, t[1]) === SONG[f.nom]; },
    miroir: function (f, q, c) { var d = entre(q.texte)[0]; return d ? c === envers(d) : c === envers(c); },
    anagrammes: function (f, q, c) { var d = entre(q.texte)[0]; return d !== c && tri(c) === tri(d); },
    dico: function (f, q, c) { var t = q.choix.slice().sort(function (a, b) { return a.localeCompare(b, 'fr'); }), i = ['première', 'deuxième', 'troisième', 'quatrième', 'cinquième'].indexOf(/de la (\S+) lettre/.exec(q.non[q.choix.filter(function (x) { return x !== q.bon; })[0]])[1]);
      faux(q.oui.indexOf(t.join(', ')) < 0, f.nom + ' : l’ordre expliqué est faux'); faux(t.some(function (m) { return m.slice(0, i) !== t[0].slice(0, i); }) || t[0][i] === t[1][i] && t[1][i] === t[2][i], f.nom + ' : la lettre à comparer n’est pas la bonne'); faux(t.some(function (m) { return m !== q.bon && m[i] === q.bon[i]; }), f.nom + ' : cette lettre ne suffit pas'); return c === (/dernier/.test(q.texte) ? t[2] : t[0]); },
    code: function (f, q, c) { var n = /cache (\d[\d -]+\d) \?/.exec(q.texte); return c === (n ? n[1].split(' - ').map(function (x) { return ABC[x - 1]; }).join('') : entre(q.texte)[0].split('').map(function (x) { return ABC[(ABC.indexOf(x) + 25) % 26]; }).join('')); },
    enigmes: function (f, q, c) { return c.length === q.indices.length && c.split('').every(function (l, i) { return q.indices[i][0].indexOf(l) >= 0 && q.indices[i][1].indexOf(l) < 0; }); }
  };
  // ---------- les pages ajoutées pour les six étapes (annees.js) ----------
  function sans(m) { return m.normalize('NFD').replace(/[\u0300-\u036f]/g, ''); }
  function plusUne(a, b) { if (b.length !== a.length + 1) return false; for (var i = 0; i < b.length; i++) if (b.slice(0, i) + b.slice(i + 1) === a) return true; return false; }
  function trou1(f, q, c) { var t = entre(q.texte)[0].split('…'); return t[0] + c + t[1]; }
  function parTable(t) { return function (f, q, c) { var k = entre(q.texte).join('/'); faux(!t[k], f.nom + ' : « ' + k + ' » manque dans la table du vérificateur'); return c === t[k]; }; }
  function code2(f, q, c) { var k = entre(q.texte).pop() || (/“([^”]+)”/.exec(q.texte) || [])[1]; return c === k.split('').map(function (x) { var i = ABC.indexOf(x); return /retourné|turned/.test(q.texte) ? ABC[25 - i] : ABC[(i + 23) % 26]; }).join(''); }
  function initiale(f, q, c) { return c === q.liste.map(function (m) { return sans(m)[0]; }).join('') && q.texte.indexOf(q.liste.join(', ')) > 0; }
  function ajoute(f, q, c) { var d = (entre(q.texte)[0] || /“([^”]+)”/.exec(q.texte)[1]); q.choix.forEach(function (m) { faux(!plusUne(d, m), f.nom + ' : ' + m + ' n’ajoute pas une seule lettre à ' + d); }); return c === f.nom; }      // le sens de l'indice ne se calcule pas
  var EIL = { soleil: 1, abeille: 1, 'réveil': 1, travail: 2, bataille: 2, 'médaille': 2 }, ACC = { 'mère': 'è', 'fée': 'é', 'tête': 'è', 'cinéma': 'é', 'fenêtre': 'è', 'lièvre': 'è' };
  function dico(f, q, c) { var t = q.choix.slice().sort(function (a, b) { return a.localeCompare(b, 'fr'); }); faux(q.oui.indexOf(t.join(', ')) < 0, f.nom + ' : ordre expliqué'); return c === (/premier|first/.test(q.texte) ? t[0] : t[2]); }
  Object.assign(JUSTE, {
    sons1: function (f, q, c) { return trou1(f, q, c) === f.nom && q.dit.indexOf(' ' + f.nom + '.') > 0; }, jumelles: function (f, q, c) { return trou1(f, q, c) === f.nom && q.dit.indexOf(' ' + f.nom + '.') > 0; },      // le mot est dit : c'est lui qu'on écrit
    dico1: function (f, q, c) { faux(new Set(q.choix.map(function (m) { return m[0]; })).size !== 3, f.nom + ' : trois premières lettres différentes'); return dico(f, q, c); },
    accents: function (f, q, c) { faux(!ACC[f.nom], f.nom + ' : son inconnu'); return { 'é': 'é', 'è': 'è', 'ê': 'è', e: 'e' }[c] === ACC[f.nom]; },
    eil: function (f, q, c) { var fem = /^une /.test(entre(q.texte)[0]), k = /^e/.test(c) ? 1 : 2; faux(!EIL[f.nom], f.nom + ' : son inconnu'); return /le$/.test(c) === fem && k === EIL[f.nom]; },
    familles: parTable({ fleur: 'fleuriste', lait: 'laitier', terre: 'terrien', mer: 'marin', froid: 'refroidir', chaud: 'chauffer' }),
    contraires: function (f, q, c) { var b = entre(q.texte)[0], im = /^[mbp]/.test(b), t = { juste: 'in', faire: 'dé', prudent: 'in', visible: 'in', plier: 'dé', chance: 'mal', patient: 'in' }[b]; return c === (t === 'in' && im ? 'im' : t) + b; },
    ajoute: ajoute, initiales: initiale,
    doubles: function (f, q, c) { return 'arriver agrandir attraper alourdir appeler aplatir'.split(' ').indexOf(trou1(f, q, c)) >= 0; },
    fins: parTable({ 'qu’on peut laver': 'lavable', 'celui qui danse': 'danseur', 'petite fille': 'fillette', 'petit de l’ours': 'ourson', 'couleur blanche': 'blancheur', 'plante qui donne des roses': 'rosier', 'devenir rouge': 'rougir' }),
    racines: parTable({ 'loin/voix': 'téléphone', 'terre/étude': 'géologie', 'vie/étude': 'biologie', 'loin/regarder': 'télescope', 'six/angle': 'hexagone', 'plusieurs/angle': 'polygone', 'viande/dévorer': 'carnivore' }),
    savants: parTable({ 'la nuit': 'nocturne', 'l’eau': 'aquatique', 'le père': 'paternel', 'la ville': 'urbain', 'le cheval': 'équestre', 'l’œil': 'oculaire', 'la lune': 'lunaire' }),
    anagrammes2: JUSTE.anagrammes, code2: code2, enigmes2: JUSTE.enigmes
  });
  // ---------- le cours anglais (english.js) : mêmes contrôles, avec les règles de l'anglais ----------
  function dans(t) { return (t.match(/“([^”]+)”/g) || []).map(function (x) { return x.slice(1, -1); }); }
  function gap(q, c) { var t = dans(q.texte)[0].split('…'); return t[0] + c + t[1]; }
  function table(t) { return function (f, q, c) { var k = dans(q.texte).join('/'); faux(!t[k], f.nom + ' : “' + k + '” is not in the table'); return c === t[k]; }; }
  function entendu(f, q, c) { return gap(q, c) === f.nom && q.dit.indexOf(' ' + f.nom + '.') > 0; }
  var V2 = /[aeiou]/, CHS = { echo: 'k', chef: 'sh', chair: 'ch', cheese: 'ch', chorus: 'k', chicken: 'ch', machine: 'sh', kitchen: 'ch', school: 'k', cherry: 'ch', parachute: 'sh', brochure: 'sh', teacher: 'ch' }, MUTE = { island: 's', lamb: 'b', listen: 't', ghost: 'h', sword: 'w', calm: 'l' };
  function lng(b) { return /[^aeiou]e$/.test(b) ? b.slice(0, -1) + 'ing' : /(^|[^aeiou])[aeiou][^aeiouwxy]$/.test(b) ? b + b.slice(-1) + 'ing' : b + 'ing'; }
  var EN = {
    vowels: entendu, pairs: entendu,
    abc: function (f, q, c) { var l = dans(q.texte)[0]; return ABC.indexOf(c) === ABC.indexOf(l) + (/after/.test(q.texte) ? 1 : -1); },
    order1: function (f, q, c) { faux(new Set(q.choix.map(function (m) { return m[0]; })).size !== 3, f.nom + ' : three different first letters'); return dico(f, q, c); },
    order2: function (f, q, c) { var t = q.choix.slice().sort(), i = ['first', 'second', 'third', 'fourth', 'fifth'].indexOf((/the (\w+) letters/.exec(JSON.stringify(q.non)) || [])[1]); faux(i < 1 || t.some(function (m) { return m.slice(0, i) !== t[0].slice(0, i); }) || t[0][i] === t[1][i] || t[1][i] === t[2][i], f.nom + ' : the letter to compare'); return dico(f, q, c); },
    swap: function (f, q, c) { var d = dans(q.texte)[0]; q.choix.forEach(function (m) { var k = 0; for (var i = 0; i < d.length; i++) if (d[i] !== m[i]) k++; faux(k !== 1 || m.length !== d.length, m + ' : not one letter away from ' + d); }); return c === f.nom; },
    ends: function (f, q, c) { var fin = !dans(q.texte)[0].split('…')[1]; return (c[1] === 'y') === fin; },
    ck: function (f, q, c) { return (c === 'k') === /^[eiy]/.test(dans(q.texte)[0].slice(1)); },
    jay: function (f, q, c) { var t = dans(q.texte)[0].split('…')[0]; return c === (/[^aeiou][aeiou]$/.test(t) && !/^(hu|ca)$/.test(t) ? 'dge' : 'ge'); },      // huge et cage : voyelle longue
    silent: function (f, q, c) { var n = dans(q.texte)[0][1]; return c === { n: 'k', r: 'w' }[n]; },
    ing: function (f, q, c) { return c === lng(dans(q.texte)[0]); },
    opposites: function (f, q, c) { var b = dans(q.texte)[0], t = { happy: 'un', agree: 'dis', visible: 'in', polite: 'im', tidy: 'un', obey: 'dis', legal: 'il' }[b]; return c === t + b; },
    families: table({ sign: 'signal', medicine: 'medical', two: 'twin', press: 'pressure', heal: 'health', know: 'knowledge' }),
    mirror: function (f, q, c) { var d = dans(q.texte)[0]; return d ? c === envers(d) : c === envers(c); },
    more: ajoute, firsts: initiale,
    endings: table({ 'full of hope': 'hopeful', 'without care': 'careless', 'being sad': 'sadness', 'a person who teaches': 'teacher', 'in a slow way': 'slowly', 'you can wash it': 'washable' }),
    chsays: function (f, q, c) { faux(!CHS[c], c + ' : unknown ch'); return CHS[c] === dans(q.texte)[0]; },
    mute: function (f, q, c) { var m = dans(q.texte)[0]; faux(!MUTE[m] || m.indexOf(c) < 0, m + ' : ' + c); return MUTE[m] === c; },
    anagrams: function (f, q, c) { var d = dans(q.texte)[0]; return d !== c && tri(c) === tri(d); },
    code: function (f, q, c) { var n = /in (\d[\d -]+\d)\?/.exec(q.texte); return c === (n ? n[1].split(' - ').map(function (x) { return ABC[x - 1]; }).join('') : dans(q.texte)[0].split('').map(function (x) { return ABC[(ABC.indexOf(x) + 25) % 26]; }).join('')); },
    riddles: JUSTE.enigmes,
    roots: table({ 'far/voice': 'telephone', 'earth/study': 'geology', 'life/study': 'biology', 'far/look': 'telescope', 'six/angle': 'hexagon', 'many/angle': 'polygon', 'meat/devour': 'carnivore' }),
    goes: table({ night: 'nocturnal', water: 'aquatic', father: 'paternal', city: 'urban', moon: 'lunar', tooth: 'dental' }),
    code2: code2, riddles2: JUSTE.enigmes
  };
  EN.anagrams2 = EN.anagrams;
  // les six étapes : chaque page rangée une fois et une seule, dans l'ordre des niveaux
  [L, L.EN].forEach(function (C, k) {
    var vues = []; faux(C.MARCHES.length !== 6 || C.NOMS.length !== 6, 'six étapes, six noms'); C.MARCHES.forEach(function (m) { m.forEach(function (p) { faux(vues.indexOf(p) >= 0, p.id + ' : rangée deux fois'); vues.push(p); }); });
    (k ? ['3', '4', 'e', 'e2'] : ['3', '4', '7', '9']).forEach(function (a) { L.PAGES[a].forEach(function (p) { faux(vues.indexOf(p) < 0, a + ':' + p.id + ' : page oubliée'); faux(p.s !== a, p.id + ' : mauvaise case'); }); });
    [0, 1].forEach(function (m) { faux(C.DES[m].length !== C.MARCHES[m].length, 'étape ' + m + ' : un niveau par page'); C.DES[m].forEach(function (n, i) { faux(i && n < C.DES[m][i - 1], 'étape ' + m + ' : les niveaux montent'); }); });
    faux(C.MARCHES.some(function (m) { return m.length < 5; }), 'au moins cinq pages par étape');
  });
  // les listes de mots, si on les donne (français, puis anglais, séparées par une virgule) : la réponse est un vrai mot, et aucun autre choix n'est une anagramme
  var LISTES = (process.argv.filter(function (a) { return /\.json/.test(a); })[0] || '').split(',').map(function (f) { return f ? new Set(require(path.resolve(f))) : null; });
  ['3', '4'].forEach(function (a) {
    faux(L.NIVEAUX[a].length !== L.PAGES[a].length, 'série ' + a + ' : un niveau par page'); L.NIVEAUX[a].forEach(function (n, i) { faux(i && n < L.NIVEAUX[a][i - 1], 'série ' + a + ' : les niveaux montent'); });
  });
  faux(L.NIVEAUX['3'][0] !== 3, 'premiers niveaux');
  L.PAGES['3'].forEach(function (p) {
    faux(p.fiches.length !== 2, p.titre + ' : deux gestes, pas plus'); p.fiches.forEach(function (f) { faux(f.traits.length !== 1, f.id + ' : un seul geste'); faux(!f.quoi && !f.q, f.id + ' : rien à dire');
      if (f.q) { faux(f.q.choix.length !== 2 || f.q.choix[0] === f.q.choix[1] || f.q.choix.indexOf(f.q.bon) < 0 || f.id.slice(2) !== f.q.bon, f.id + ' : deux dessins, dont le bon'); f.q.choix.forEach(function (c) { faux(!L.fiche(f.q.images, c).traits.length, c + ' : dessin vide'); faux(c !== f.q.bon && !f.q.non[c], c + ' : pas d’explication'); }); } });
  });
  ['7', '9', 'e', 'e2'].forEach(function (serie) { var JUGE = serie[0] === 'e' ? EN : JUSTE, mots = LISTES[serie[0] === 'e' ? 1 : 0]; L.PAGES[serie].forEach(function (p) {
    if (!p.fiches.some(function (f) { return f.q; })) { p.fiches.forEach(function (f) { faux(P9[serie + f.id], serie + ' ' + f.id + ' : deux fois'); P9[serie + f.id] = 1; faux(!f.traits.length || mots && f.nom.length > 2 && !mots.has(f.nom), f.nom + ' : tracé ou mot'); }); return; }
    faux(!JUGE[p.id], p.id + ' : page sans contrôle'); faux(!p.vue || p.tirage > p.fiches.length || p.tirage < 4, p.id + ' : vignette ou tirage');
    p.fiches.forEach(function (f) {
      var q = f.q, ou = serie + ' ' + p.id + ' / ' + f.nom, bons = q.choix.filter(function (c) { return JUGE[p.id](f, q, c); });
      faux(P9[serie + f.id], ou + ' : ce mot est déjà ailleurs'); P9[serie + f.id] = 1; faux(mots && f.nom.length > 1 && !mots.has(f.nom), ou + ' : pas dans la liste de mots');
      faux(bons.length !== 1 || bons[0] !== q.bon, ou + ' : réponses justes ' + bons.join(', ') + ', attendu ' + q.bon);
      faux(new Set(q.choix).size !== q.choix.length || q.choix.length < 2, ou + ' : choix en double'); q.choix.forEach(function (c) { faux(c === q.bon ? !!q.non[c] : !q.non[c], ou + ' : explication de ' + c); });
      f.nom.split('').forEach(function (l) { faux(!L.CUR[l], ou + ' : pas de cursive pour ' + l); }); faux(!f.traits.length, ou + ' : pas de tracé');
      faux(('|' + q.texte.split(/[^a-zàâçéèêëîïôûùü]+/i).join('|') + '|').indexOf('|' + f.nom + '|') >= 0, ou + ' : la question donne la réponse'); faux((q.texte + q.dit + q.oui + JSON.stringify(q.non)).search(/undefined|NaN|[47] ans/) >= 0, ou + ' : texte abîmé');
    });
  }); });
  dit(!pb.length, nb + ' contrôles sur les questions : ' + Object.keys(P9).length + ' modèles et énigmes, une seule bonne réponse chacune, une explication par erreur' + (pb.length ? ' → ' + pb.join(' ; ') : ''));
}

(async function () {
  console.log('Les questions'); questions(); if (process.argv.indexOf('--questions') > 0) process.exit(ok ? 0 : 1);
  var playwright = require('playwright'), srv = await serveur(), URL = 'http://127.0.0.1:' + srv.address().port + JEU;
  var nav = await playwright.chromium.launch(), erreurs = [];
  async function ouvrir(taille, options) {
    options = options || {};
    var ctx = await nav.newContext({ viewport: { width: taille[0], height: taille[1] }, hasTouch: true });
    var p = await ctx.newPage();
    p.on('pageerror', function (e) { erreurs.push(e.message); });
    p.on('console', function (m) { if (m.type() === 'error' && !/fonts\.g|ERR_|Failed to load resource/.test(m.text())) erreurs.push(m.text()); });
    await p.route(/fonts\.(googleapis|gstatic)\.com/, function (r) { r.abort(); });   // la police vient d'ailleurs : on teste avec celle de secours
    if (options.sansCartes) await p.route(/cartes\/paquet\.js/, function (r) { r.abort(); });
    if (options.avant) await p.addInitScript(options.avant);
    await p.addInitScript(function () {   // on note tout ce que le jeu dit à voix haute
      window.__dit = [];
      if (window.speechSynthesis) { try { window.speechSynthesis.speak = function (u) { window.__dit.push(u.text); }; } catch (e) { } }
    });
    await p.goto(URL); return p;
  }
  function etat(p) { return p.evaluate(function () { return window.EcoleLettres.etat(); }); }
  async function attendre(p, f, ms) { var t = Date.now(); while (Date.now() - t < (ms || 6000)) { if (await f()) return true; await p.waitForTimeout(40); } return false; }
  // trace le trait attendu, comme un doigt appliqué (ou autrement : à l'envers, décalé…)
  async function tracer(p, mode) {
    var pts = await p.evaluate(function () { return window.EcoleLettres.trait(); }); if (!pts) return false;
    if (mode === 'envers') pts.reverse();
    if (mode === 'decale') pts = pts.map(function (q) { return { x: q.x + 130, y: q.y + 90 }; });
    await p.mouse.move(pts[0].x, pts[0].y); await p.mouse.down();
    for (var i = 3; i < pts.length; i += 3) await p.mouse.move(pts[i].x + (i % 2 ? 2 : -2), pts[i].y + (i % 4 ? 1.5 : -1.5));
    await p.mouse.move(pts[pts.length - 1].x, pts[pts.length - 1].y); await p.mouse.up(); return true;
  }
  async function ecrireFiche(p) {
    for (var g = 0; g < 40; g++) { var e = await etat(p); if (e.question) { await p.evaluate(function () { var e = window.EcoleLettres.etat(); document.querySelector('.tuile[data-c="' + e.ordre.indexOf(e.q.bon) + '"]').click(); var b = document.getElementById('qVa'); if (b && b.getClientRects().length) b.click(); }); await p.waitForFunction(function () { return !window.EcoleLettres.etat().question; }); continue; } if (e.fini || e.ecran !== 'ecrire') return true; await tracer(p); }
    return false;
  }
  function suivant(p) { return p.evaluate(function () { var b = document.getElementById('suivant'); if (!b.disabled) b.click(); }); }   // le jeu avance aussi tout seul après 2 secondes
  async function capture(p, nom) { if (CAPTURES) { fs.mkdirSync(CAPTURES, { recursive: true }); var v = p.viewportSize(); await p.screenshot({ path: path.join(CAPTURES, 'lettres-' + v.width + 'x' + v.height + '-' + nom + '.png') }); } }

  /* ---------- 1. les modèles : sens et ordre de l'école ---------- */
  console.log('Les modèles (sens des tracés)');
  var p = await ouvrir(TAILLES[0]);
  var modeles = await p.evaluate(function () {
    var L = window.Lettres, pb = [], nb = 0;
    function aire(t) { var a = 0; for (var i = 0; i < t.length; i++) { var q = t[(i + 1) % t.length]; a += t[i].x * q.y - q.x * t[i].y; } return a / 2; }   // y vers le bas : aire < 0 = sens inverse des aiguilles
    Object.keys(L.PAGES).forEach(function (age) {
      L.PAGES[age].forEach(function (pg) {
        pg.fiches.forEach(function (f) {
          nb++;
          if (!f.traits.length) pb.push(f.id + ' : aucun trait');
          f.traits.forEach(function (t, i) {
            if (t.some(function (q) { return !isFinite(q.x) || !isFinite(q.y); })) pb.push(f.id + ' : point invalide');
            if (t.length < 2) return;
            var a = t[0], b = t[t.length - 1], dx = b.x - a.x, dy = b.y - a.y, long = 0;
            for (var k = 1; k < t.length; k++) long += Math.hypot(t[k].x - t[k - 1].x, t[k].y - t[k - 1].y);
            var droit = Math.hypot(dx, dy) > 0.97 * long;
            if (f.genre !== 'cur' && f.id !== 'g-soleil' && droit) {
              if (Math.abs(dx) < 12 && dy < 0) pb.push(f.id + ' trait ' + (i + 1) + ' : un trait vertical se trace de haut en bas');
              if (Math.abs(dy) < 12 && dx < 0) pb.push(f.id + ' trait ' + (i + 1) + ' : un trait horizontal se trace de gauche à droite');
            }
            if (f.genre !== 'cur' && Math.hypot(dx, dy) < 12 && long > 300 && f.id !== 'n-8' && aire(t) > 0) pb.push(f.id + ' : un rond se trace vers la gauche (sens inverse des aiguilles d’une montre)');
          });
        });
      });
      // les ronds de la cursive (c o a d q g) : départ en haut à droite, puis vers la gauche
      if (age === '7') 'coadqg'.split('').forEach(function (c) {
        var t = L.fiche('cur', c).traits[0], haut = t.slice(0, 12);
        if (!(haut[0].y < 240 && haut[11].x < haut[0].x)) pb.push('c-' + c + ' : le rond doit partir d’en haut vers la gauche');
      });
    });
    var v = function (id) { return L.fiche(id.length > 1 ? 'chiffre' : 'cap', id.slice(-1)); };
    if (L.fiche('chiffre', '7').traits.length !== 2) pb.push('le 7 français a une petite barre');
    var cinq = L.fiche('chiffre', '5').traits; if (!(cinq[1][0].y < 10 && cinq[1][cinq[1].length - 1].y < 10)) pb.push('le 5 : le chapeau se trace en dernier');
    return { pb: pb, nb: nb };
  });
  dit(!modeles.pb.length, modeles.nb + ' modèles : verticales vers le bas, horizontales vers la droite, ronds vers la gauche, 7 barré, chapeau du 5 en dernier' + (modeles.pb.length ? ' → ' + modeles.pb.join(' ; ') : ''));

  /* ---------- 2. toutes les pages des deux premières étapes (jouer.js fait les autres) ---------- */
  var pages = await p.evaluate(function () { var o = {}; ['4', '7'].forEach(function (a) { o[a] = window.Lettres.MARCHES[a === '4' ? 0 : 1].map(function (x) { return { s: x.s, id: x.id, titre: x.titre, n: x.fiches.length, prenom: !!x.prenom }; }); }); return o; });
  for (var age of ['4', '7']) {
    console.log('Toutes les pages de l’étape ' + (age === '4' ? '★' : 1));
    await p.goto(URL); await p.click('.age[data-age="' + age + '"]');
    for (var i = 0; i < pages[age].length; i++) {
      var pg = pages[age][i], n = pg.n;
      await p.click('.fiche[data-i="' + i + '"]');
      if (pg.prenom) { for (var c of ['L', 'É', 'A']) await p.click('.touche[data-c="' + c + '"]'); await p.click('#prenomOk'); n = 3; }
      n = (await etat(p)).total;
      var bon = true, vues = 0;
      for (var f = 0; f < n; f++) {
        bon = (await ecrireFiche(p)) && bon; vues++;
        var e1 = await etat(p); if (!e1.fini) { bon = false; break; }
        await suivant(p);
      }
      var fin = await attendre(p, async function () { return (await etat(p)).ecran === 'fin'; });
      var garde = await p.evaluate(function (a) { var m = JSON.parse(localStorage.getItem('ecole-des-lettres')); return { page: m.pages[a.age][a.id], cahier: Object.keys(m.cahier[a.age]).length }; }, { age: pg.s, id: pg.id });
      dit(bon && fin && !!garde.page, pg.titre + ' : ' + vues + ' modèles tracés, page finie et notée dans le cahier');
      if (i === 0) {
        await p.waitForTimeout(700);
        var cadeau = await p.evaluate(function () { var a = document.getElementById('cadeau'); return { vu: !a.hidden, href: a.getAttribute('href') || '' }; });
        dit(cadeau.vu && /cartes\/index\.html\?age=/.test(cadeau.href), 'un paquet de cartes est offert à la fin de la page (Paquet.donner), lien : ' + cadeau.href.replace(/^.*\/cartes/, '../cartes'));
      }
      await p.click('#pageSuivante');
    }
    var coches = await p.evaluate(function () { return document.querySelectorAll('.fiche .fait').length; });
    dit(coches === pages[age].length, coches + ' pages cochées sur ' + pages[age].length);
  }

  // les pages de mots changent d'une fois à l'autre
  var tirages = [];
  for (var u = 0; u < 3; u++) { await p.click('.fiche[data-i="7"]'); tirages.push(await p.evaluate(function () { return document.getElementById('nom').textContent; })); await ecrireFiche(p); await p.click('#maison'); }
  dit(tirages[0] !== tirages[1] || tirages[1] !== tirages[2], 'la page « Petits mots » ne propose pas toujours les mêmes mots (' + tirages.join(', ') + '…)');

  /* ---------- 3. les erreurs d'un enfant ---------- */
  console.log('Comme un enfant qui se trompe');
  await p.goto(URL); await p.click('.age[data-age="4"]'); await p.click('.marche[data-m="0"]'); await p.click('.fiche[data-i="6"]'); await p.waitForTimeout(500);
  await p.evaluate(function () { window.__dit.length = 0; });
  await tracer(p, 'envers'); var e2 = await etat(p);
  dit(e2.raison === 'sens' && e2.ti === 0, 'un trait tracé à l’envers est refusé (« Dans l’autre sens ! »)');
  var conseil = await p.evaluate(function () { return { txt: document.getElementById('conseil').textContent, dit: window.__dit.slice() }; });
  dit(conseil.dit.indexOf(conseil.txt) >= 0, 'le conseil est aussi dit à voix haute, pour qui ne sait pas lire : « ' + conseil.txt + ' »');
  await p.waitForTimeout(300); await tracer(p, 'decale'); e2 = await etat(p);
  dit(e2.raison === 'depart' && e2.ti === 0, 'un trait commencé ailleurs est refusé (« Pars du point vert »)');
  // gribouillage : de grands zigzags sur toute la feuille
  var boite = await p.evaluate(function () { var r = document.getElementById('encre').getBoundingClientRect(); return { x: r.left, y: r.top, w: r.width, h: r.height }; });
  for (var z = 0; z < 6; z++) {
    await p.mouse.move(boite.x + boite.w * 0.15, boite.y + boite.h * (0.1 + 0.13 * z)); await p.mouse.down();
    for (var k = 1; k <= 12; k++) await p.mouse.move(boite.x + boite.w * (0.15 + 0.07 * k), boite.y + boite.h * (k % 2 ? 0.9 : 0.1));
    await p.mouse.up(); await p.waitForTimeout(60);
  }
  e2 = await etat(p); dit(e2.ti === 0 && !e2.fini, 'gribouiller sur toute la feuille ne valide aucun trait');
  // petits coups très rapides partout
  for (z = 0; z < 60; z++) await p.mouse.click(boite.x + boite.w * (0.12 + 0.8 * ((z * 37) % 100) / 100), boite.y + boite.h * (0.1 + 0.8 * ((z * 53) % 100) / 100), { delay: 0 });
  e2 = await etat(p); dit(e2.ti === 0 && !e2.fini, 'soixante petits coups au hasard ne valident aucun trait');
  // boutons martelés
  for (z = 0; z < 12; z++) { await p.click('#montre', { delay: 0 }); await p.click('#efface', { delay: 0 }); }
  await tracer(p); e2 = await etat(p); dit(e2.ti === 1, 'après tout cela, un trait bien tracé est accepté');
  // doigt qui glisse hors de la feuille puis est relâché dehors
  var pts = await p.evaluate(function () { return window.EcoleLettres.trait(); });
  await p.mouse.move(pts[0].x, pts[0].y); await p.mouse.down(); await p.mouse.move(pts[8].x, pts[8].y); await p.mouse.move(5, 5); await p.mouse.up();
  await p.waitForTimeout(200); await tracer(p); e2 = await etat(p);
  dit(e2.ti === 2, 'un doigt qui sort de la feuille ne bloque pas le jeu');
  // retour à la maison en plein tracé, puis reprise
  pts = await p.evaluate(function () { return window.EcoleLettres.trait(); });
  await p.mouse.move(pts[0].x, pts[0].y); await p.mouse.down(); await p.mouse.move(pts[6].x, pts[6].y); await p.mouse.up();
  await p.click('#maison'); await p.click('.fiche[data-i="6"]'); await p.waitForTimeout(200);
  dit(await ecrireFiche(p), 'retour aux pages en pleine page, puis on recommence : la page se rejoue');
  // rechargement en pleine page
  var avant = await p.evaluate(function () { return localStorage.getItem('ecole-des-lettres'); });
  await p.reload(); var apres = await p.evaluate(function () { return localStorage.getItem('ecole-des-lettres'); });
  dit(avant === apres && (await etat(p)).ecran === 'accueil', 'rechargement en pleine page : le cahier est intact');
  await p.click('.age[data-age="4"]'); await p.click('.marche[data-m="0"]'); await p.click('#versCahier');
  var ecrit = await p.evaluate(function () { return document.querySelectorAll('.case.ecrit').length; });
  dit(ecrit >= 40, 'le cahier montre les ' + ecrit + ' modèles déjà écrits');
  await p.click('.case'); await p.waitForTimeout(200); dit(await ecrireFiche(p), 's’entraîner depuis le cahier marche');
  await p.context().close();

  /* ---------- 4. navigateurs difficiles ---------- */
  console.log('Navigateurs difficiles');
  async function unePage(options, nom, verif) {
    var q = await ouvrir(TAILLES[1], options); await q.click('.age[data-age="7"]'); await q.click('.fiche[data-i="0"]');
    var bon = true; for (var f = 0; f < 6; f++) { bon = (await ecrireFiche(q)) && bon; if ((await etat(q)).fini) await suivant(q); }
    var fin = await attendre(q, async function () { return (await etat(q)).ecran === 'fin'; });
    var plus = verif ? await verif(q) : true;
    dit(bon && fin && plus, nom); await q.context().close();
  }
  await unePage({ avant: function () { Storage.prototype.setItem = function () { throw new Error('plein'); }; } }, 'mémoire pleine (setItem refuse) : on joue quand même jusqu’au bout');
  await unePage({ avant: function () { Object.defineProperty(window, 'localStorage', { get: function () { throw new Error('interdit'); } }); } }, 'mémoire interdite (localStorage lève une erreur) : on joue quand même');
  await unePage({ avant: function () { try { localStorage.setItem('ecole-des-lettres', '{"cahier":{"4":null},"son":true}'); } catch (e) { } } }, 'mémoire abîmée : le jeu la répare et se joue');
  await unePage({ avant: function () { try { delete window.speechSynthesis; Object.defineProperty(window, 'speechSynthesis', { value: undefined }); window.SpeechSynthesisUtterance = undefined; } catch (e) { } } }, 'sans voix (speechSynthesis absent) : on joue quand même');
  await unePage({ sansCartes: true }, 'sans ../cartes/paquet.js : pas de paquet annoncé, « Ta page est rangée dans ton cahier »', async function (q) {
    await q.waitForTimeout(300); return q.evaluate(function () { return document.getElementById('cadeau').hidden && !document.getElementById('range').hidden; });
  });
  // la progression déjà enregistrée (ancien format) reste lue
  var q2 = await ouvrir(TAILLES[1], { avant: function () { try { if (!localStorage.getItem('ecole-des-lettres')) localStorage.setItem('ecole-des-lettres', JSON.stringify({ son: false, prenom: 'ZOÉ', cahier: { '4': { 'M-I': { t: [[150, 0, 150, 300]], e: 3, c: '#e2463f' } }, '7': {} } })); } catch (e) { } } });
  await q2.click('.age[data-age="4"]');
  var ancien = await q2.evaluate(function () { return { nb: document.getElementById('nbCahier').textContent, prenom: document.querySelector('.fiche[data-i="16"] span').textContent, muet: document.getElementById('son').getAttribute('aria-pressed') }; });
  dit(ancien.nb === '(1)' && ancien.prenom === 'ZOÉ' && ancien.muet === 'true', 'un cahier enregistré avant cette version (sans « pages ») est repris tel quel : prénom, son coupé, traces');
  await q2.context().close();

  /* ---------- 5. la mise en page, à cinq tailles ---------- */
  console.log('Mise en page');
  for (var t of TAILLES) {
    var r = await ouvrir(t), soucis = [];
    async function voir(nom) { await r.waitForTimeout(250); (await r.evaluate(examiner)).forEach(function (s) { soucis.push(nom + ' : ' + s); }); await capture(r, nom); }
    await voir('accueil');
    await r.click('.age[data-age="4"]'); await voir('pages-4');
    await r.click('.fiche[data-i="16"]'); await voir('prenom'); for (var c2 of 'MAXIMILIENNE'.split('')) await r.click('.touche[data-c="' + c2 + '"]'); await voir('prenom-long'); await r.click('#maison');
    await r.click('.fiche[data-i="6"]'); await r.waitForTimeout(900); await voir('geste');
    await tracer(r, 'envers'); await voir('conseil'); await r.click('#maison');
    await r.click('.fiche[data-i="12"]'); await r.waitForTimeout(500); await voir('capitale');
    var dedans = await r.evaluate(function () { var f = document.getElementById('feuille').getBoundingClientRect(), o = document.getElementById('outils').getBoundingClientRect(); return f.width > 250 && f.height > 180 && f.bottom <= innerHeight + 1 && o.bottom <= innerHeight + 1 && o.right <= innerWidth + 1; });
    if (!dedans) soucis.push('écrire : la feuille ou les outils sortent de l’écran');
    for (var f2 = 0; f2 < 5; f2++) { await ecrireFiche(r); if (f2 === 0) await voir('bravo'); await suivant(r); }
    await attendre(r, async function () { return (await etat(r)).ecran === 'fin'; }); await r.waitForTimeout(6500); await voir('fin');
    var atteint = await r.evaluate(function () { var b = document.getElementById('pageSuivante'); b.scrollIntoView(); var q = b.getBoundingClientRect(); return q.top >= 0 && q.bottom <= innerHeight + 1; });
    if (!atteint) soucis.push('fin : le bouton « Une autre page » est inatteignable');
    await r.click('#finCahier'); await voir('cahier');
    await r.goto(URL); await r.click('.age[data-age="7"]'); await voir('pages-7');
    await r.click('.fiche[data-i="10"]'); await r.waitForTimeout(600); await voir('mot'); await r.click('#maison');
    await r.click('.fiche[data-i="0"]'); await r.waitForTimeout(600); await voir('cursive');
    dit(!soucis.length, t[0] + ' × ' + t[1] + ' : douze écrans sans cible trop petite ni débordement' + (soucis.length ? '\n      ' + soucis.join('\n      ') : ''));
    await r.context().close();
  }

  dit(!erreurs.length, 'aucune erreur JavaScript pendant toute la partie' + (erreurs.length ? ' → ' + erreurs.slice(0, 5).join(' | ') : ''));
  await nav.close(); srv.close();
  console.log(ok ? '\nTout est bon (' + nbOk + ' vérifications).' : '\nÀ corriger.');
  process.exit(ok ? 0 : 1);
})().catch(function (e) { console.error(e); process.exit(2); });
