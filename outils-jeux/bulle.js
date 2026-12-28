// Contrôle du petit mot des points (joueurs/joueurs.js, annoncer) : que couvre-t-il pendant qu'on joue ? Même modèle que petits-ecrans.js.
//   node outils-jeux/bulle.js                          un échantillon varié (ECHANTILLON), une minute au plus
//   node outils-jeux/bulle.js --tous --part=1/8        tous les jeux, un huitième à la fois (deux parts ensemble au plus)
//   node outils-jeux/bulle.js jeu-tables/malin.html    seulement ceux-là
//   options : --taille=390x844   --captures=DOSSIER   --json=FICHIER   --ensemble=5   --journal   --joueurs=FICHIER (un autre joueurs.js, pour comparer avant et après)
// Dans chaque jeu, à 1024x768 puis 390x844, un joueur entre et touche. Au moment du toucher on annonce, comme le jeu le ferait, puis on regarde un peu plus d'une seconde après,
// quand l'écran a répondu : points gagnés, carte bientôt gagnée, points perdus, nouvel habit, message court. La mesure ne se sert pas du calcul de joueurs.js : elle refait le sien.
// ✗ : un texte à lire ou une chose à toucher sous le mot, un bouton pour sortir (maison, retour, fermer) touché, le mot hors de l'écran, trop petit (moins de 18 px), ou qui prend le toucher.
// Une petite gêne reste permise (au plus PERMIS de la surface du mot), ou la moindre quand l'écran n'a aucune place libre de cette taille ; elle est comptée à part (·).
// Et la pastille d'entrée (joueurs-serie : « Plus facile », le joueur, « ? ») : ce qu'elle couvre à l'accueil du jeu.
'use strict';
var fs = require('fs'), path = require('path'), C = require('./tous.js'), glMuet = require('./robot.js').glMuet, option = C.option, args = process.argv.slice(2);
var ECHANTILLON = 'jeu-tables/malin.html jeu-tables jeu-calcul jeu-notions jeu-programme jeu-metro jeu-echecs jeu-horloge jeu-3d-ocean jeu-3d-fusee jeu-tour-du-monde jeu-olympiades jeu-melodies jeu-internet jeu-frise'.split(' ');
var PERMIS = 0.12, TAILLES = option('taille') ? [option('taille').split('x').map(Number)] : [[1024, 768], [390, 844]], CAPTURES = option('captures'), SORTIE = option('json'), ENSEMBLE = +option('ensemble') || 8, JOURNAL = args.indexOf('--journal') >= 0;
var AUTRE = option('joueurs') && fs.readFileSync(option('joueurs'), 'utf8');

/* ---------- dans la page ---------- */
function hasard() { var g = 20261228; Math.random = function () { g = g * 16807 % 2147483647; return (g - 1) / 2147483646; }; }      // deux passages voient les mêmes questions
function outilsBulle() {
  var B = window.__bulle = {};
  function boite(r) { return { x: r.left, y: r.top, l: r.width, h: r.height }; }
  function commun(a, b) { var l = Math.min(a.right, b.right) - Math.max(a.left, b.left), h = Math.min(a.bottom, b.bottom) - Math.max(a.top, b.top); return l > 3 && h > 3 ? l * h : 0; }
  function opaque(e, haut) { for (; e && e !== haut; e = e.parentElement) { var s = getComputedStyle(e), m = /rgba?\(([^)]+)\)/.exec(s.backgroundColor), a = m ? m[1].split(',') : []; if (a.length === 3 || +a[3] > 0.6 || s.backgroundImage !== 'none') return true; } return false; }
  // visible pour de bon : pas rangé derrière un autre écran, regardé au milieu de la partie couverte
  function dessus(e, r, z) {
    var x = (Math.max(r.left, z.left) + Math.min(r.right, z.right)) / 2, y = (Math.max(r.top, z.top) + Math.min(r.bottom, z.bottom)) / 2, c = document.elementFromPoint(x, y);
    if (!c || c === e || c.contains(e) || e.contains(c)) return true; if (getComputedStyle(e).pointerEvents === 'none') return true;
    for (var p = c; p && !p.contains(e);) p = p.parentElement; return !opaque(c, p);
  }
  function coupe(e, r) { for (var p = e.parentElement; p && p !== document.body; p = p.parentElement) if (/hidden|auto|scroll|clip/.test(getComputedStyle(p).overflow)) { var q = p.getBoundingClientRect(); r = { left: Math.max(r.left, q.left), right: Math.min(r.right, q.right), top: Math.max(r.top, q.top), bottom: Math.min(r.bottom, q.bottom) }; } return r; }
  function petite(e) { var b = e.closest('button, a[href], label, [role="button"]'), r = b && b.getBoundingClientRect(); return !!b && r.width * r.height <= innerWidth * innerHeight * .08; }      // déjà comptée comme chose à toucher
  B.sous = function (z, hote) {      // ce qu'il y a sous ce rectangle
    var l = [], T = window.__tous;
    document.querySelectorAll('button, a[href], input, select, textarea, summary, label, [role="button"], [role="slider"], [role="switch"], [draggable="true"]').forEach(function (e) {
      if (e.closest('#joueurs-mot') || e === hote || !T.vu(e)) return; var r = coupe(e, e.getBoundingClientRect()), s = commun(r, z); if (!s || !dessus(e, r, z) ) return; var q = e.getBoundingClientRect(), tout = q.width * q.height; if (tout > innerWidth * innerHeight * .08 && s < tout * .4) return;      // une grande zone se touche à travers le mot : ses mots, eux, comptent plus bas
     
      var n = T.nom(e), maison = /maison|retour|accueil|ferme|\bjeux\b/i.test([e.id, e.className, e.getAttribute('aria-label'), e.textContent].join(' ')) && tout < innerWidth * innerHeight * .08; l.push({ genre: maison ? 'maison' : e.closest('header, nav, #barre') || /redire|[ée]cout|\bson\b|r[ée]glage|aide/i.test(n) ? 'bouton' : 'réponse', nom: n, aire: s });
    });
    for (var w = document.createTreeWalker(document.body, 4), n; (n = w.nextNode());) {
      if (!/[\p{L}\p{N}]/u.test(n.data)) continue; var e = n.parentElement; if (!e || /SCRIPT|STYLE|NOSCRIPT|OPTION|TITLE|DESC/i.test(e.tagName) || e.closest('#joueurs-mot') || petite(e) || !T.vu(e)) continue; var st = getComputedStyle(e); if (st.clip !== 'auto' || /inset\((50|100)%/.test(st.clipPath)) continue;
      var g = document.createRange(); g.selectNodeContents(n); var s = 0, ou = null; [].forEach.call(g.getClientRects(), function (r) { r = coupe(e, r); var a = commun(r, z); if (a && dessus(e, r, z)) { s += a; ou = r; } }); if (!ou) continue;
      var c = e.closest('[id],[class]'), nom = (e.id + ' ' + (e.getAttribute('class') || '') + ' ' + (c ? c.id + ' ' + (c.getAttribute('class') || '') : '')).toLowerCase();
      l.push({ genre: /quest|enonce|calcul|probl|phrase|mot\b/.test(nom) ? 'question' : /consigne|bulle|parole|dit|aide|h1|h2|titre|message/.test(nom + ' ' + e.tagName.toLowerCase()) || e.closest('[aria-live]') ? 'consigne' : 'texte', nom: '« ' + n.data.trim().replace(/\s+/g, ' ').slice(0, 40) + ' »', aire: s });
    }
    return l;
  };
  B.mot = function () {      // le mot, tel qu'il est posé
    var m = document.getElementById('joueurs-mot'); if (!m || m.hidden) return null; var p = (m.shadowRoot || m).querySelector('p'), z = p.getBoundingClientRect(), t = 99, touche = false;
    for (var w = document.createTreeWalker(p, 4), n; (n = w.nextNode());) if (n.data.trim() && n.parentElement.getClientRects().length) t = Math.min(t, parseFloat(getComputedStyle(n.parentElement).fontSize));
    [.1, .5, .9].forEach(function (f) { var c = document.elementFromPoint(z.left + z.width * f, z.top + z.height / 2); if (c && (c === m || m.contains(c))) touche = true; });
    return { boite: boite(z), texte: p.textContent, forme: p.className || 'points', police: t, touche: touche, dehors: z.left < 0 || z.top < 0 || z.right > innerWidth + 1 || z.bottom > innerHeight + 1, sous: B.sous(z, m), reserve: m.parentNode !== document.body, libre: libre(z, m) };
  };
  function libre(z, m) {      // un écran plein n'a aucune place de cette taille ; sinon, le mot aurait dû la prendre
    if (B.sous(z, m).length === 0) return true;
    for (var y = 10; y + z.height < innerHeight - 10; y += 24) for (var i = 0; i <= 4; i++) { var x = 10 + (innerWidth - 20 - z.width) * i / 4; if (!B.sous({ left: x, top: y, right: x + z.width, bottom: y + z.height, width: z.width, height: z.height }, m).length) return true; } return false;
  }
  B.serie = function () { var m = document.getElementById('joueurs-serie'); if (!m || m.hidden || !m.offsetWidth) return null; var z = m.getBoundingClientRect(); return { boite: boite(z), sous: B.sous(z, m) }; };
}

/* ---------- un jeu, à une taille ---------- */
async function essayer(nav, base, jeu, taille, etats) {
  var w = taille[0], en3d = /WebGLRenderer|three(\.|-)/.test(C.source(jeu)), age = w > 700 ? 9 : 5, r = { jeu: jeu, taille: w + 'x' + taille[1], vues: [], serie: null }, nom = C.nomFichier(jeu) + '_' + w;
  var ctx = await nav.newContext({ viewport: { width: w, height: taille[1] }, deviceScaleFactor: 1, hasTouch: true, isMobile: true, storageState: etats[age] });
  try {
    await polices(ctx, base); if (AUTRE) await ctx.route('**/joueurs/joueurs.js*', function (q) { return q.fulfill({ contentType: 'application/javascript; charset=utf-8', body: AUTRE }); });
    await ctx.addInitScript(hasard); await ctx.addInitScript(C.outilsPage); await ctx.addInitScript(outilsBulle); if (en3d) await ctx.addInitScript(glMuet);
    var p = await ctx.newPage(); p.setDefaultTimeout(20000); p.on('dialog', function (d) { d.dismiss().catch(function () { }); });
    var photo = async function (n) { if (!CAPTURES) return; if (en3d) { await p.evaluate(function () { window.__dessine = true; }); await C.pause(500); } await p.screenshot({ path: path.join(CAPTURES, nom + '_' + n + '.png'), timeout: 40000 }).catch(function () { }); if (en3d) await p.evaluate(function () { window.__dessine = false; }); };
    var toucher = async function () { var c = await p.evaluate(function () { return __tous.suivant(); }); if (c) await p.touchscreen.tap(c.x, c.y); };
    await p.goto(C.adresse(base, jeu), { waitUntil: 'load', timeout: 60000 });
    await p.waitForFunction(function () { return window.Joueurs && (document.querySelector('[data-entree]') && __tous.vu(document.querySelector('[data-entree]')) || __tous.age(4) || __tous.age(7)); }, null, { timeout: en3d && /data-age|\bage4\b/.test(C.source(jeu)) ? 45000 : 1500, polling: 150 }).catch(function () { });
    await C.pause(700); r.serie = await p.evaluate(function () { return __bulle.serie(); }); if (r.serie && r.serie.sous.length) await photo('serie'); if (en3d) await p.evaluate(function () { window.__dessine = false; });
    var chemin = C.ENTREES[jeu] || [], i, pt;
    for (i = 0; i < chemin.length; i++) { pt = await (await p.waitForFunction(C.viser, chemin[i], { timeout: 40000, polling: 200 })).jsonValue(); await p.touchscreen.tap(pt.x, pt.y); await C.pause(1200); }
    if (!chemin.length) { pt = await p.evaluate(function () { var e = [].filter.call(document.querySelectorAll('[data-entree]'), __tous.vu)[0] || __tous.age(7) || __tous.age(4); if (!e) return null; e.scrollIntoView({ block: 'nearest' }); var q = __tous.atteint(e); if (!q) e.click(); return q; }); if (pt) await p.touchscreen.tap(pt[0], pt[1]); await C.pause(en3d ? 1500 : 800); }
    await toucher(); await C.pause(en3d ? 1000 : 600);      // la carte du jeu, le premier exercice
    var formes = [['points', 4, 0, ''], ['carte'], ['perdus', -2, 0, ''], ['habit', 5, 2, ''], ['court', 0, 0, 'Niveau supérieur ! De nouvelles missions t’attendent.'], ['encore', 4, 0, '']];
    for (i = 0; i < formes.length; i++) {
      var f = formes[i], m;
      if (f[0] === 'carte') { m = await p.waitForFunction(function () { var m = __bulle.mot(); return m && /carte/.test(m.forme) && m; }, null, { timeout: 2600, polling: 100 }).catch(function () { return null; }); if (!m) continue; await C.pause(400); }
      else {
        if (p.url().indexOf(C.adresse(base, jeu)) !== 0) break; await toucher(); await C.pause(120);
        if (!await p.evaluate(function (f) { if (!window.Joueurs) return false; var d = performance.now(); Joueurs.annoncer(Joueurs.actif(), f[1], f[2], f[3] || undefined); (window.__temps = window.__temps || []).push(performance.now() - d); return true; }, f).catch(function () { return false; })) break; await C.pause(1250);
      }
      var lire = function () { return p.evaluate(function () { return window.__bulle && __bulle.mot(); }).catch(function () { return null; }); };
      m = await lire(); if (m && juger(m).graves.length) { await C.pause(500); m = await lire() || m; } if (!m) continue;      // machine chargée, écran encore en mouvement : on regarde une deuxième fois
      m.quoi = f[0]; m.temps = await p.evaluate(function () { return (window.__temps || [0]).slice(-1)[0]; }).catch(function () { return 0; }); r.vues.push(m); await photo(i + f[0]);
    }
    if (!r.vues.length) r.rate = 'le mot n’est jamais apparu';
  } catch (e) { r.rate = String(e.message).split('\n')[0]; }
  await ctx.close().catch(function () { }); return r;
}
function polices(ctx, base) {
  return ctx.route(function (u) { return u.origin !== base; }, function (r) {
    var u = r.request().url(); if (/fonts\.googleapis\.com/.test(u)) return r.fulfill({ contentType: 'text/css', body: '@font-face{font-family:"Baloo 2";font-weight:400 800;src:url(' + base + '/jeu-3d-ocean/moteur/baloo2-latin.woff2) format("woff2")}' });
    if (/^(data|blob):/.test(u)) return r.continue(); r.abort();
  });
}
async function joueur(nav, base, age) {
  var ctx = await nav.newContext(), p = await ctx.newPage(); await polices(ctx, base); await p.goto(base + '/joueurs/', { waitUntil: 'load' }); await p.waitForFunction(function () { return window.Joueurs; });
  await p.evaluate(function (a) { Joueurs.creer({ nom: 'Essai', perso: 'renard', couleur: Joueurs.COULEURS[0], age: a }); }, age); var e = await ctx.storageState(); await ctx.close(); return e;
}
// un écran : ce qui ne va pas (graves), ce qui reste permis (doutes)
function juger(m) {
  var g = [], d = [], aire = m.boite.l * m.boite.h, s = m.sous.reduce(function (a, x) { return a + x.aire; }, 0), quoi = m.sous.map(function (x) { return x.genre + ' ' + x.nom; }).slice(0, 4).join(', ');
  if (m.dehors) g.push('hors de l’écran'); if (m.police < 18) g.push('écrit en ' + m.police + ' px'); if (m.touche) g.push('prend le toucher');
  if (m.sous.some(function (x) { return x.genre === 'maison'; })) g.push('sur un bouton pour sortir'); if (s) (s / aire > PERMIS && m.libre ? g : d).push((m.libre ? '' : 'écran plein, ') + 'couvre ' + Math.round(100 * s / aire) + ' % : ' + quoi); return { graves: g, doutes: d };
}

(async function () {
  var liste = args.filter(function (x) { return x[0] !== '-'; }).map(function (x) { return x.replace(/\/$/, ''); }), part = option('part').split('/').map(Number), debut = Date.now();
  if (!liste.length) liste = args.indexOf('--tous') >= 0 ? C.dossiers().concat(['jeu-tables/malin.html']) : ECHANTILLON.filter(function (j) { return fs.existsSync(path.join(__dirname, '..', j)); }); if (part[1]) liste = liste.filter(function (_, i) { return i % part[1] === part[0] - 1; });
  if (CAPTURES) fs.mkdirSync(CAPTURES, { recursive: true });
  var s = await C.serveur(), base = 'http://127.0.0.1:' + s.address().port, nav = await require('playwright').chromium.launch({ args: ['--use-gl=angle', '--use-angle=swiftshader', '--enable-unsafe-swiftshader', '--ignore-gpu-blocklist'] });
  var etats = { 5: await joueur(nav, base, 5), 9: await joueur(nav, base, 9) }, file = [], res = [], parJeu = {}; liste.forEach(function (j) { TAILLES.forEach(function (t) { file.push([j, t]); }); });
  await Promise.all(Array.from({ length: Math.min(ENSEMBLE, file.length) }, async function () { var x; while ((x = file.shift())) { var r = await essayer(nav, base, x[0], x[1], etats); res.push(r); (parJeu[r.jeu] = parJeu[r.jeu] || []).push(r); if (parJeu[r.jeu].length === TAILLES.length) dire(parJeu[r.jeu]); } }));
  await nav.close(); s.close(); if (SORTIE) fs.writeFileSync(SORTIE, JSON.stringify(res));
  function dire(l) {
    var g = [], d = []; l.forEach(function (r) { var ou = r.taille + ' '; if (r.rate) g.push(ou + r.rate); if (r.serie && r.serie.sous.length) g.push(ou + 'pastille d’entrée sur ' + r.serie.sous.map(function (x) { return x.genre + ' ' + x.nom; }).join(', '));
      r.vues.forEach(function (m) { var v = juger(m); v.graves.forEach(function (t) { g.push(ou + m.quoi + ' : ' + t); }); v.doutes.forEach(function (t) { d.push(ou + m.quoi + ' : ' + t); }); if (JOURNAL) d.push(ou + m.quoi + ' : ' + [m.boite.x, m.boite.y, m.boite.l, m.boite.h].map(Math.round).join(' ') + ' « ' + m.texte + ' »'); }); });
    l.ko = g.length; if (!JOURNAL && g.length > 6) g = g.slice(0, 6).concat('… et ' + (g.length - 6) + ' autres (--journal)');
    console.log((g.length ? '✗ ' : d.length ? '· ' : '✓ ') + l[0].jeu + g.map(function (t) { return '\n    ✗ ' + t; }).join('') + d.map(function (t) { return '\n    · ' + t; }).join(''));
  }
  function jeux(f) { return Object.keys(parJeu).filter(function (j) { return parJeu[j].some(f); }).length; }
  function couvre(genre) { return jeux(function (r) { return r.vues.some(function (m) { return m.sous.some(function (x) { return !genre || x.genre === genre; }); }); }); }
  var vues = [].concat.apply([], res.map(function (r) { return r.vues; })), ko = Object.keys(parJeu).filter(function (j) { return parJeu[j].ko; }).length;
  var t = vues.map(function (m) { return m.temps; }).sort(function (a, b) { return a - b; });
  console.log('\n' + liste.length + ' jeux, ' + vues.length + ' annonces regardées en ' + Math.round((Date.now() - debut) / 1000) + ' s. Jeux où le mot couvre quelque chose : ' + couvre() + ' (consigne ' + couvre('consigne') + ', question ' + couvre('question') + ', autre texte ' + couvre('texte') + ', réponse ' + couvre('réponse') + ', bouton ' + couvre('bouton') + ', maison ' + couvre('maison') + ') ; pastille d’entrée : ' + jeux(function (r) { return r.serie && r.serie.sous.length; }) + '. ' + ko + ' avec un défaut. Temps du calcul : ' + Math.round(t[t.length >> 1] || 0) + ' ms d’ordinaire, ' + Math.round(t[t.length - 1] || 0) + ' au pire.');
  process.exit(ko ? 1 : 0);
})();
