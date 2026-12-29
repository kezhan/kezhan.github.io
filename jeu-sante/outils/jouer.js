// Joue réellement « Les petits docteurs » dans Chromium avec Playwright, au toucher : chaque manche de chaque mission,
// aux deux âges, à cinq tailles d'écran, avec une erreur volontaire par manche (pour lire l'aide), puis une série
// d'épreuves (double toucher, deux doigts, sauvegarde abîmée, pas de voix, etc.). Sort en erreur à la moindre anomalie.
//   (depuis la racine du site)  python3 -m http.server 8811 &
//   node jeu-sante/outils/jouer.js [dossier des captures]        JEU_URL=http://localhost:8811/jeu-sante/ par défaut
//   options : --vite (une seule taille pour les parcours complets)   --taille=820x1180 (celle-là seulement)   --sans-epreuves   --sans-parcours
// Le script ne dépend d'aucune fonction du jeu : il lit l'écran (le DOM) et les données (window.Missions), comme un enfant
// qui connaîtrait les réponses. mesurer.js réutilise ses fonctions.
'use strict';
var path = require('path'), fs = require('fs');
var URL_JEU = process.env.JEU_URL || 'http://localhost:8811/jeu-sante/';
var TAILLES = [{ w: 1180, h: 820 }, { w: 820, h: 1180 }, { w: 1024, h: 768 }, { w: 844, h: 390 }, { w: 390, h: 844 }];
var soucis = [], reprises = 0;
function souci(t) { soucis.push(t); console.log('  !! ' + t); }
function pause(ms) { return new Promise(function (r) { setTimeout(r, ms); }); }
function propre(s) { return String(s || '').replace(/[\u00a0\u202f]/g, ' ').replace(/\s+/g, ' ').trim(); }

/* ───────────── ouvrir une page ───────────── */
// o : { w, h, calme, avant (fonction ou texte injecté avant le jeu), route (fonction(page)), stockage (objet posé dans localStorage) }
async function ouvrir(nav, o) {
  o = o || {};
  var ctx = await nav.newContext({ viewport: { width: o.w || 1180, height: o.h || 820 }, deviceScaleFactor: 1, hasTouch: true, isMobile: false, reducedMotion: o.calme ? 'reduce' : 'no-preference' });
  var p = await ctx.newPage();
  p.erreurs = [];
  p.on('pageerror', function (e) { p.erreurs.push('exception : ' + e.message); });
  p.on('console', function (m) { if (m.type() === 'error' && !/Failed to load resource|net::ERR/i.test(m.text())) p.erreurs.push('console : ' + m.text()); });
  if (o.stockage) await p.addInitScript(function (s) { try { Object.keys(s).forEach(function (k) { if (localStorage.getItem('__pose_' + k) === null) { localStorage.setItem(k, s[k]); localStorage.setItem('__pose_' + k, '1'); } }); } catch (e) { /* rien */ } }, o.stockage);
  if (o.avant) await p.addInitScript(o.avant);
  if (o.route) await o.route(p);
  await p.goto(o.url || URL_JEU, { waitUntil: 'load' });
  await p.waitForTimeout(150);
  return p;
}
async function fermer(p, ou) {
  p.erreurs.forEach(function (e) { souci(ou + ' : ' + e); });
  await p.context().close();
}

/* ───────────── lire l'écran ───────────── */
async function lire(p) {
  return p.evaluate(function () {
    function vu(s) { var e = document.querySelector(s); return !!(e && !e.hidden && e.getClientRects().length); }
    var sc = document.getElementById('scene'), ici = -1;
    Array.prototype.forEach.call(document.querySelectorAll('#progres li'), function (li, k) { if (/\bici\b/.test(li.className)) ici = k; });
    return {
      ecran: document.body.dataset.ecran, age: document.body.dataset.serie || '', bravo: vu('#bravo'), continuer: vu('#continuer'),
      type: (sc.className.match(/t-(\w+)/) || [])[1] || '', manche: ici,
      etapes: Array.prototype.map.call(document.querySelectorAll('#progres li'), function (li) { return li.className.replace(/\s*ici\s*/, '').trim(); }),
      consigne: vu('#consigne') ? document.getElementById('consigne').textContent : '', aide: vu('#aide') ? document.getElementById('aide').textContent : '',
      savoir: vu('#savoir') ? document.getElementById('savoir').textContent : '', bulle: document.getElementById('bulle').className
    };
  });
}

/* ───────────── toucher ───────────── */
// attend que la cible soit visible et active, vérifie sa taille et qu'elle n'est ni hors écran ni cachée, puis la touche du doigt
async function toucher(p, sel, ou, o) {
  o = o || {};
  var b = null, t0 = Date.now();
  while (Date.now() - t0 < (o.attente || 4000)) {
    b = await p.evaluate(function (s) {
      var e = document.querySelector(s); if (!e || !e.getClientRects().length || e.disabled) return null;
      var st = getComputedStyle(e); if (st.pointerEvents === 'none' || st.visibility === 'hidden') return null;
      var r = e.getBoundingClientRect(), x = r.left + r.width / 2, y = r.top + r.height / 2, d = document.elementFromPoint(x, y);
      return { x: x, y: y, w: r.width, h: r.height, dessus: !!(d && (e === d || e.contains(d))), qui: d ? (d.id || d.className || d.tagName) : '', vw: innerWidth, vh: innerHeight };
    }, sel);
    if (b && (b.dessus || o.force)) break;
    await pause(60);
  }
  if (!b) { souci(ou + ' : cible introuvable ou inactive ' + sel); return false; }
  if (b.x < 0 || b.y < 0 || b.x > b.vw || b.y > b.vh) souci(ou + ' : cible hors écran ' + sel + ' (' + Math.round(b.x) + ', ' + Math.round(b.y) + ')');
  else if (!b.dessus) souci(ou + ' : cible cachée par « ' + b.qui + ' » ' + sel);
  if (Math.min(b.w, b.h) < 44) souci(ou + ' : cible tactile de ' + Math.round(b.w) + ' × ' + Math.round(b.h) + ' px (moins de 44) ' + sel);
  // Quand la machine est très chargée, Chromium peut prendre un toucher pour un appui long et ne produire aucun clic :
  // on le constate (aucun événement « click » reçu par la page) et on retouche. Le nombre de reprises est affiché à la fin.
  for (var essai = 0; essai < 3; essai++) {
    await p.evaluate(function () { window.__clic = false; window.addEventListener('click', function () { window.__clic = true; }, { capture: true, once: true }); });
    await p.touchscreen.tap(b.x, b.y);
    for (var k = 0; k < 6; k++) { if (await p.evaluate(function () { return window.__clic; })) return true; await pause(50); }
    reprises++;
  }
  souci(ou + ' : le toucher ne produit aucun clic ' + sel);
  return false;
}
// un doigt qui glisse, par le protocole de Chromium (touchscreen.tap ne sait que taper)
async function cdp(p) { if (!p._cdp) p._cdp = await p.context().newCDPSession(p); return p._cdp; }
async function doigt(p, type, points) { await (await cdp(p)).send('Input.dispatchTouchEvent', { type: type, touchPoints: points.map(function (q, k) { return { x: Math.round(q.x), y: Math.round(q.y), id: q.id === undefined ? k : q.id }; }) }); }

/* ───────────── contrôler la mise en page de l'écran affiché ───────────── */
async function controler(p, ou) {
  var r = await p.evaluate(function () {
    var o = [], W = innerWidth, H = innerHeight, d = document.documentElement;
    function vu(e) { if (!e || !e.getClientRects().length) return false; var s = getComputedStyle(e); return s.visibility !== 'hidden' && +s.opacity > 0.05; }
    function nom(e) { return (e.id ? '#' + e.id : '') + (typeof e.className === 'string' && e.className ? '.' + e.className.trim().split(/\s+/).join('.') : '') || e.tagName; }
    function rect(e) { var b = e.getBoundingClientRect(); return { l: b.left, t: b.top, r: b.right, b: b.bottom, w: b.width, h: b.height }; }
    if (d.scrollWidth > W + 1) o.push('débordement horizontal de ' + (d.scrollWidth - W) + ' px');
    var ecran = document.body.dataset.ecran, bravo = document.getElementById('bravo'), fin = bravo && !bravo.hidden;
    // tout ce qui se touche : dans l'écran, assez grand
    Array.prototype.forEach.call(document.querySelectorAll('button, a'), function (e) {
      if (!vu(e)) return; var b = rect(e);
      var defile = e.closest('#accueil, #carte, #bravo, #scene');   // ces boîtes peuvent défiler : on le signale à part
      if (b.l < -1 || b.r > W + 1 || b.t < -1 || (b.b > H + 1 && !defile)) o.push('hors écran : ' + nom(e) + ' ' + Math.round(b.l) + '..' + Math.round(b.r) + ' × ' + Math.round(b.t) + '..' + Math.round(b.b));
      if (!e.disabled && Math.min(b.w, b.h) < 44) o.push('cible de ' + Math.round(b.w) + ' × ' + Math.round(b.h) + ' px : ' + nom(e));
    });
    // les boîtes qui défilent : sur une tablette, rien ne doit avoir besoin de défiler
    [['#accueil', ecran === 'accueil'], ['#carte', ecran === 'carte'], ['#scene', ecran === 'jeu' && !fin], ['#texte', ecran === 'jeu' && !fin], ['#bravo', fin]].forEach(function (q) {
      var e = document.querySelector(q[0]); if (!q[1] || !vu(e)) return;
      if (e.scrollHeight > e.clientHeight + 2) o.push(q[0] + ' doit défiler de ' + (e.scrollHeight - e.clientHeight) + ' px');
      if (e.scrollWidth > e.clientWidth + 2) o.push(q[0] + ' déborde en largeur de ' + (e.scrollWidth - e.clientWidth) + ' px');
    });
    // les textes : jamais coupés par leur carte
    Array.prototype.forEach.call(document.querySelectorAll('.carte, .bac, .fiche, .mission, .aliment, .age, .carton, .case, #bulle, .touche, .ecranTel, #retour, #changer, .gros, #versCarte, #paquet, .zone'), function (c) {
      if (!vu(c)) return; var bc = rect(c);
      if (c.scrollWidth > c.clientWidth + 2 && getComputedStyle(c).overflowX !== 'visible') o.push('contenu coupé en largeur dans ' + nom(c));
      Array.prototype.forEach.call(c.querySelectorAll('.mot, b, em, i, p, h2, span.num, .grosMot'), function (t) {
        if (!vu(t) || !t.textContent.trim() || t.closest('#texte')) return; var bt = rect(t);
        if (bt.l < bc.l - 1 || bt.r > bc.r + 1 || bt.t < bc.t - 1 || bt.b > bc.b + 1) o.push('texte « ' + t.textContent.trim().slice(0, 28) + ' » dépasse de ' + nom(c));
        if (t.scrollWidth > t.clientWidth + 2 && t.clientWidth > 0 && getComputedStyle(t).display !== 'inline') o.push('texte « ' + t.textContent.trim().slice(0, 28) + ' » trop large dans ' + nom(c));
      });
    });
    // en jeu : la scène garde de la place, le docteur ne cache rien, rien ne se chevauche
    if (ecran === 'jeu' && !fin) {
      var sc = rect(document.getElementById('scene')), bu = rect(document.getElementById('bulle')), ours = document.querySelector('#ours svg'), barre = rect(document.getElementById('barre'));
      if (sc.b > H + 1 || sc.r > W + 1) o.push('la scène sort de l’écran');
      if (bu.b > H + 1) o.push('la bulle sort de l’écran');
      if (bu.t < barre.b - 1 || sc.t < barre.b - 1) o.push('le jeu passe sous la barre');
      if (sc.h < 180 || sc.w < 250) o.push('la scène ne fait plus que ' + Math.round(sc.w) + ' × ' + Math.round(sc.h) + ' px');
      function croise(a, b) { return a.l < b.r - 2 && b.l < a.r - 2 && a.t < b.b - 2 && b.t < a.b - 2; }
      if (croise(sc, bu)) o.push('la bulle chevauche la scène');
      if (ours && vu(ours)) { var bo = rect(ours); if (croise(bo, sc)) o.push('le docteur chevauche la scène'); if (croise(bo, bu)) o.push('le docteur chevauche la bulle'); if (bo.b > H + 1 || bo.l < -1) o.push('le docteur sort de l’écran'); }
      // les réponses ne se chevauchent pas entre elles
      var bs = Array.prototype.filter.call(document.querySelectorAll('#scene button'), vu).map(function (e) { return { e: e, b: rect(e) }; });
      for (var i = 0; i < bs.length; i++) for (var j = i + 1; j < bs.length; j++) if (!bs[i].e.contains(bs[j].e) && !bs[j].e.contains(bs[i].e) && croise(bs[i].b, bs[j].b)) o.push('deux boutons se chevauchent : ' + nom(bs[i].e) + ' et ' + nom(bs[j].e));
      // les images des cartes restent lisibles
      Array.prototype.forEach.call(document.querySelectorAll('#scene .carte .img, #scene .fiche .img, #scene .bac .img, #scene .aliment svg'), function (e) { if (!vu(e)) return; var b = rect(e); if (Math.min(b.w, b.h) < 34) o.push('image minuscule (' + Math.round(b.w) + ' × ' + Math.round(b.h) + ') dans ' + nom(e.parentNode)); });
    }
    if (fin) { var ca = rect(document.querySelector('#bravo .carton')); if (ca.t < -1 || ca.b > H + 1 || ca.l < -1 || ca.r > W + 1) o.push('le carton de fin sort de l’écran'); }
    // la barre : rien ne se chevauche
    var bb = Array.prototype.filter.call(document.querySelectorAll('#barre > *'), vu).map(rect);
    for (var a = 0; a < bb.length; a++) for (var c2 = a + 1; c2 < bb.length; c2++) if (bb[a].l < bb[c2].r - 1 && bb[c2].l < bb[a].r - 1) o.push('deux éléments de la barre se chevauchent');
    return o;
  });
  r.forEach(function (t) { souci(ou + ' : ' + t); });
  return r.length;
}
async function capture(p, dossier, nom) { if (dossier) await p.screenshot({ path: path.join(dossier, nom + '.png') }); }

/* ───────────── savoir jouer chaque manche ───────────── */
async function donnees(p, mi, i) {
  return p.evaluate(function (q) { var a = document.body.dataset.serie, M = window.Missions.M[a][q.mi]; return { n: M.manches.length, manche: q.i >= 0 ? M.manches[q.i] : null, titre: M.titre, id: M.id, retenir: M.retenir, total: window.Missions.M[a].length }; }, { mi: mi, i: i });
}
// frotter les taches qui restent, du bout du doigt
async function frotter(p, ou, o) {
  o = o || {};
  for (var tour = 0; tour < 40; tour++) {
    var t = await p.evaluate(function () {
      var svg = document.querySelector('#scene svg.grande'); if (!svg) return null;
      var g = svg.querySelector('.tache:not(.fait)'); if (!g) return { fini: true };
      var m = g.transform.baseVal.consolidate().matrix, c = svg.getScreenCTM();
      return { x: c.a * m.e + c.e, y: c.d * m.f + c.f, k: c.a, i: g.dataset.i };
    });
    if (!t) { souci(ou + ' : pas de scène à frotter'); return; }
    if (t.fini) return;
    var r = 16 * t.k, pts = [];
    for (var a = 0; a < 26; a++) pts.push({ x: t.x + (a % 2 ? r : -r), y: t.y + ((a % 4) < 2 ? -r * 0.5 : r * 0.5) });
    await doigt(p, 'touchStart', [pts[0]]);
    for (var k = 1; k < pts.length; k++) { await doigt(p, 'touchMove', [pts[k]]); if (o.lent) await pause(o.lent); }
    await doigt(p, 'touchEnd', []);
    if (o.unSeul) return;
  }
  souci(ou + ' : les taches ne partent pas en frottant');
}
// où taper pour répondre juste (ou faux) à la manche affichée
async function plan(p, m) {
  return p.evaluate(function (m) {
    function net(s) { return String(s || '').replace(/[\u00a0\u202f]/g, ' ').replace(/\s+/g, ' ').trim(); }
    var MI = window.Missions, sc = document.getElementById('scene');
    if (m.t === 'ordre') {
      var poses = sc.querySelectorAll('.carte.pose').length, n = sc.querySelectorAll('.carte').length;
      var libres = Array.prototype.map.call(sc.querySelectorAll('.carte:not(.pose)'), function (b) { return +b.dataset.k; });
      return { bon: '.ordre .carte[data-k="' + poses + '"]', faux: libres.filter(function (k) { return k !== poses; }).map(function (k) { return '.ordre .carte[data-k="' + k + '"]'; }), reste: n - poses };
    }
    if (m.t === 'tri') {
      var mot = net(sc.querySelector('.fiche .mot') && sc.querySelector('.fiche .mot').textContent), it = m.items.filter(function (x) { return net(x.mot) === mot; })[0];
      if (!it) return { inconnu: mot };
      return { bon: '.bac[data-id="' + it.bac + '"]', faux: m.bacs.filter(function (b) { return b.id !== it.bac; }).map(function (b) { return '.bac[data-id="' + b.id + '"]'; }), aide: it.aide, mot: mot, reste: sc.querySelectorAll('.reste i:not(.f)').length };
    }
    if (m.t === 'choix') {
      var r = { faux: [], aides: [], mots: [] };
      Array.prototype.forEach.call(sc.querySelectorAll('.option'), function (b) {
        var mot = net(b.querySelector('.mot').textContent), op = m.options.filter(function (x) { return net(x.mot) === mot; })[0]; r.mots.push(mot);
        if (!op) { r.inconnu = mot; return; }
        if (op.ok) r.bon = '.option[data-k="' + b.dataset.k + '"]'; else if (!b.disabled) { r.faux.push('.option[data-k="' + b.dataset.k + '"]'); r.aides.push(op.aide); }
      });
      return r;
    }
    if (m.t === 'assiette') {
      var pris = [], bons = [], pieges = m.plateau.filter(function (a) { return MI.ALIMENTS[a].fam === 'sucre'; });
      m.cases.forEach(function (c) { var id = m.plateau.filter(function (a) { return pris.indexOf(a) < 0 && MI.CASES[c].veut.indexOf(MI.ALIMENTS[a].fam) >= 0; })[0]; pris.push(id); bons.push({ c: c, a: id }); });
      return { bons: bons, piege: pieges[0], cases: m.cases };
    }
    if (m.t === 'appel') return { numero: m.numero, guide: !!m.guide };
    return {};
  }, m);
}
// joue la manche affichée. o.erreur : se trompe une fois d'abord (quand la manche le permet). Rend { erreur: bool, aide: texte }
async function jouerManche(p, m, ou, o) {
  o = o || {};
  var fait = { erreur: false, aide: '' }, q, k, e;
  async function aideVue(attendue) {
    await pause(120);
    e = await lire(p);
    fait.erreur = true; fait.aide = e.aide;
    if (!e.aide) souci(ou + ' : une erreur ne déclenche aucune aide');
    else {
      if (propre(e.aide).length < 25 || /^(essaie|réessaie|non|raté)/i.test(propre(e.aide))) souci(ou + ' : l’aide n’explique rien : « ' + e.aide + ' »');
      if (attendue && propre(e.aide).indexOf(propre(attendue)) < 0) souci(ou + ' : aide inattendue « ' + e.aide + ' » (attendue : « ' + attendue + ' »)');
    }
    if (o.apresErreur) await o.apresErreur(e);
  }
  if (m.t === 'frotte') { await frotter(p, ou, o); }
  else if (m.t === 'ordre') {
    q = await plan(p, m);
    if (o.erreur && q.faux.length) { await toucher(p, q.faux[q.faux.length - 1], ou); await aideVue(); }
    for (k = 0; k < 8; k++) { q = await plan(p, m); if (!q.reste) break; await toucher(p, q.bon, ou); await pause(40); }
  } else if (m.t === 'tri') {
    for (k = 0; k < 14; k++) {
      q = await plan(p, m);
      if (q.inconnu !== undefined) { if (!q.inconnu) break; souci(ou + ' : carte inconnue « ' + q.inconnu + ' »'); break; }
      if (o.erreur && !fait.erreur) { await toucher(p, q.faux[0], ou); await aideVue(q.aide); }
      await toucher(p, q.bon, ou); await pause(60);
      if (q.reste <= 1) break;
    }
  } else if (m.t === 'choix') {
    q = await plan(p, m);
    if (q.inconnu) souci(ou + ' : réponse inconnue « ' + q.inconnu + ' »');
    if (!q.bon) { souci(ou + ' : la bonne réponse n’est pas proposée'); return fait; }
    if (o.erreur && q.faux.length) { await toucher(p, q.faux[0], ou); await aideVue(q.aides[0]); }
    await toucher(p, q.bon, ou);
  } else if (m.t === 'assiette') {
    q = await plan(p, m);
    if (o.erreur && q.piege) {
      for (k = 0; k < q.bons.length; k++) { await toucher(p, '.case[data-c="' + q.bons[k].c + '"]', ou); await toucher(p, '.aliment[data-id="' + (k === 0 ? q.piege : q.bons[k].a) + '"]', ou); }
      await toucher(p, '.pret', ou); await aideVue();
    }
    for (k = 0; k < q.bons.length; k++) {
      var pleine = await p.evaluate(function (c) { return document.querySelector('.case[data-c="' + c + '"]').classList.contains('pleine'); }, q.bons[k].c);
      if (pleine) continue;
      await toucher(p, '.case[data-c="' + q.bons[k].c + '"]', ou); await toucher(p, '.aliment[data-id="' + q.bons[k].a + '"]', ou);
    }
    await toucher(p, '.pret', ou);
  } else if (m.t === 'appel') {
    q = await plan(p, m);
    if (o.erreur) {
      if (q.guide) { await toucher(p, '.touche[data-c="' + (q.numero[0] === '9' ? '3' : '9') + '"]', ou); await aideVue(); }
      else { await toucher(p, '.touche[data-c="1"]', ou); await toucher(p, '.touche[data-c="7"]', ou); await toucher(p, '.touche.appeler', ou); await aideVue(m.aide); }
    }
    for (k = 0; k < q.numero.length; k++) { await toucher(p, '.touche[data-c="' + q.numero[k] + '"]', ou); await pause(30); }
    await toucher(p, '.touche.appeler', ou);
  } else souci(ou + ' : type de manche inconnu ' + m.t);
  return fait;
}
async function attendre(p, test, ms, quoi, ou) {
  var t0 = Date.now(), e;
  while (Date.now() - t0 < ms) { e = await lire(p); if (test(e)) return e; await pause(50); }
  if (quoi) souci(ou + ' : ' + quoi + ' (attendu ' + ms + ' ms)');
  return e;
}

/* ───────────── une mission entière ───────────── */
// o : { erreurs: bool, dossier, prefixe, captures: 'tout' | 'types' | '', vus: {} (types déjà pris en photo), controle: bool }
async function jouerMission(p, mi, o) {
  o = o || {};
  var age = (await lire(p)).age, nomM = (o.nom || '') + ' ' + age + ' ans mission ' + (mi + 1);
  if (!await toucher(p, '.mission[data-k="' + mi + '"]', nomM)) return false;
  var e = await attendre(p, function (x) { return x.ecran === 'jeu' && x.type; }, 3000, 'la mission ne s’ouvre pas', nomM);
  var d = await donnees(p, mi, -1), joues = 0, erreurs = 0, fautes = {}, vus = o.vus || {};
  for (var tour = 0; tour < d.n * 3 + 4; tour++) {
    e = await lire(p);
    if (e.bravo) break;
    var i = e.manche, m = (await donnees(p, mi, i)).manche, ou = nomM + ' étape ' + (i + 1) + ' ' + (m ? m.t : '?');
    if (!m) { souci(ou + ' : étape introuvable'); return false; }
    if (m.t !== e.type) souci(ou + ' : la scène est de type ' + e.type);
    if (propre(e.consigne) !== propre(m.txt) && propre(e.consigne) !== propre(m.dire)) souci(ou + ' : consigne affichée inattendue « ' + e.consigne + ' »');
    var premiere = fautes[i] === undefined, cle = age + m.t, photo = o.captures === 'tout' || (o.captures === 'types' && !vus[cle]);
    await p.waitForTimeout(o.controle === false ? 220 : 380);   // les animations d'entrée finies avant de mesurer
    if (o.controle !== false && premiere) await controler(p, ou);
    if (photo && premiere) await capture(p, o.dossier, o.prefixe + '-m' + (mi + 1) + '-' + (i + 1) + '-' + m.t);
    var veutErreur = !!o.erreurs && premiere && m.t !== 'frotte';
    var f = await jouerManche(p, m, ou, { erreur: veutErreur, apresErreur: async function () {
      await p.waitForTimeout(400);
      if (o.controle !== false) await controler(p, ou + ' (aide)');
      if (photo) await capture(p, o.dossier, o.prefixe + '-m' + (mi + 1) + '-' + (i + 1) + '-' + m.t + '-aide');
    } });
    fautes[i] = f.erreur; joues++; if (f.erreur) erreurs++;
    e = await attendre(p, function (x) { return x.continuer; }, 4000, 'la manche ne se termine pas', ou);
    if (!e.continuer) return false;
    if (!propre(e.savoir) || propre(e.savoir).indexOf(propre(m.savoir)) < 0) souci(ou + ' : ce qu’il faut retenir n’est pas affiché (« ' + e.savoir + ' »)');
    if (e.etapes[i] !== (f.erreur ? 'revoir' : 'fait')) souci(ou + ' : étape marquée « ' + e.etapes[i] + ' » après ' + (f.erreur ? 'une erreur' : 'une réussite'));
    if (e.bulle !== (f.erreur ? 'presque' : 'bravo')) souci(ou + ' : bulle « ' + e.bulle + ' »');
    await p.waitForTimeout(o.controle === false ? 220 : 420);
    if (o.controle !== false) await controler(p, ou + ' (réussite)');
    if (photo && (f.erreur || !o.erreurs)) await capture(p, o.dossier, o.prefixe + '-m' + (mi + 1) + '-' + (i + 1) + '-' + m.t + (f.erreur ? '-presque' : '-savoir'));
    vus[cle] = 1;
    await toucher(p, '#continuer', ou);
    await attendre(p, function (x) { return x.bravo || (!x.continuer && x.type); }, 3000, 'rien après « Continuer »', ou);
  }
  e = await lire(p);
  if (!e.bravo) { souci(nomM + ' : la mission ne se termine pas'); return false; }
  if (o.erreurs && joues !== d.n + erreurs) souci(nomM + ' : ' + joues + ' manches jouées pour ' + d.n + ' étapes et ' + erreurs + ' erreurs (une étape ratée doit revenir une fois)');
  if (e.etapes.some(function (c) { return c !== 'fait'; })) souci(nomM + ' : toutes les étapes n’ont pas leur étoile à la fin');
  await p.waitForTimeout(o.controle === false ? 50 : 650);
  if (o.controle !== false) await controler(p, nomM + ' (fête)');
  var b = await p.evaluate(function () { return { titre: document.getElementById('bravoTitre').textContent, texte: document.getElementById('bravoTexte').textContent, suite: !document.getElementById('suivante').hidden, paquet: !document.getElementById('paquet').hidden, href: document.getElementById('paquet').getAttribute('href') }; });
  if (propre(b.titre) !== propre(d.titre) || propre(b.texte) !== propre(d.retenir)) souci(nomM + ' : le carton de fin n’affiche pas le bon résumé');
  if (b.suite !== (mi + 1 < d.total)) souci(nomM + ' : bouton « Mission suivante » ' + (b.suite ? 'affiché' : 'absent') + ' à tort');
  if (o.captures === 'tout' || (o.captures === 'types' && !vus[age + 'bravo'])) await capture(p, o.dossier, o.prefixe + '-m' + (mi + 1) + '-bravo');
  vus[age + 'bravo'] = 1;
  return b;
}

/* ───────────── un parcours complet : un âge, une taille ───────────── */
// la troisième série s'ouvre quand les huit missions de la deuxième sont réussies
var SEPT = JSON.stringify({ son: true, age: '', 7: { faits: ['mains', 'dents', 'dodo', 'bouger', 'manger', 'soleil', 'bobos', 'secours'] } });
async function parcours(nav, taille, age, o) {
  var nom = taille.w + 'x' + taille.h, prefixe = nom + '-' + age + 'ans', t0 = Date.now(), vus = {};
  var p = await ouvrir(nav, { w: taille.w, h: taille.h, stockage: age === '9' ? { 'sante-progres': SEPT } : null });
  await p.waitForTimeout(300);
  await controler(p, nom + ' accueil');
  await capture(p, o.dossier, nom + '-accueil');
  await toucher(p, '.age[data-age="' + (age === '9' ? '7' : age) + '"]', nom + ' accueil');
  await attendre(p, function (x) { return x.ecran === 'carte'; }, 2000, 'la carte des missions ne s’ouvre pas', nom);
  if (age === '9') { await p.waitForTimeout(500); await controler(p, prefixe + ' carte 7 finie'); await capture(p, o.dossier, prefixe + '-carte7'); await toucher(p, '#plusDifficile', prefixe); }
  await p.waitForTimeout(300);
  await controler(p, prefixe + ' carte');
  await capture(p, o.dossier, prefixe + '-carte');
  var total = await p.evaluate(function () { return window.Missions.M[document.body.dataset.serie].length; });
  var fermees = await p.evaluate(function () { return document.querySelectorAll('.mission:disabled').length; });
  if (fermees) souci(prefixe + ' : ' + fermees + ' missions fermées au départ (attendu 0)');
  for (var mi = 0; mi < total; mi++) {
    var b = await jouerMission(p, mi, { erreurs: true, dossier: o.dossier, prefixe: prefixe, captures: o.captures, vus: vus, nom: nom });
    if (!b) { souci(prefixe + ' : parcours interrompu à la mission ' + (mi + 1)); break; }
    if (!b.paquet) souci(prefixe + ' mission ' + (mi + 1) + ' : pas de paquet de cartes offert');
    else if (!/cartes\/index\.html\?age=/.test(b.href)) souci(prefixe + ' mission ' + (mi + 1) + ' : adresse du paquet inattendue ' + b.href);
    // on passe tantôt par « Mission suivante », tantôt par la carte
    if (mi % 2 === 0 || mi === total - 1) {
      await toucher(p, '#versCarte', prefixe + ' fête');
      await attendre(p, function (x) { return x.ecran === 'carte' && !x.bravo; }, 2000, 'retour à la carte impossible', prefixe);
      await p.waitForTimeout(250);
      await controler(p, prefixe + ' carte après ' + (mi + 1));
      var faites = await p.evaluate(function () { return document.querySelectorAll('.mission.fait').length; });
      if (faites !== mi + 1) souci(prefixe + ' : ' + faites + ' missions étoilées après ' + (mi + 1) + ' réussies');
      if (mi === total - 1) { await capture(p, o.dossier, prefixe + '-carte-diplome'); var titre = await p.evaluate(function () { return document.getElementById('carteTitre').textContent; }); if (!/Diplôme/.test(titre)) souci(prefixe + ' : pas de diplôme à la fin'); }
    } else {
      // « Mission suivante » lance directement la mission : on revient à la carte par la maison pour garder un seul chemin de jeu
      await toucher(p, '#suivante', prefixe + ' fête');
      await attendre(p, function (x) { return x.ecran === 'jeu' && !x.bravo; }, 2000, '« Mission suivante » ne lance rien', prefixe);
      await p.waitForTimeout(200);
      await toucher(p, '#maison', prefixe + ' en jeu');
      await attendre(p, function (x) { return x.ecran === 'carte'; }, 2000, 'la maison ne ramène pas à la carte', prefixe);
    }
  }
  var mem = await p.evaluate(function () { try { return JSON.parse(localStorage.getItem('sante-progres')); } catch (e) { return null; } });
  if (!mem || !mem[age] || mem[age].faits.length !== total) souci(prefixe + ' : la sauvegarde ne contient pas les ' + total + ' missions');
  await fermer(p, prefixe);
  console.log('  ' + prefixe + ' : parcours complet joué en ' + Math.round((Date.now() - t0) / 1000) + ' s');
}

/* ───────────── les épreuves ───────────── */
async function versCarte(p, age, ou) {
  await toucher(p, '.age[data-age="' + age + '"]', ou);
  return attendre(p, function (x) { return x.ecran === 'carte'; }, 2000, 'la carte des missions ne s’ouvre pas', ou);
}
var TOUT_OUVERT = JSON.stringify({ son: true, age: '', 4: { faits: ['mains', 'dents', 'dodo', 'bouger', 'manger', 'soleil', 'bobos', 'secours'] }, 7: { faits: ['mains', 'dents', 'dodo', 'bouger', 'manger', 'soleil', 'bobos', 'secours'] } });
// une fausse voix qui note tout ce qu'on lui fait dire
function fausseVoix() {
  window.__dit = [];
  var faux = { speaking: false, pending: false, paused: false, getVoices: function () { return [{ lang: 'fr-FR', name: 'Essai', default: true, localService: true, voiceURI: 'essai' }]; }, speak: function (u) { window.__dit.push(u.text); }, cancel: function () { }, pause: function () { }, resume: function () { }, addEventListener: function () { }, removeEventListener: function () { } };
  try { Object.defineProperty(window, 'speechSynthesis', { configurable: true, get: function () { return faux; } }); } catch (e) { /* rien */ }
  window.SpeechSynthesisUtterance = function (t) { this.text = t; };
}

// après une mission jouée sans jouerMission : finir ce qui reste à refaire, puis revenir à la carte
async function jouerFin(p, mi, ou) {
  for (var tour = 0; tour < 12; tour++) {
    var e = await lire(p); if (e.bravo) break;
    await jouerManche(p, (await donnees(p, mi, e.manche)).manche, ou);
    await attendre(p, function (x) { return x.continuer; }, 4000, 'manche non terminée', ou);
    await toucher(p, '#continuer', ou); await p.waitForTimeout(250);
  }
  await toucher(p, '#versCarte', ou); await p.waitForTimeout(400);
}

async function epreuves(nav, dossier) {
  var p, e, ou, k, q;

  /* 1. double toucher rapide sur tout ce qui se touche */
  ou = 'double toucher';
  p = await ouvrir(nav, { stockage: { 'sante-progres': TOUT_OUVERT } });
  async function deuxFois(sel) { await p.waitForFunction(function () { return !/\b(attend|ecoute)\b/.test(document.body.className); }, null, { timeout: 3000 }).catch(function () { }); var b = await p.locator(sel).first().boundingBox(); if (!b) { souci(ou + ' : introuvable ' + sel); return; } var x = b.x + b.width / 2, y = b.y + b.height / 2; await p.touchscreen.tap(x, y); await p.touchscreen.tap(x, y); }
  await deuxFois('.age[data-age="4"]'); await p.waitForTimeout(300);
  e = await lire(p); if (e.ecran !== 'carte') souci(ou + ' sur l’âge : on arrive sur « ' + e.ecran + ' » (le second toucher a lancé autre chose)');
  if (e.ecran === 'jeu') { await toucher(p, '#maison', ou); await p.waitForTimeout(200); }
  // double toucher sur une mission, puis sur la bonne réponse, puis sur Continuer : on ne doit sauter aucune étape
  await deuxFois('.mission[data-k="3"]'); await p.waitForTimeout(400);   // 4 ans, mission 4 : choix, tri, ordre, choix
  e = await lire(p); if (e.ecran !== 'jeu' || e.manche !== 0) souci(ou + ' sur une mission : étape ' + (e.manche + 1) + ' de « ' + e.ecran + ' »');
  for (k = 0; k < 4; k++) {
    e = await lire(p); var m = (await donnees(p, 3, e.manche)).manche; q = await plan(p, m);
    if (e.manche !== k) souci(ou + ' : étape ' + (e.manche + 1) + ' au lieu de ' + (k + 1) + ' (une étape a été sautée)');
    if (m.t === 'choix') await deuxFois(q.bon);
    else if (m.t === 'tri') { for (var z = 0; z < 12; z++) { q = await plan(p, m); if (!q.bon) break; await deuxFois(q.bon); await p.waitForTimeout(80); if (q.reste <= 1) break; } }
    else if (m.t === 'ordre') { for (z = 0; z < 6; z++) { q = await plan(p, m); if (!q.reste) break; await deuxFois(q.bon); await p.waitForTimeout(60); } }
    e = await attendre(p, function (x) { return x.continuer; }, 3000, 'manche non terminée', ou + ' étape ' + (k + 1));
    if (e.etapes[k] !== 'fait') souci(ou + ' étape ' + (k + 1) + ' ' + m.t + ' : marquée « ' + e.etapes[k] + ' » alors que seules de bonnes réponses ont été touchées deux fois');
    if (e.aide) souci(ou + ' étape ' + (k + 1) + ' : une aide s’affiche sans erreur');
    await deuxFois('#continuer'); await p.waitForTimeout(350);
  }
  e = await lire(p); if (!e.bravo) souci(ou + ' : la mission n’est pas terminée après 4 étapes');
  await deuxFois('#versCarte'); await p.waitForTimeout(300);
  e = await lire(p); if (e.ecran !== 'carte') souci(ou + ' sur « Toutes les missions » : écran « ' + e.ecran + ' »');
  // double toucher sur une mauvaise réponse : une seule aide, pas de blocage
  await toucher(p, '.mission[data-k="0"]', ou); await p.waitForTimeout(300);
  await toucher(p, '#maison', ou); await p.waitForTimeout(200);
  await toucher(p, '.mission[data-k="6"]', ou); await p.waitForTimeout(400);
  m = (await donnees(p, 6, 0)).manche; q = await plan(p, m); await deuxFois(q.faux[0]); await p.waitForTimeout(200);
  e = await lire(p); if (!e.aide) souci(ou + ' sur une mauvaise réponse : pas d’aide');
  q = await plan(p, m); await toucher(p, q.bon, ou);
  e = await attendre(p, function (x) { return x.continuer; }, 3000, 'manche bloquée après un double toucher faux', ou);
  // double toucher sur les touches du téléphone (4 ans, mission 8, étape 2 : le 15 guidé)
  await toucher(p, '#maison', ou); await p.waitForTimeout(200);
  await toucher(p, '.mission[data-k="7"]', ou); await p.waitForTimeout(300);
  await jouerManche(p, (await donnees(p, 7, 0)).manche, ou); await attendre(p, function (x) { return x.continuer; }, 3000, 'manche non terminée', ou);
  await toucher(p, '#continuer', ou); await p.waitForTimeout(300);
  await deuxFois('.touche[data-c="1"]'); await p.waitForTimeout(150);
  var tape = await p.evaluate(function () { return document.querySelectorAll('.chiffres b.mis').length; });
  e = await lire(p);
  console.log('  ' + ou + ' sur la touche 1 du 15 guidé : ' + tape + ' chiffre(s) posé(s), aide : ' + (e.aide ? '« ' + e.aide + ' »' : 'aucune'));
  if (tape !== 1) souci(ou + ' sur une touche : ' + tape + ' chiffres posés');
  if (e.aide) souci(ou + ' sur une touche : compté comme une erreur (« ' + e.aide + ' »)');
  await fermer(p, ou);

  /* 2. deux doigts en même temps */
  ou = 'deux doigts';
  p = await ouvrir(nav, { stockage: { 'sante-progres': TOUT_OUVERT } });
  await versCarte(p, '7', ou);
  // deux missions touchées ensemble : une seule s'ouvre, proprement
  var b1 = await p.locator('.mission[data-k="0"]').boundingBox(), b2 = await p.locator('.mission[data-k="3"]').boundingBox();
  await doigt(p, 'touchStart', [{ x: b1.x + 40, y: b1.y + 60, id: 0 }, { x: b2.x + 40, y: b2.y + 60, id: 1 }]); await doigt(p, 'touchEnd', []);
  await p.waitForTimeout(400);
  e = await lire(p); if (e.ecran === 'jeu' && !e.type) souci(ou + ' sur deux missions : écran de jeu vide');
  if (e.ecran === 'jeu') { await toucher(p, '#maison', ou); await p.waitForTimeout(200); }
  // la bonne et une mauvaise réponse ensemble (7 ans, mission 4, étape 1 : choix)
  await toucher(p, '.mission[data-k="3"]', ou); await p.waitForTimeout(400);
  m = (await donnees(p, 3, 0)).manche; q = await plan(p, m);
  b1 = await p.locator(q.bon).boundingBox(); b2 = await p.locator(q.faux[0]).boundingBox();
  await doigt(p, 'touchStart', [{ x: b1.x + b1.width / 2, y: b1.y + b1.height / 2, id: 0 }, { x: b2.x + b2.width / 2, y: b2.y + b2.height / 2, id: 1 }]); await doigt(p, 'touchEnd', []);
  await p.waitForTimeout(500);
  e = await lire(p);
  console.log('  ' + ou + ' sur la bonne et une mauvaise réponse : ' + (e.continuer ? 'manche terminée (' + e.etapes[0] + ')' : e.aide ? 'aide affichée' : 'rien ne se passe'));
  if (!e.continuer) { q = await plan(p, m); if (q.bon) await toucher(p, q.bon, ou); e = await attendre(p, function (x) { return x.continuer; }, 3000, 'manche bloquée après deux doigts', ou); }
  await toucher(p, '#maison', ou); await p.waitForTimeout(200);
  // frotter à deux doigts (7 ans, mission 1, étape 1)
  await toucher(p, '.mission[data-k="0"]', ou); await p.waitForTimeout(400);
  var c = await p.locator('#scene svg.grande').boundingBox();
  var A = [], B = [];
  for (k = 0; k < 30; k++) { A.push({ x: c.x + c.width * (0.2 + 0.02 * (k % 6)), y: c.y + c.height * (0.3 + 0.015 * k), id: 0 }); B.push({ x: c.x + c.width * (0.7 + 0.02 * (k % 6)), y: c.y + c.height * (0.3 + 0.015 * k), id: 1 }); }
  await doigt(p, 'touchStart', [A[0], B[0]]);
  for (k = 1; k < 30; k++) await doigt(p, 'touchMove', [A[k], B[k]]);
  await doigt(p, 'touchEnd', []);
  await p.waitForTimeout(200);
  await frotter(p, ou + ' (frotter ensuite à un doigt)');
  await attendre(p, function (x) { return x.continuer; }, 4000, 'le frottage ne se termine pas après deux doigts', ou);
  await fermer(p, ou);

  /* 3. sauvegardes abîmées */
  var mauvaises = ['{pas du json', '[]', '"texte"', '42', 'null', 'true', '{"4":{"faits":"mains"},"7":{"faits":[]}}', '{"4":{"faits":[null,3,{"a":1},"inconnue"]},"7":{"faits":[]},"son":"oui","age":9}', '{"4":{},"7":{}}', '{"4":null,"7":null}',
    '{"son":true,"age":"7","4":{"faits":["mains","mains","mains"]},"7":{"faits":["secours"]}}', '{"son":0,"age":["4"],"4":{"faits":[]},"7":{"faits":[]},"__proto__":{"x":1}}'];
  for (k = 0; k < mauvaises.length; k++) {
    ou = 'sauvegarde abîmée ' + (k + 1) + ' (' + mauvaises[k].slice(0, 30) + ')';
    p = await ouvrir(nav, { stockage: { 'sante-progres': mauvaises[k], 'cartes-album-4': '{pas du json', 'cartes-album-7': '[1,2' } });
    for (var a = 0; a < 2; a++) {
      var age = a ? '7' : '4';
      e = await versCarte(p, age, ou);
      var etatCarte = await p.evaluate(function () { return { n: document.querySelectorAll('.mission').length, ouvertes: document.querySelectorAll('.mission:not(:disabled)').length, texte: document.getElementById('carteTexte').textContent }; });
      if (etatCarte.n !== 8 || etatCarte.ouvertes < 1) souci(ou + ' : carte des ' + age + ' ans cassée (' + etatCarte.n + ' missions, ' + etatCarte.ouvertes + ' ouvertes)');
      if (/NaN|undefined|null/.test(etatCarte.texte)) souci(ou + ' : texte de la carte « ' + etatCarte.texte + ' »');
      if (a === 0) { var fin = await jouerMission(p, 0, { controle: false, nom: ou }); if (!fin) souci(ou + ' : mission 1 injouable'); else await toucher(p, '#versCarte', ou); await p.waitForTimeout(200); await toucher(p, '#changer', ou); await p.waitForTimeout(200); }
    }
    var apres = await p.evaluate(function () { try { var x = JSON.parse(localStorage.getItem('sante-progres')); return x && Array.isArray(x[4].faits) && x[4].faits.indexOf('mains') >= 0; } catch (err) { return false; } });
    if (!apres) souci(ou + ' : la mission réussie n’est pas enregistrée ensuite');
    await fermer(p, ou);
  }

  /* 4. localStorage interdit : toute lecture ou écriture lève une exception */
  ou = 'localStorage interdit';
  p = await ouvrir(nav, { avant: function () { Object.defineProperty(window, 'localStorage', { configurable: true, get: function () { throw new DOMException('interdit', 'SecurityError'); } }); } });
  await versCarte(p, '4', ou);
  var r4 = await jouerMission(p, 0, { controle: false, nom: ou });
  if (!r4) souci(ou + ' : mission 1 injouable');
  else { if (r4.paquet) souci(ou + ' : un paquet de cartes est annoncé alors que rien ne peut être gardé'); await toucher(p, '#suivante', ou); e = await attendre(p, function (x) { return x.ecran === 'jeu' && !x.bravo; }, 2000, 'mission suivante impossible', ou); }
  await fermer(p, ou);
  ou = 'localStorage qui refuse d’écrire';
  p = await ouvrir(nav, { avant: function () { Storage.prototype.setItem = function () { throw new DOMException('plein', 'QuotaExceededError'); }; } });
  await versCarte(p, '7', ou);
  if (!await jouerMission(p, 0, { controle: false, nom: ou })) souci(ou + ' : mission 1 injouable');
  await fermer(p, ou);

  /* 5. rechargement et retour arrière en cours de partie */
  ou = 'rechargement en cours de partie';
  p = await ouvrir(nav, {});
  await versCarte(p, '4', ou);
  await jouerMission(p, 0, { controle: false, nom: ou });
  await toucher(p, '#suivante', ou); await p.waitForTimeout(300);
  await jouerManche(p, (await donnees(p, 1, 0)).manche, ou); await p.waitForTimeout(700);
  await p.reload({ waitUntil: 'load' }); await p.waitForTimeout(300);
  e = await lire(p);
  if (e.ecran !== 'accueil' && e.ecran !== 'carte') souci(ou + ' : écran « ' + e.ecran + ' » après rechargement');
  if (e.ecran === 'accueil') await versCarte(p, '4', ou);
  q = await p.evaluate(function () { return { faites: document.querySelectorAll('.mission.fait').length, ouvertes: document.querySelectorAll('.mission:not(:disabled)').length }; });
  if (q.faites !== 1 || q.ouvertes !== 8) souci(ou + ' : ' + q.faites + ' mission faite et ' + q.ouvertes + ' ouvertes après rechargement (attendu 1 et 8)');
  await controler(p, ou + ' (carte)');
  // retour arrière du navigateur depuis une partie : on ne doit pas rester sur un écran cassé
  await toucher(p, '.mission[data-k="1"]', ou); await p.waitForTimeout(300);
  var avantRetour = p.url();
  await p.goBack({ waitUntil: 'load', timeout: 3000 }).catch(function () { });
  await p.waitForTimeout(300);
  var apresRetour = p.url();
  console.log('  retour arrière en cours de partie : ' + (apresRetour === avantRetour ? 'on reste dans le jeu, écran « ' + (await lire(p)).ecran + ' »' : 'on quitte le jeu vers ' + apresRetour));
  if (apresRetour === avantRetour && (await lire(p)).ecran !== 'carte') souci(ou + ' : le retour arrière en pleine mission ne ramène pas à la carte');
  if (apresRetour === avantRetour) {   // la maison, puis une autre mission, puis retour : toujours la carte, jamais hors du jeu
    await toucher(p, '.mission[data-k="1"]', ou); await p.waitForTimeout(500); await toucher(p, '#maison', ou); await p.waitForTimeout(500);
    await toucher(p, '.mission[data-k="0"]', ou); await p.waitForTimeout(500);
    await p.goBack({ waitUntil: 'load', timeout: 3000 }).catch(function () { }); await p.waitForTimeout(400);
    if (p.url() !== avantRetour || (await lire(p)).ecran !== 'carte') souci(ou + ' : second retour arrière : ' + p.url() + ', écran « ' + (await lire(p)).ecran + ' »');
  }
  if (apresRetour !== avantRetour && !/about:blank/.test(apresRetour)) { await p.goForward({ waitUntil: 'load' }).catch(function () { }); await p.waitForTimeout(300); }
  if (/about:blank/.test(p.url())) await p.goto(URL_JEU, { waitUntil: 'load' });
  e = await lire(p);
  if (['accueil', 'carte', 'jeu'].indexOf(e.ecran) < 0) souci(ou + ' : écran inconnu après retour arrière');
  if (e.ecran === 'jeu' && !e.type) souci(ou + ' : écran de jeu vide après retour arrière');
  // la page rendue par le cache du navigateur (bfcache) puis rejouée
  if (e.ecran === 'accueil') await versCarte(p, '4', ou);
  if ((await lire(p)).ecran === 'jeu') { await toucher(p, '#maison', ou); await p.waitForTimeout(200); }
  if (!await jouerMission(p, 1, { controle: false, nom: ou + ' (après retour)' })) souci(ou + ' : mission 2 injouable après retour arrière');
  await fermer(p, ou);

  /* 6. mouvement réduit */
  ou = 'mouvement réduit';
  p = await ouvrir(nav, { calme: true, stockage: { 'sante-progres': TOUT_OUVERT } });
  var anime = await p.evaluate(function () { return document.getAnimations().filter(function (x) { return x.playState === 'running'; }).length; });
  if (anime) souci(ou + ' : ' + anime + ' animation(s) tournent sur l’accueil');
  await versCarte(p, '7', ou);
  for (k = 0; k < 8; k += 7) {
    if (!await jouerMission(p, k, { erreurs: true, nom: ou, dossier: dossier, prefixe: '1180x820-7ans-calme', captures: k === 0 ? '' : '' })) souci(ou + ' : mission ' + (k + 1) + ' injouable');
    anime = await p.evaluate(function () { var c = document.getElementById('fete'), x = c.getContext('2d'), d = x.getImageData(0, 0, c.width, c.height).data, n = 0; for (var i = 3; i < d.length; i += 4000) if (d[i]) n++; return { anim: document.getAnimations().filter(function (x) { return x.playState === 'running'; }).length, confettis: n }; });
    if (anime.anim || anime.confettis) souci(ou + ' : ' + anime.anim + ' animation(s) et des confettis (' + anime.confettis + ') à la fête');
    if (k === 0) await capture(p, dossier, '1180x820-7ans-calme-bravo');
    await toucher(p, '#versCarte', ou); await p.waitForTimeout(200);
  }
  await fermer(p, ou);

  /* 7. son coupé : plus aucun son ni aucune voix, et le choix est gardé */
  ou = 'son coupé';
  p = await ouvrir(nav, { avant: 'window.__sons = 0; (' + fausseVoix.toString() + ')(); (function () { var A = window.AudioContext; if (!A) return; var cree = A.prototype.createOscillator; A.prototype.createOscillator = function () { window.__sons++; return cree.apply(this, arguments); }; })();' });
  await toucher(p, '#son', ou);
  if ((await p.getAttribute('#son', 'aria-pressed')) !== 'true') souci(ou + ' : le bouton ne passe pas à « coupé »');
  await versCarte(p, '4', ou);
  await jouerMission(p, 0, { erreurs: true, controle: false, nom: ou });
  q = await p.evaluate(function () { return { sons: window.__sons, dit: window.__dit.length }; });
  if (q.sons || q.dit) souci(ou + ' : ' + q.sons + ' son(s) et ' + q.dit + ' phrase(s) malgré le son coupé');
  await capture(p, dossier, '1180x820-4ans-son-coupe-bravo');
  await p.reload({ waitUntil: 'load' }); await p.waitForTimeout(200);
  if ((await p.getAttribute('#son', 'aria-pressed')) !== 'true') souci(ou + ' : le son revient tout seul après rechargement');
  await toucher(p, '#son', ou);
  if ((await p.getAttribute('#son', 'aria-pressed')) !== 'false') souci(ou + ' : impossible de remettre le son');
  await fermer(p, ou);

  /* 8. la voix : à 4 ans, tout est dit (consigne, réponses proposées, aide, ce qu'on retient) */
  ou = 'voix à 4 ans';
  p = await ouvrir(nav, { avant: fausseVoix, stockage: { 'sante-progres': TOUT_OUVERT } });
  await versCarte(p, '4', ou);
  q = await p.evaluate(function () { return window.__dit.slice(); });
  if (!q.length) souci(ou + ' : la carte des missions n’est pas annoncée');
  // la mission 1, puis les missions 7 et 8, où l'on parle des médicaments et des produits de la maison
  for (var mv = 0; mv < 8; mv += (mv ? 1 : 6)) {
  ou = 'voix à 4 ans, mission ' + (mv + 1);
  await p.evaluate(function () { window.__dit = []; });
  await toucher(p, '.mission[data-k="' + mv + '"]', ou); await p.waitForTimeout(300);
  var redire = await p.evaluate(function () { var b = document.getElementById('redire'); return !b.hidden && b.getClientRects().length > 0; });
  if (!redire) souci(ou + ' : pas de bouton pour réécouter');
  var dMission = await donnees(p, mv, -1);
  for (k = 0; k < dMission.n; k++) {
    e = await lire(p); m = (await donnees(p, mv, e.manche)).manche;
    q = await p.evaluate(function () { return window.__dit.slice(); });
    var dernier = propre(q[q.length - 1] || '');
    if (dernier.indexOf(propre(m.dire || m.txt).replace(/[«»]/g, '').replace(/\s+/g, ' ')) < 0) souci(ou + ' étape ' + (k + 1) + ' : la consigne n’est pas dite (« ' + dernier + ' »)');
    if (m.t === 'choix') (await plan(p, m)).mots.forEach(function (mot) { if (dernier.indexOf(mot) < 0) souci(ou + ' étape ' + (k + 1) + ' : la réponse « ' + mot + ' » n’est pas dite'); });
    if (m.t === 'tri' && dernier.indexOf((await plan(p, m)).mot) < 0) souci(ou + ' étape ' + (k + 1) + ' : la première carte à ranger n’est pas dite');
    if (k === 2) {   // réécouter
      await p.evaluate(function () { window.__dit = []; }); await toucher(p, '#redire', ou); await p.waitForTimeout(100);
      q = await p.evaluate(function () { return window.__dit.slice(); });
      if (q.length !== 1 || propre(q[0]) !== dernier) souci(ou + ' : « réécouter » ne redit pas la consigne');
    }
    var f = await jouerManche(p, m, ou, { erreur: mv === 0 && m.t !== 'frotte' });
    e = await attendre(p, function (x) { return x.continuer; }, 4000, 'manche non terminée', ou);
    q = await p.evaluate(function () { return window.__dit.slice(); });
    if (f.erreur && !q.some(function (t) { return propre(t).indexOf(propre(f.aide).replace(/[«»]/g, '').replace(/\s+/g, ' ')) >= 0; })) souci(ou + ' étape ' + (k + 1) + ' : l’aide n’est pas dite');
    if (propre(q[q.length - 1]).indexOf(propre(m.savoir)) < 0) souci(ou + ' étape ' + (k + 1) + ' : ce qu’on retient n’est pas dit');
    await p.evaluate(function () { window.__dit = []; });
    await toucher(p, '#continuer', ou); await p.waitForTimeout(250);
  }
  await jouerFin(p, mv, ou);
  }
  await fermer(p, ou);
  // à 7 ans : rien n'est dit tout seul, mais le bouton lit la consigne
  ou = 'voix à 7 ans';
  p = await ouvrir(nav, { avant: fausseVoix });
  await versCarte(p, '7', ou); await toucher(p, '.mission[data-k="0"]', ou); await p.waitForTimeout(300);
  q = await p.evaluate(function () { return window.__dit.slice(); });
  if (q.length) souci(ou + ' : le jeu parle tout seul (« ' + q[0] + ' »)');
  await toucher(p, '#redire', ou); await p.waitForTimeout(100);
  q = await p.evaluate(function () { return window.__dit.slice(); });
  if (q.length !== 1) souci(ou + ' : le bouton de lecture ne lit rien');
  await fermer(p, ou);

  /* 9. pas de voix du tout : speechSynthesis absent, ou présent mais sans aucune voix, ou qui lève une exception */
  var sansVoix = [
    ['speechSynthesis absent', function () { try { Object.defineProperty(window, 'speechSynthesis', { configurable: true, get: function () { return undefined; } }); delete window.SpeechSynthesisUtterance; } catch (e) { /* rien */ } }],
    ['speechSynthesis sans voix', function () { var faux = { getVoices: function () { return []; }, speak: function () { }, cancel: function () { }, addEventListener: function () { } }; Object.defineProperty(window, 'speechSynthesis', { configurable: true, get: function () { return faux; } }); }],
    ['speechSynthesis qui lève des exceptions', function () { var faux = { getVoices: function () { throw new Error('non'); }, speak: function () { throw new Error('non'); }, cancel: function () { throw new Error('non'); } }; Object.defineProperty(window, 'speechSynthesis', { configurable: true, get: function () { return faux; } }); }],
    ['pas de WebAudio', function () { try { Object.defineProperty(window, 'AudioContext', { configurable: true, get: function () { return undefined; } }); Object.defineProperty(window, 'webkitAudioContext', { configurable: true, get: function () { return undefined; } }); } catch (e) { /* rien */ } }]
  ];
  for (k = 0; k < sansVoix.length; k++) {
    ou = sansVoix[k][0];
    p = await ouvrir(nav, { avant: sansVoix[k][1], stockage: { 'sante-progres': TOUT_OUVERT } });
    await versCarte(p, '4', ou);
    for (var mi = 0; mi < 8; mi += (k === 0 ? 1 : 7)) {
      var fin9 = await jouerMission(p, mi, { erreurs: k === 0, nom: ou, dossier: dossier, prefixe: '1180x820-4ans-sans-voix', captures: k === 0 && mi === 0 ? 'tout' : '' });
      if (!fin9) { souci(ou + ' : mission ' + (mi + 1) + ' injouable à 4 ans'); break; }
      await toucher(p, '#versCarte', ou); await p.waitForTimeout(200);
    }
    if (k < 2) { var rd = await p.evaluate(function () { var b = document.getElementById('redire'); return !b.hidden && b.getClientRects().length > 0; }); if (rd) console.log('  ' + ou + ' : (note) le bouton « réécouter » reste affiché'); }
    await fermer(p, ou);
  }

  /* 10. le paquet de cartes manque (../cartes/paquet.js ne répond pas) */
  ou = 'paquet.js manquant';
  p = await ouvrir(nav, { route: async function (pg) { await pg.route('**/cartes/paquet.js', function (r) { r.abort(); }); } });
  await versCarte(p, '7', ou);
  var r10 = await jouerMission(p, 0, { controle: true, nom: ou, dossier: dossier, prefixe: '1180x820-7ans-sans-paquet', captures: '' });
  if (!r10) souci(ou + ' : mission 1 injouable');
  else if (r10.paquet) souci(ou + ' : un paquet est annoncé alors que paquet.js manque');
  await capture(p, dossier, '1180x820-7ans-sans-paquet-bravo');
  await fermer(p, ou);
  ou = 'paquet.js en erreur 404';
  p = await ouvrir(nav, { route: async function (pg) { await pg.route('**/cartes/paquet.js', function (r) { r.fulfill({ status: 404, body: 'absent' }); }); } });
  await versCarte(p, '4', ou);
  if (!await jouerMission(p, 0, { controle: false, nom: ou })) souci(ou + ' : mission 1 injouable');
  await fermer(p, ou);

  /* 11. la police de Google bloquée (repli sur la police du système), et au contraire chargée si le réseau le permet */
  for (k = 0; k < 2; k++) {
    ou = k ? 'police Baloo 2 chargée' : 'police bloquée';
    p = await ouvrir(nav, { stockage: { 'sante-progres': TOUT_OUVERT }, route: k ? null : async function (pg) { await pg.route(/fonts\.(googleapis|gstatic)\.com/, function (r) { r.abort(); }); } });
    await p.waitForTimeout(100);
    if (k) await p.waitForFunction(function () { return Array.prototype.some.call(document.fonts, function (f) { return /Baloo/.test(f.family) && f.status === 'loaded'; }); }, null, { timeout: 12000 }).catch(function () { });
    var police = await p.evaluate(function () { return document.fonts.check('800 20px "Baloo 2"') && Array.prototype.some.call(document.fonts, function (f) { return /Baloo/.test(f.family) && f.status === 'loaded'; }); });
    if (k && !police) { console.log('  (note) la police Baloo 2 ne se charge pas ici (réseau) : seule la police de repli est vérifiée'); await fermer(p, ou); break; }
    if (!k && police) souci(ou + ' : la police est chargée malgré le blocage');
    await controler(p, ou + ' accueil'); await capture(p, dossier, '1180x820-' + (k ? 'baloo' : 'repli') + '-accueil');
    await versCarte(p, '7', ou); await p.waitForTimeout(200); await controler(p, ou + ' carte');
    for (mi = 0; mi < 8; mi++) { if (!await jouerMission(p, mi, { erreurs: true, nom: ou, dossier: dossier, prefixe: '1180x820-7ans-' + (k ? 'baloo' : 'repli'), captures: mi === 4 ? 'tout' : '' })) break; await toucher(p, '#versCarte', ou); await p.waitForTimeout(200); }
    await fermer(p, ou);
  }

  /* 12. rien ne s'anime quand personne ne joue ; les exercices changent d'une partie à l'autre */
  ou = 'repos';
  p = await ouvrir(nav, {});
  await p.waitForTimeout(10500);
  q = await p.evaluate(function () { return document.getAnimations().filter(function (x) { return x.playState === 'running'; }).length; });
  if (q) souci(ou + ' : ' + q + ' animation(s) tournent encore après 10 s sans toucher');
  await fermer(p, ou);
  ou = 'variété';
  var vues = { ordre: {}, choixOrdre: {}, choixContenu: {}, tri: {} };
  for (k = 0; k < 6; k++) {
    p = await ouvrir(nav, { stockage: { 'sante-progres': TOUT_OUVERT } });
    await versCarte(p, '4', ou); await toucher(p, '.mission[data-k="3"]', ou); await p.waitForTimeout(250);   // choix, tri, ordre, choix
    for (var s = 0; s < 3; s++) {
      e = await lire(p); m = (await donnees(p, 3, e.manche)).manche;
      var sig = await p.evaluate(function () { return Array.prototype.map.call(document.querySelectorAll('#scene .carte .mot, #scene .fiche .mot'), function (x) { return x.textContent; }).join(' | '); });
      if (m.t === 'choix') { vues.choixOrdre[sig] = 1; vues.choixContenu[sig.split(' | ').sort().join(' | ')] = 1; } else if (m.t === 'ordre') vues.ordre[sig] = 1; else vues.tri[sig] = 1;
      await jouerManche(p, m, ou); await attendre(p, function (x) { return x.continuer; }, 3000, 'manche non terminée', ou); await toucher(p, '#continuer', ou); await p.waitForTimeout(200);
    }
    await fermer(p, ou);
  }
  console.log('  variété sur 6 parties (4 ans, mission 4) : ' + Object.keys(vues.choixOrdre).length + ' dispositions et ' + Object.keys(vues.choixContenu).length + ' contenus pour le premier choix, ' + Object.keys(vues.tri).length + ' premières cartes à trier, ' + Object.keys(vues.ordre).length + ' mélanges pour l’ordre');
  if (Object.keys(vues.choixOrdre).length < 2) souci(ou + ' : le choix est toujours présenté pareil');
  if (Object.keys(vues.ordre).length < 2) souci(ou + ' : les cartes à ordonner sont toujours mélangées pareil');
  if (Object.keys(vues.tri).length < 2) souci(ou + ' : le tri commence toujours par la même carte');
}

/* ───────────── taper au hasard : combien d'étoiles gagne-t-on sans réfléchir ? ───────────── */
// Un enfant qui tape la première réponse venue : on compte, pour chaque manche à choix, la chance de la réussir du premier coup.
async function hasard(nav) {
  var p = await ouvrir(nav, {});
  var r = await p.evaluate(function () {
    var o = [];
    ['4', '7', '9'].forEach(function (age) { window.Missions.M[age].forEach(function (M, mi) { M.manches.forEach(function (m, i) { if (m.t === 'choix') o.push({ ou: age + ' ans mission ' + (mi + 1) + ' étape ' + (i + 1), n: m.options.length, montre: m.montre || 0 }); }); }); });
    return o;
  });
  // on compte ce qui est réellement affiché, sur la première manche à choix des 4 ans
  await fermer(p, 'hasard');
  r.forEach(function (x) { if (x.n < 3) souci(x.ou + ' : seulement ' + x.n + ' réponses, une chance sur ' + x.n + ' de réussir au hasard'); });
  return r.length;
}

async function principal() {
  var chromium = require('playwright').chromium;
  var args = process.argv.slice(2), dossier = args.filter(function (a) { return a.indexOf('--') !== 0; })[0] || '';
  var vite = args.indexOf('--vite') >= 0, t0 = Date.now();
  if (dossier) fs.mkdirSync(dossier, { recursive: true });
  var nav = await chromium.launch();
  try {
    if (args.indexOf('--sans-parcours') < 0) {
      console.log('Parcours complets (toutes les manches, une erreur volontaire par manche) :');
      var tailles = vite ? TAILLES.slice(0, 1) : TAILLES, une = args.filter(function (a) { return a.indexOf('--taille=') === 0; })[0];
      if (une) tailles = TAILLES.filter(function (x) { return x.w + 'x' + x.h === une.slice(9); });
      var serie = (args.filter(function (a) { return a.indexOf('--serie=') === 0; })[0] || '').slice(8), series = serie ? [serie] : ['4', '7', '9'];   // --serie=9 : seulement cette série
      for (var t = 0; t < tailles.length; t++) for (var a = 0; a < series.length; a++) await parcours(nav, tailles[t], series[a], { dossier: dossier, captures: dossier ? (t === 0 || tailles[t].w === 390 ? 'tout' : 'types') : '' });
    }
    if (args.indexOf('--sans-epreuves') < 0) {
      console.log('Épreuves :');
      var n = await hasard(nav);
      console.log('  ' + n + ' manches à choix comptées');
      await epreuves(nav, dossier);
    }
  } catch (e) { souci('le script s’est arrêté : ' + (e && e.stack || e)); }
  await nav.close();
  if (reprises) console.log('(' + reprises + ' toucher(s) repris : Chromium n’avait produit aucun clic, machine chargée)');
  console.log(soucis.length ? '\n' + soucis.length + ' ANOMALIE(S) en ' + Math.round((Date.now() - t0) / 1000) + ' s' : '\nTout est bon (' + Math.round((Date.now() - t0) / 1000) + ' s).');
  process.exit(soucis.length ? 1 : 0);
}

module.exports = { ouvrir: ouvrir, fermer: fermer, lire: lire, toucher: toucher, doigt: doigt, cdp: cdp, controler: controler, donnees: donnees, plan: plan, frotter: frotter, jouerManche: jouerManche, jouerMission: jouerMission, attendre: attendre, versCarte: versCarte, pause: pause, soucis: soucis, URL_JEU: URL_JEU, TOUT_OUVERT: TOUT_OUVERT };
if (require.main === module) principal();
