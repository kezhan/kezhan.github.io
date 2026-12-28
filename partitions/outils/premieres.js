#!/usr/bin/env node
// « Premières notes » remplit sa feuille (disposer(), niveaux.js) : node partitions/outils/premieres.js [chanson …] [--taille=390x844] [--captures=DOSSIER]
// Pour chaque chanson, aux quatre tailles, au repos : rien ne sort ni ne défile ; les notes se lisent dans l'ordre, de gauche à droite puis ligne à ligne ; chaque
// tête est à la même hauteur sur sa portée que dans la gravure ; aucun mot n'en touche un autre, dans les six langues ; les notes sont plus grosses qu'avant.
//   --jeux --avant=DOSSIER : joue « Écouter », « À toi ! » et « En rythme » (les trois versions) ici et dans une autre copie du dépôt (git worktree), et compare tout ce qui
//   s'entend, s'allume et se dit. L'oreille est remplacée : le robot « joue » la bonne note au bon moment, une fausse note et une note passée.   [--niveaux=0,2,9]
'use strict';
const http = require('http'), fs = require('fs'), path = require('path'), { chromium } = require('playwright'), R = path.join(__dirname, '../..'), A = process.argv.slice(2);
const opt = (n, d) => (A.find(a => a.startsWith('--' + n + '=')) || '=' + (d || '')).split('=')[1], P = path.join(R, 'partitions'), CAP = opt('captures'), AVANT = opt('avant');
const T = { '.html': 'text/html', '.js': 'text/javascript', '.css': 'text/css' };
const servir = racine => new Promise(ok => { const s = http.createServer((q, r) => { const f = path.join(racine, decodeURIComponent(q.url.split('?')[0])); fs.readFile(f, (e, b) => { r.writeHead(e ? 404 : 200, { 'content-type': T[path.extname(f)] || 'application/octet-stream' }); r.end(e ? '' : b); }); }); s.listen(0, () => ok(s)); });
const toutes = fs.readdirSync(P).filter(f => /\.html$/.test(f) && f !== 'index.html').map(f => f.slice(0, -5)), voulues = A.filter(a => !a.startsWith('--'));
const TAILLES = (opt('taille') || '1024x768,768x1024,390x844,844x390').split(',').map(t => t.split('x').map(Number));
let ko = 0; const mal = t => { ko++; console.log('✗ ' + t); }, signaler = mal;

/* ---------- la mise en page ---------- */
function regarder() {
  const r = [], v = s => [].slice.call(document.querySelectorAll(s)), C = window.CHANSON, f = document.querySelector('.feuille'), svg = document.querySelector('.page[data-niveau="0"] svg'), fb = f.getBoundingClientRect(), sb = svg.getBoundingClientRect();
  const pas = svg.getScreenCTM().a, lignes = v('.page[data-niveau="0"] .lignes > g').map(g => { const l = g.querySelectorAll('line')[2].getBoundingClientRect(); return { y: l.top + l.height / 2, g: l.left, d: l.right }; });
  if (!lignes.length) return { r: ['la page n’est pas recoupée'] };
  if (document.documentElement.scrollWidth > innerWidth + 1) r.push('la page déborde en largeur');
  if (sb.bottom > innerHeight + 1 || f.scrollHeight > f.clientHeight + 2 && getComputedStyle(f).overflowY === 'auto') r.push('la partition défile : ' + Math.round(sb.bottom) + ' / ' + innerHeight);
  const piano = document.querySelector('.piano').getBoundingClientRect(); if (piano.bottom > innerHeight + 1 || piano.top < sb.bottom - 1) r.push('le piano est hors de la page, ou sur la partition');
  const h = v('.piano .blanche').map(b => b.getBoundingClientRect()); if (h.some(b => b.width < 35 || b.height < 60)) r.push('touches trop étroites : ' + Math.round(h[0].width));
  const vues = C.notes[0].map((n, j) => { const e = document.querySelector('.tete[data-c="0"][data-n="' + j + '"]'), b = e.getBoundingClientRect(), y = b.top + b.height / 2; let k = 0; lignes.forEach((l, i) => { if (Math.abs(l.y - y) < Math.abs(lignes[k].y - y)) k = i; }); return { x: b.left + b.width / 2, y, k, h: n[2], larg: b.width }; });
  vues.forEach((a, j) => { const b = vues[j + 1]; if (b && !(b.k > a.k || b.k === a.k && b.x > a.x + a.larg)) r.push('note ' + (j + 1) + ' : l’ordre est perdu'); if (a.x < lignes[a.k].g || a.x > lignes[a.k].d) r.push('note ' + j + ' hors de sa portée'); });
  // la hauteur sur la portée va avec la note : do du milieu à trois interlignes sous la ligne du milieu (clé de sol)
  const D = [0, 0, 1, 2, 2, 3, 3, 4, 5, 5, 6, 6]; vues.forEach((a, j) => { const cran = (Math.floor(a.h / 12) - 5) * 7 + D[a.h % 12], y = 3 - cran / 2, vu = (a.y - lignes[a.k].y) / pas; if (Math.abs(vu - y) > 0.56) r.push('note ' + (j + 1) + ' (' + a.h + ') dessinée à ' + vu.toFixed(2) + ', attendue à ' + y); });
  document.documentElement.dataset.vue = 1;
  C.langues.forEach(l => {
    document.querySelector('.langues button[data-langue="' + l + '"]').click();
    const mots = v('.page[data-niveau="0"] .par[lang="' + l + '"], .page[data-niveau="0"] .nom').map(e => ({ t: e.textContent, c: e.classList.contains('nom'), b: e.getBoundingClientRect() })).filter(m => m.b.width);
    mots.forEach((m, i) => { if (m.b.left < fb.left || m.b.right > fb.right || m.b.bottom > sb.bottom + 1) r.push(l + ' : « ' + m.t + ' » sort de la feuille'); mots.forEach((n, j) => { if (j > i && m.c === n.c && m.b.right > n.b.left + 0.12 * pas && n.b.right > m.b.left + 0.12 * pas && m.b.bottom - 0.5 * pas > n.b.top + 0.5 * pas && n.b.bottom - 0.5 * pas > m.b.top + 0.5 * pas) r.push(l + ' : « ' + m.t + ' » touche « ' + n.t + ' » (' + (Math.min(m.b.right - n.b.left, n.b.right - m.b.left) / pas).toFixed(2) + ')'); }); });
  });
  const larg = svg.getBoundingClientRect().width; return { r, pas, avant: larg / 97.5, lignes: lignes.length, plein: (lignes.length * 15.5 * pas) / sb.height };
}
async function pages(nav) {
  const s = await servir(R), file = []; (voulues.length ? voulues : toutes).forEach(c => TAILLES.forEach(t => file.push([c, t]))); const grand = {}, creux = [];
  const un = async () => { for (let x; (x = file.shift());) {
    const [c, [w, h]] = x, ctx = await nav.newContext({ viewport: { width: w, height: h } }), p = await ctx.newPage(), ou = c + ' ' + w + 'x' + h;
    await ctx.route(/fonts\.(googleapis|gstatic)/, r => r.abort()); p.on('pageerror', e => mal(ou + ' : ' + e.message));
    await p.goto('http://localhost:' + s.address().port + '/partitions/' + c + '.html#n1'); await p.waitForTimeout(150);
    if (CAP) { fs.mkdirSync(CAP, { recursive: true }); await p.screenshot({ path: path.join(CAP, w + 'x' + h + '-' + c + '.png') }); }
    const v = await p.evaluate(regarder); v.r.forEach(t => mal(ou + ' : ' + t));
    if (v.pas) { (grand[w + 'x' + h] = grand[w + 'x' + h] || []).push(v.pas / v.avant); if (v.plein < 0.6) creux.push(ou + ' ' + v.plein.toFixed(2)); if (v.pas < v.avant * 1.05) mal(ou + ' : notes à peine plus grosses, × ' + (v.pas / v.avant).toFixed(2)); }
    await ctx.close();
  } };
  await Promise.all([un(), un(), un(), un()]); s.close();
  Object.keys(grand).forEach(t => { const l = grand[t].sort((a, b) => a - b); console.log(t + ' : ' + l.length + ' chansons, notes × ' + l[0].toFixed(2) + ' à × ' + l[l.length - 1].toFixed(2) + ', le plus souvent × ' + l[l.length >> 1].toFixed(2)); });
  if (creux.length) console.log('les moins remplies : ' + creux.slice(0, 8).join(' ; '));
}

/* ---------- les jeux, ici et avant ---------- */
function guetter() {
  window.TRACE = []; const note = (...x) => window.TRACE.push(x.join(' '));
  let sc; Object.defineProperty(window, 'Scene', { configurable: true, get: () => sc, set: v => { sc = v; const son = v.son; v.son = function (c, o, n, t) { this.t0 = this.t0 === undefined || n[0] === 0 ? t : this.t0; note('son', n.join(','), (t - this.t0).toFixed(3)); return son.apply(this, arguments); }; } });
  let or; Object.defineProperty(window, 'Oreille', { configurable: true, get: () => or, set: () => { or = function (q) { window.OR = this; this.q = q; this.ouvrir = () => Promise.resolve(); this.fermer = () => note('oreille fermée'); this.attendre = (m, d) => note('attend', m, d); }; } });
  document.addEventListener('DOMContentLoaded', () => {
    new MutationObserver(l => l.forEach(m => { const e = m.target; if (e.dataset && e.dataset.n !== undefined && e.getAttribute('class') !== m.oldValue) note(performance.now().toFixed(0), e.dataset.c + '-' + e.dataset.n, e.getAttribute('class')); })).observe(document.querySelector('.feuille'), { subtree: true, attributes: true, attributeOldValue: true, attributeFilter: ['class'] });
  });
}
async function partie(nav, port, c, niv, ver, quoi, t) {
  const ctx = await nav.newContext({ viewport: { width: t[0], height: t[1] } }), p = await ctx.newPage(), err = []; await ctx.route(/fonts\.(googleapis|gstatic)/, r => r.abort()); p.on('pageerror', e => err.push(e.message));
  await p.clock.install({ time: 1e9 }); await p.addInitScript(guetter);
  await p.goto('http://localhost:' + port + '/partitions/' + c + '.html?rythme=' + ver + '#n' + (niv + 1)); await p.clock.pauseAt(1e9 + 20000); await p.clock.runFor(300);   // l'horloge ne tourne plus que quand on le dit : deux parties sont pareilles
  await p.evaluate(() => { window.TRACE.length = 0; }); const dit = [], fautes = [], balles = [];
  const T0 = await p.evaluate(() => performance.now());
  if (quoi === 'ecouter') { await p.evaluate(() => document.querySelector('.ecouter').click()); const fin = await p.evaluate(n => Math.max.apply(null, CHANSON.notes[n].map(x => x[0] + x[1])) + 2, niv); await p.clock.runFor(Math.ceil(fin * 1000)); dit.push(await p.evaluate(() => document.querySelector('.ecouter .mot').textContent + ' ' + document.body.classList.contains('plein'))); }
  else {
    await p.evaluate(q => document.querySelector(q).click(), quoi === 'atoi' ? '.a_toi' : '.en_rythme'); await p.clock.runFor(100);
    const temps = await p.evaluate(n => CHANSON.notes[n].map(x => x[0]).filter((x, i, l) => l.indexOf(x) === i).sort((a, b) => a - b), niv);
    if (quoi === 'rythme') for (let k = 0; k < 400 && !(await p.evaluate(() => window.TRACE.some(x => /^attend/.test(x)))); k++) await p.clock.runFor(50);
    if (quoi === 'rythme') await p.clock.runFor(90);   // l'enfant joue juste après le temps
    for (let k = 0; k < temps.length; k++) {
      if (k) await p.clock.runFor(quoi === 'atoi' ? 60 : Math.round((temps[k] - temps[k - 1]) * 1000));
      if (quoi === 'rythme' && ver !== 'base') {   // la boule est bien au-dessus de la note à jouer
        const b = await p.evaluate(() => { const b = document.querySelector('.balle').getBoundingClientRect(), t = document.querySelector('.page:not([hidden]) .tete.active, .page:not([hidden]) .tete.prete'); if (!t) return null; const u = t.getBoundingClientRect(); return [Math.abs(b.left + b.width / 2 - u.left - u.width / 2), u.top + u.height / 2 - b.top - b.height / 2]; });
        if (niv && b) balles.push(b.map(Math.round)); else if (b && (b[0] > 14 || b[1] < (ver === 'b' ? 2 : -14) || b[1] > (ver === 'b' ? 150 : 45))) fautes.push('note ' + (k + 1) + ' : la boule est à ' + b.map(Math.round));
      }
      if (k === 2) { await p.evaluate(() => OR.q.autre(61)); dit.push(await p.evaluate(() => document.querySelector('.entendu').textContent)); }
      if (k === 4) await p.evaluate(() => document.querySelector('.passer').click()); else await p.evaluate(() => OR.q.juste());
      dit.push(await p.evaluate(() => document.querySelector('.consigne').textContent + ' | ' + document.querySelector('.entendu').textContent));
    }
    await p.clock.runFor(5000); dit.push(await p.evaluate(() => { const b = document.querySelector('.bravo'); return b.hidden ? 'pas de bravo' : b.textContent; }));
    await p.evaluate(() => { const b = document.querySelector('.bravo'); (b.querySelector('.fermer') || b).click(); }); await p.clock.runFor(200); dit.push(await p.evaluate(() => document.body.className));
  }
  const tr = await p.evaluate(() => window.TRACE); await ctx.close();
  return { tr: tr.map(x => x.replace(/^(\d+) (?=\d+-)/, (_, a) => Math.round((a - T0) / 40) + ' ')), dit, err, fautes, balles };
}
async function jeux(nav) {
  if (!AVANT) { console.log('--avant=DOSSIER : une copie du dépôt d’avant'); process.exit(1); }
  const s = await servir(R), v = await servir(AVANT), niv = (opt('niveaux') || '0,1,2,3,4,5,6,7,8,9').split(',').map(Number), file = []; let n = 0, sons = 0;
  (voulues.length ? voulues : ['frere_jacques', 'berceuse_de_brahms', 'ah_les_crocodiles']).forEach(c => niv.forEach(k => { file.push([c, k, 'b', 'ecouter']); file.push([c, k, 'b', 'atoi']); ['b', 'a', 'base'].forEach(r => { if (r === 'b' || k < 2) file.push([c, k, r, 'rythme']); }); }));
  const un = async () => { for (let x; (x = file.shift());) {
    const [c, k, r, q] = x, t = [[1024, 768], [390, 844]][n++ % 2], ou = c + ' niveau ' + (k + 1) + ' ' + q + ' ' + r + ' ' + t.join('x');
    for (let essai = 0; essai < 2; essai++) { const maux = [], mal = t => maux.push(t); try {   // une image en retard sur une machine chargée fausse une mesure : un écart est rejoué une fois, et compte s'il revient
      const [a, b] = [await partie(nav, v.address().port, c, k, r, q, t), await partie(nav, s.address().port, c, k, r, q, t)]; b.err.concat(b.fautes).forEach(e => mal(ou + ' : ' + e));
      if (JSON.stringify(a.dit) !== JSON.stringify(b.dit)) { const i = a.dit.findIndex((d, j) => d !== b.dit[j]); mal(ou + ' : dit « ' + b.dit[i] + ' » au lieu de « ' + a.dit[i] + ' »'); }
      const loin = a.balles.findIndex((z, i) => !b.balles[i] || Math.hypot(z[0] - b.balles[i][0], z[1] - b.balles[i][1]) > 6); if (loin >= 0) mal(ou + ' : balle ' + (loin + 1) + ' à ' + b.balles[loin] + ' de sa note, au lieu de ' + a.balles[loin]);
      // note par note : ce que chaque nom et chaque tête a montré, dans l'ordre et à quel moment ; et, à part, les sons et ce que l'oreille attend
      const classer = l => { const o = { sons: [] }; l.forEach(z => { const m = /^(\d+) (\d+-\d+) (nom|tete)(.*)/.exec(z); if (!m) return o.sons.push([0, z]); const c = m[2] + ' ' + m[3], f = o[c] = o[c] || [], d = f[f.length - 1]; if (!d || d[1] !== m[4]) f.push([+m[1], m[4]]); }); return o; };
      const oa = classer(a.tr), ob = classer(b.tr), mots = l => (l || []).map(z => z[1]).join(' > '); if (!essai) sons += b.tr.filter(z => /^son/.test(z)).length;
      const cles = Object.keys(oa).concat(Object.keys(ob).filter(z => !oa[z])), autre = cles.find(z => mots(oa[z]) !== mots(ob[z])), tard = Math.max(0, ...cles.map(z => autre ? 0 : Math.max(0, ...oa[z].map((e, i) => Math.abs(e[0] - ob[z][i][0])))));
      if (autre) mal(ou + ' : ' + autre + ' fait « ' + mots(ob[autre]) + ' » au lieu de « ' + mots(oa[autre]) + ' »');
      else if (tard > 2) mal(ou + ' : une note s’allume ' + tard * 40 + ' ms plus tôt ou plus tard');
      if (a.tr.length < 5) mal(ou + ' : rien ne s’est passé');
    } catch (e) { mal(ou + ' : ' + e.message.split('\n')[0]); }
    if (!maux.length) break; if (essai) maux.forEach(signaler); }
  } };
  await Promise.all([un(), un(), un(), un()]); s.close(); v.close(); console.log(n + ' parties jouées deux fois, ' + sons + ' notes entendues, comparées une à une.');
}
(async () => { const nav = await chromium.launch(); await (A.includes('--jeux') ? jeux : pages)(nav); await nav.close(); console.log(ko ? ko + ' défaut(s)' : 'Tout est bon.'); process.exit(ko ? 1 : 0); })();
