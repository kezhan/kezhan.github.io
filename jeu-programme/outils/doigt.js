#!/usr/bin/env node
/* node jeu-programme/outils/doigt.js [--part=1/3] [--classe=fr-cm2-maths] : le doigt tombe-t-il au bon endroit, à toutes les tailles ?
 * La même question (même hasard) est posée sur un téléphone, puis sur quatre tablettes. On fait le même geste, aux mêmes endroits du dessin :
 *   - tirer dans une figure (règle, rapporteur, équerre, roue, curseur, aiguilles, courbe) : la figure obtenue doit être la même que sur le téléphone ;
 *   - glisser une étiquette vers sa place : elle s'y pose ;
 *   - toucher le milieu de chaque cible d'un dessin, de chaque case et de chaque carte : c'est bien elle qui reçoit le doigt. */
'use strict';
const fs = require('fs'), path = require('path'), TOUS = require('../../outils-jeux/tous.js'), opt = (n, d) => { const a = process.argv.find(x => x.startsWith('--' + n + '=')); return a ? a.slice(n.length + 3) : d; };
const TAILLES = [[390, 844], [1024, 768], [1180, 820], [1366, 1024], [768, 1024]], [PART, SUR] = opt('part', '1/1').split('/').map(Number), SEULE = opt('classe', ''), t0 = Date.now();
let gestes = 0, cibles = 0; const ko = [], types = {};
const HASARD = () => { window.graine = s => { let h = 2166136261; for (const c of s) h = Math.imul(h ^ c.charCodeAt(0), 16777619); Math.random = () => { h = h + 0x6D2B79F5 | 0; let t = Math.imul(h ^ h >>> 15, 1 | h); t = t + Math.imul(t ^ t >>> 7, 61 | t) ^ t; return ((t ^ t >>> 14) >>> 0) / 4294967296; }; }; };
// toute une ligne d'un coup : trois questions, et pour chacune son geste et les cibles que le doigt n'atteint pas
const ligne = (p, cle) => p.evaluate(cle => [0, 2, 4].map(k => {
  graine(cle + k); Cahier.commencer(cle); graine(cle + k); Cahier.passer(k); const m = [], S = document.querySelector('#scene');
  const E = [...S.querySelectorAll('g.cible, .choix button, .touches button, [data-g], [data-depot], .outils button')].filter(e => e.getClientRects().length && getComputedStyle(e).visibility !== 'hidden' && !e.disabled);
  E.forEach(e => { const f = e.querySelector('.fond') || e, b = f.getBoundingClientRect(), x = document.elementFromPoint(b.left + b.width / 2, b.top + b.height / 2); if (!(x && (e === x || e.contains(x) || x.contains(e) && x.matches('[data-depot]')))) m.push((e.getAttribute('aria-label') || e.textContent).slice(0, 30)); });
  return { k, type: Cahier.question().type, n: E.length, m, tire: [...S.querySelectorAll('.tout, .reglet, .vue svg')].some(e => getComputedStyle(e).cursor === 'grab' && e.getClientRects().length), glisse: !!S.querySelector('[data-g]') && !!S.querySelector('[data-depot]') };
}), cle);
const poser = (p, cle, k) => p.evaluate(([cle, k]) => { graine(cle + k); Cahier.commencer(cle); graine(cle + k); Cahier.passer(k); return Cahier.question().type; }, [cle, k]);
// ce que l'enfant voit dans la réponse, sans les identifiants tirés au hasard
const vu = p => p.evaluate(() => [...document.querySelectorAll('#scene svg')].map(s => s.innerHTML).join('|').replace(/(id="|url\(#|href="#)[^")]*/g, '') + document.querySelector('#scene').textContent + [...document.querySelectorAll('#scene [data-depot]')].map(e => e.dataset.depot + ':' + (e.dataset.g || '') + '/' + e.querySelectorAll('button').length));
// une figure qui se tire : son curseur est une main ; o : les deux points du dessin, en parts de sa toile
const figure = (p, o) => p.evaluate(o => { const b = [...document.querySelectorAll('#scene .tout, #scene .reglet, #scene .vue svg')].find(e => getComputedStyle(e).cursor === 'grab' && e.getClientRects().length); if (!b) return null; const s = b.closest('svg') || b.querySelector('svg'), v = s.viewBox.baseVal, m = s.getScreenCTM(); return o.map(q => { const r = new DOMPoint(v.x + q[0] * v.width, v.y + q[1] * v.height).matrixTransform(m); return [r.x, r.y]; }); }, o);
const tirer = async (p, a, b) => { await p.mouse.move(a[0], a[1]); await p.mouse.down(); for (let i = 1; i <= 6; i++) await p.mouse.move(a[0] + (b[0] - a[0]) * i / 6, a[1] + (b[1] - a[1]) * i / 6); await p.mouse.up(); };
const GESTES = [[[0.5, 0.5], [0.72, 0.36]], [[0.3, 0.6], [0.14, 0.3]]];

(async () => {
  const s = await TOUS.serveur(), base = 'http://127.0.0.1:' + s.address().port, nav = await require('playwright').chromium.launch();
  const classes = fs.readdirSync(path.join(__dirname, '../programmes')).map(f => f.replace(/\.js$/, '')).filter(c => !SEULE || c === SEULE).filter((c, i) => i % SUR === PART - 1), file = [...classes];
  const classe = async c => {
    const P = []; for (const t of TAILLES) { const p = await nav.newPage({ viewport: { width: t[0], height: t[1] }, reducedMotion: 'reduce' }); p.on('pageerror', e => ko.push(c + ' : ' + e.message)); await p.addInitScript(HASARD); await p.goto(base + '/jeu-programme/?presse&classe=' + c); await p.waitForFunction(() => window.Cahier); p.nom = t.join('x'); P.push(p); }
    const L = await P[0].evaluate(() => Cahier.lignes().map(l => l.cle)), fait = {};
    for (const cle of L) { const R = await Promise.all(P.map(p => ligne(p, cle)));
      R.slice(1).forEach((r, j) => r.forEach(({ k, n, m }) => { cibles += n; if (m.length) ko.push(cle + ' ' + k + ' à ' + P[j + 1].nom + ' : le doigt n’atteint pas « ' + m[0] + ' »' + (m.length > 1 ? ' et ' + (m.length - 1) + ' autres' : '')); }));
      for (const { k, type, tire, glisse } of R[0]) { if (!tire && !glisse || (fait[type] = (fait[type] || 0) + 1) > 3) continue;
      const res = await Promise.all(P.map(async p => { const o = []; for (const g of tire ? GESTES : [0]) { await poser(p, cle, k); await p.waitForFunction(() => Cahier.etat().pret); const avant = await vu(p); if (tire) await tirer(p, ...await figure(p, g)); else { const q = await p.evaluate(() => { const m = e => { const b = e.getBoundingClientRect(); return [b.left + b.width / 2, b.top + b.height / 2]; }, D = [...document.querySelectorAll('#scene [data-depot]')].filter(e => !e.hasAttribute('data-g') && e.dataset.depot !== 'r'); return [m(document.querySelector('#scene [data-g]')), m(D[D.length - 1])]; }); await tirer(p, ...q); } const apres = await vu(p); o.push([apres, apres !== avant]); } return o; }));
      res[0].forEach((r, i) => { gestes++; types[type] = (types[type] || 0) + (r[1] ? 1 : 0); res.slice(1).forEach((x, j) => { if (x[i][0] !== r[0]) ko.push(cle + ' ' + k + ' (' + type + ') à ' + P[j + 1].nom + ' : le geste ' + (i + 1) + ' ne donne pas la même figure que sur le téléphone'); }); }); }
    }
    await Promise.all(P.map(p => p.close()));
  };
  await Promise.all([0, 1].map(async () => { let c; while ((c = file.shift())) await classe(c).catch(e => ko.push(c + ' : ' + e.message.slice(0, 200))); })); await nav.close(); s.close();
  const muets = Object.keys(types).filter(t => !types[t]); if (muets.length) ko.push('aucun geste n’a rien changé pour : ' + muets.join(', '));
  console.log(gestes + ' gestes (' + Object.keys(types).join(', ') + '), ' + cibles + ' cibles, ' + Math.round((Date.now() - t0) / 1000) + ' s'); if (ko.length) { console.log(ko.length + ' échec(s) :\n  ' + ko.slice(0, 40).join('\n  ')); process.exit(1); } console.log('Tout est bon.');
})();
