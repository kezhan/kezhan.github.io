// Une erreur volontaire dans chaque mission : une explication doit venir, et la mission doit rester jouable.   node outils/erreurs.mjs [4:2 7:3 ...]
import { contexte, base, fin } from './navigateur.mjs';
const dodo = ms => new Promise(r => setTimeout(r, ms)); let rates = 0;
// jusque : suivre d'abord l'aide jusqu'à ce message ; tenir : boutons à garder ; choix / tape : ce qu'on touche à tort ; attendu : l'explication
const E = {
  '4:1': {tape: () => { const j = __jeu.guide().toucheObjet; return __jeu.mission().point(j === 'camion' ? 'pelleteuse' : 'camion'); }, attendu: /^Ça, c’est le camion-benne\./},
  '4:2': {tenir: ['action'], attendu: /godet est vide/}, '4:3': {tenir: ['action', 'x+'], attendu: /c’est la droite/}, '4:4': {tenir: ['x-'], attendu: /Reviens entre les cônes/}, '4:5': {tenir: ['action'], attendu: /tombe à côté/},
  '4:6': {jusque: /Accroché/, tenir: ['x-'], attendu: /cogne|Pas ici/}, '4:7': {tape: () => { const m = __jeu.mission(); return m.point(m.pieces.find(p => p.n !== m.attendu).n); }, attendu: /./}, '4:8': {jusque: /Accroché/, tenir: ['x-'], attendu: /cogne|Pas ici/}, '4:9': {choix: 1, attendu: /./},
  '7:1': {tape: () => { const M = __jeu.M, g = __jeu.guide().toucheSol, s = g.x > 0 ? -3 : 3; return M.ecran(new M.T.Vector3(g.x + s * 2, 0, g.z)); }, attendu: /Pas ici\. Compte les carreaux/},
  '7:2': {pips: 1, tenir: ['y-'], attendu: /Remonte-le tout en haut/}, '7:3': {tenir: ['action'], attendu: /Trop dur/}, '7:4': {tenir: ['action'], attendu: /Trop dur/}, '7:5': {tenir: ['action'], attendu: /frotte trop/}, '7:6': {tenir: ['action'], attendu: /Pas encore/},
  '7:7': {pips: 1, tenir: ['action'], avant: '1', attendu: /ouvrier qui décolle/}, '7:8': {tenir: ['action'], attendu: /bascule en avant/}, '7:9': {jusque: /Accroché/, tenir: ['x-'], attendu: /cogner|Pas ici/}
};
async function essai(nom) {
  const q = E[nom], [a, m] = nom.split(':'), c = await contexte(1180, 820), p = await c.newPage(), cdp = await c.newCDPSession(p), err = []; let vu = '', cles = '';
  p.on('console', x => { if (x.type() === 'error') err.push(x.text()); }); p.on('pageerror', e => err.push(e.message));
  const aide = () => p.evaluate(() => __jeu.etat().aide), T = (type, pts) => cdp.send('Input.dispatchTouchEvent', {type, touchPoints: pts});
  const centre = s => p.evaluate(s => { const b = document.querySelector(s); if (!b) return null; const r = b.getBoundingClientRect(); return {x: r.x + r.width / 2, y: r.y + r.height / 2}; }, s);
  const tenir = async L => { const k = L.join(); if (k === cles) return; if (cles) await T('touchEnd', []); cles = k; if (L.length) await T('touchStart', (await Promise.all(L.map(n => centre(`[data-cmd="${n}"]`)))).map((b, id) => b && Object.assign({id}, b)).filter(Boolean)); };
  const taper = async b => { await tenir([]); await T('touchStart', [b]); await dodo(60); await T('touchEnd', []); };
  try {
    await p.goto(base + `?tout&q=mini&age=${a}&m=${m}`); await p.waitForFunction('window.__jeu && __jeu.etat().ecran === "jeu"', null, {timeout: 60000}); await dodo(600);
    if (q.jusque || q.pips) { await p.evaluate(v => __jeu.vite(v), q.jusque ? 2 : 4); const t = Date.now(); while (Date.now() - t < 40000) { const s = await p.evaluate(() => ({g: __jeu.guide() && JSON.parse(JSON.stringify(__jeu.guide())), n: document.querySelectorAll('#compteur .plein').length})); if (q.jusque ? q.jusque.test(await aide()) : s.n >= q.pips && s.g) break; if (s.g && s.g.choix !== undefined) await taper(await centre(`[data-choix="${s.g.choix}"]`)); else await tenir([].concat(s.g && s.g.cmd || [])); await dodo(40); } await tenir([]); }
    await p.evaluate(() => { __jeu.vite(3); });
    const t = Date.now(); if (q.tape) await taper(await p.evaluate(q.tape)); if (q.avant) { await taper(await centre(`[data-choix="${q.avant}"]`)); await dodo(200); }
    if (q.choix) await taper(await p.evaluate(() => { const g = __jeu.guide(), b = [...document.querySelectorAll('[data-choix]')].find(b => b.dataset.choix !== String(g.choix)), r = b.getBoundingClientRect(); return {x: r.x + r.width / 2, y: r.y + r.height / 2}; }));
    const avant = q.jusque ? await aide() : ''; if (q.tenir) await tenir(q.tenir); while (Date.now() - t < 25000) { vu = await aide(); if (vu && vu !== avant && q.attendu.test(vu)) break; await dodo(80); }
    await tenir([]); await dodo(700); const s = await p.evaluate(() => __jeu.etat()); if (!(vu && vu !== avant && q.attendu.test(vu)) || s.ecran !== 'jeu' || err.length) { rates++; console.log('RATÉ ', nom, vu, err.join()); } else console.log('bon  ', nom, vu);
  } catch (e) { rates++; console.log('RATÉ ', nom, e.message.split('\n')[0]); } await c.close();
}
const L = process.argv[2] ? process.argv.slice(2) : Object.keys(E); await Promise.all([0, 1, 2, 3].map(async () => { while (L.length) await essai(L.shift()); })); console.log(rates ? rates + ' raté(s)' : 'tout est bon'); await fin(); process.exit(rates ? 1 : 0);
