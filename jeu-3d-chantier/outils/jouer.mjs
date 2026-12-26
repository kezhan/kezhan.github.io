// Joue des missions jusqu'au bout avec de vrais doigts (événements tactiles), en suivant ce que l'aide montre à l'enfant.
//   node outils/jouer.mjs 1180x820 4:1 7:3 9:2 ...     (sans mission : toutes) ; CAPTURES=dossier pour garder des images
// Chaque quiz commence par une mauvaise réponse. Le jeu tourne en accéléré, image allégée (?q=mini).
import { contexte, base, fin } from './navigateur.mjs';
const [, , T = '1180x820', ...choix] = process.argv, [W, H] = T.split('x').map(Number), D = process.env.CAPTURES, VITE = +(process.env.VITE || 4);
const L = choix.length ? choix.map(s => s.split(':').map(Number)) : [4, 7, 9].flatMap(a => [1, 2, 3, 4, 5, 6, 7, 8, 9].map(m => [a, m]));
const attendre = ms => new Promise(r => setTimeout(r, ms)); let rates = 0; const avancement = s => s.pips;
async function jouer([a, m]) {
  const c = await contexte(W, H), p = await c.newPage(), cdp = await c.newCDPSession(p), err = [], nom = a + ':' + m, t0 = Date.now(); let etape = '', tEtape = t0, vus = new Set(), tenus = [], fini = false, dernier = '';
  p.on('console', q => { if (['error', 'warning'].includes(q.type()) && !/GPU stall|too many/.test(q.text())) err.push(q.text()); }); p.on('pageerror', e => err.push('ERREUR ' + e.message + ' ' + (e.stack || '').split('\n')[1]));
  const doigts = async pts => { const type = !pts.length && !tenus.length ? null : pts.length > tenus.length || pts.some((q, i) => !tenus[i] || tenus[i].b !== q.b) ? 'touchStart' : !pts.length ? 'touchEnd' : 'touchMove'; if (type === 'touchStart' && tenus.length) await cdp.send('Input.dispatchTouchEvent', {type: 'touchEnd', touchPoints: []}); if (type) await cdp.send('Input.dispatchTouchEvent', {type, touchPoints: pts.map((q, i) => ({x: q.x, y: q.y, id: i}))}); tenus = pts; };
  const taper = async q => { await doigts([]); await doigts([Object.assign({b: 'tape'}, q)]); await attendre(40); await doigts([]); };
  try {
    await p.goto(base + `?tout&q=mini&age=${a}&m=${m}`); await p.waitForFunction('window.__jeu && __jeu.etat().ecran === "jeu"', null, {timeout: 60000}); await p.evaluate(v => __jeu.vite(v), VITE);
    const LIMITE = +(process.env.LIMITE || 90) * 1000; let n = 0, tPhoto = 0;
    while (Date.now() - t0 < LIMITE) {
      const s = await p.evaluate(() => { const v = id => !document.getElementById(id).hidden, g = __jeu.guide(), r = el => { const b = el.getBoundingClientRect(); return {x: b.x + b.width / 2, y: b.y + b.height / 2, w: b.width, h: b.height}; }, M = __jeu.M, V = M.T.Vector3, o = {bravo: v('bravo'), quiz: v('quiz'), e: __jeu.etat(), pips: document.querySelectorAll('#compteur .plein').length, B: {}, g: g && JSON.parse(JSON.stringify(g))};
        document.querySelectorAll('#commandes [data-cmd], #commandes [data-choix]').forEach(b => { o.B[b.dataset.cmd || 'c:' + b.dataset.choix] = r(b); });
        if (g && g.toucheObjet) o.tape = __jeu.mission().point(g.toucheObjet); if (g && g.touchePiece) o.tape = __jeu.mission().point(g.touchePiece); if (g && g.toucheSol) o.tape = M.ecran(new V(g.toucheSol.x, M.sol.hauteur(g.toucheSol.x, g.toucheSol.z), g.toucheSol.z));
        if (o.tape) { const el = document.elementFromPoint(o.tape.x, o.tape.y); o.cache = !el || el.id !== 'toile'; } return o; });
      if (s.e.aide) vus.add(s.e.aide);
      if (s.quiz) { await doigts([]); await attendre(420); const faux = await p.$('#qChoix button:not([data-ok]):not([disabled])'); if (faux && n++ === 0) { await faux.click(); await attendre(120); if (!(await p.isVisible('#qAide'))) err.push('pas d’explication au quiz'); if (D) await p.screenshot({path: `${D}/${a}_${m}_quiz_${W}.png`}); } await p.click('#qChoix button[data-ok]'); await p.click('#qSuite'); continue; }
      if (s.bravo) { await doigts([]); fini = true; if (D) await p.screenshot({path: `${D}/${a}_${m}_bravo_${W}.png`}); break; }
      if (D && Date.now() - tPhoto > 2500) { tPhoto = Date.now(); await p.screenshot({path: `${D}/${a}_${m}_${String(Math.round((tPhoto - t0) / 1000)).padStart(2, '0')}_${W}.png`}); }
      for (const b in s.B) { const q = s.B[b]; if (Math.min(q.w, q.h) < 43.5) err.push('bouton trop petit ' + b + ' ' + q.w.toFixed(0) + 'x' + q.h.toFixed(0)); if (q.x - q.w / 2 < -1 || q.x + q.w / 2 > W + 1 || q.y + q.h / 2 > H + 1) err.push('bouton hors de l’écran ' + b); }
      const g = s.g; dernier = JSON.stringify(g) + ' ' + s.e.texte; const cle = s.e.texte + avancement(s); if (cle !== etape) { etape = cle; tEtape = Date.now(); } else if (Date.now() - tEtape > 25000) break;      // bloquée : inutile d'attendre plus
      if (!g) { await doigts([]); } else if (g.choix !== undefined) { const b = s.B['c:' + g.choix]; if (b) await taper(b); else err.push('choix absent ' + g.choix); await attendre(120); }
      else if (s.tape) { if (s.cache) err.push('cible cachée ' + JSON.stringify(g).slice(0, 80)); await taper(s.tape); await attendre(120); }
      else await doigts([].concat(g.cmd || []).filter(k => s.B[k]).map(k => Object.assign({b: k}, s.B[k])));
      await attendre(25);
    }
  } catch (e) { err.push('RATE ' + e.message.split('\n')[0]); }
  if (!fini) { rates++; if (D) await p.screenshot({path: `${D}/${a}_${m}_ECHEC_${W}.png`}).catch(() => {}); } const u = [...new Set(err)]; if (u.length) rates++;
  console.log(`${nom} ${fini ? 'réussie' : 'PAS FINIE ' + dernier} en ${((Date.now() - t0) / 1000).toFixed(0)} s${u.length ? ' | ' + u.slice(0, 6).join(' | ') : ''}`); if (process.env.AIDES) console.log('   ' + [...vus].join('\n   ')); await c.close();
}
const file = L.slice(); await Promise.all([0, 1, 2, 3].map(async () => { while (file.length) await jouer(file.shift()); })); console.log(rates ? rates + ' problème(s)' : 'tout est bon'); await fin(); process.exit(rates ? 1 : 0);
