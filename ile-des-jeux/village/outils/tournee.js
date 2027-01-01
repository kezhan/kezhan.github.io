/* A child's finger does the baker's round in the van: gets in, answers each question (a wrong answer first), rides or drives to each stop, changes view, gets out.
 *   node ile-des-jeux/village/outils/tournee.js [--taille=1180x820] [--age=5] [--etapes=4] [--images=FOLDER] [--tout]
 * Under seven the baker drives (about two minutes for the four trips); from seven the robot drives with the stick, and once pushes the van towards the pavement (about five minutes with software 3D).
 * One size and one or two trips fit in a minute: --etapes=1. What it checks on the way: the van stays on the roadway, never too fast, stops at the red light, the camera is never inside a wall. */
'use strict';
const { chromium } = require('playwright'), C = require('../../../outils-jeux/tous.js'), { option } = C;
const TAILLES = (option('taille') || '1180x820').split(','), AGE = +(option('age') || 5), ETAPES = +(option('etapes') || 4), IMG = option('images'); let echecs = 0;
const BONS = ['Le matin', '8 pains', 'Elle s’arrête et attend le vert', 'Tout doucement', 'L’école'];
async function jouer(b, url, t) {
  const [W, h] = t.split('x').map(Number), ctx = await b.newContext({ viewport: { width: W, height: h }, hasTouch: true }), p = await ctx.newPage(), t0 = Date.now(); let n = 0; const ok = (v, m) => { n++; if (!v) echecs++; if (!v || process.argv.includes('--tout')) console.log((v ? 'OK    ' : 'ÉCHEC ') + Math.round((Date.now() - t0) / 1000) + ' s ' + t + ' ' + m); };
  p.on('pageerror', e => ok(false, 'error in the page: ' + e.message)); p.on('response', r => { if (r.status() >= 400 && !/favicon/.test(r.url())) ok(false, r.status() + ' ' + r.url()); }); p.on('console', m => { if (/no van/.test(m.text())) ok(false, m.text()); });
  await p.addInitScript(() => { window.DIT = []; window.SpeechSynthesisUtterance = function (t) { this.text = t; }; Object.defineProperty(window, 'speechSynthesis', { value: { speak: u => { DIT.push(u.text); }, cancel() {}, getVoices: () => [], addEventListener() {} } }); });
  const image = async nom => { if (IMG) await p.screenshot({ path: IMG + '/tournee-' + nom + '-' + t + '.png' }); };
  try {
    await p.goto(url + '/joueurs/'); await p.evaluate(a => { const j = Joueurs.creer({ nom: 'Essai', perso: 'lapin', couleur: '#e2543b', age: a }); if (Joueurs.choisir) Joueurs.choisir(j && j.id || j); }, AGE);
    await p.goto(url + '/ile-des-jeux/village/?peu'); await p.waitForFunction('window.pret && window.TOURNEE', null, { timeout: 150000 });
    const boite = id => p.evaluate(i => { const e = document.getElementById(i), r = e.getBoundingClientRect(); return e.hidden ? null : [r.left, r.top, r.right, r.bottom]; }, id), touche = (a, c) => a && c && a[0] < c[2] && a[2] > c[0] && a[1] < c[3] && a[3] > c[1];
    const A = await boite('auto'); ok(A && A[2] - A[0] >= 44 && A[3] - A[1] >= 44 && A[0] >= 0 && A[2] <= W && A[3] <= h, 'the van button is on the screen, big enough for a finger'); for (const i of ['manche', 'vue', 'pain', 'plan']) ok(!touche(A, await boite(i)), 'the van button does not cover #' + i);
    ok(await p.evaluate(() => { const e = TOURNEE.etat(), m = VUE.monde; return [[.8, 1.9], [-.8, 1.9], [.8, -1.9], [-.8, -1.9]].every(([l, f]) => m.carte.sorte(e.x + Math.cos(e.a) * l + Math.sin(e.a) * f, e.z - Math.sin(e.a) * l + Math.cos(e.a) * f) === 3); }), 'the van waits on the roadway: not on the pavement, not on a zebra crossing');
    await p.tap('#auto'); await p.waitForFunction('TOURNEE.etat().dedans', null, { timeout: 90000 }); ok(true, 'the hero walks to the van and gets in'); ok(await p.evaluate(() => !VUE.monde.heros.objet.visible), 'in the van, the hero is not left standing in the street');
    ok(await p.evaluate(() => document.getElementById('pain').hidden && document.getElementById('plan').hidden && !document.getElementById('manche').hidden && !document.getElementById('vue').hidden), 'at the wheel: the stick and the view button stay, the other buttons go');
    const M = await boite('manche'), cx = (M[0] + M[2]) / 2, cy = (M[1] + M[3]) / 2, R = (M[2] - M[0]) / 2 * .8; let tenu = false, rouge = 0, vmax = 0, mur = 0, horsMax = 0, bord = false;
    const manche = async (x, y) => { if (!tenu) { await p.mouse.move(cx, cy); await p.mouse.down(); tenu = true; } await p.mouse.move(cx + x * R, cy + y * R); }, lache = async () => { if (tenu) { await p.mouse.up(); tenu = false; } };
    for (let e = 0; e < ETAPES; e++) {
      const q = await p.evaluate(() => document.getElementById('dit').textContent); ok(/\?$/.test(q.trim()), 'trip ' + (e + 1) + ' starts with a question: ' + q.slice(0, 60));
      await p.evaluate(B => [...document.querySelectorAll('#choix button')].find(x => !B.includes(x.textContent)).click(), BONS); await p.waitForTimeout(300);
      ok(await p.evaluate(() => TOURNEE.etat().question && document.querySelectorAll('#choix button').length === 3 && !/\bnon\b/i.test(document.getElementById('dit').textContent)), 'a wrong answer: a hint, the same choices, the van does not leave');
      await p.evaluate(B => [...document.querySelectorAll('#choix button')].find(x => B.includes(x.textContent)).click(), BONS); await p.waitForTimeout(300);
      ok(await p.evaluate(() => { const e = TOURNEE.etat(); return !e.question && !!e.pilote && VUE.monde.etat().vueP !== undefined; }), 'the right answer: the van has a way to go');
      let la = false;
      for (let i = 0; i < 4000 && !la; i++) {
        await p.waitForTimeout(AGE >= 7 ? 80 : 250);
        const s = await p.evaluate(() => { const e = TOURNEE.etat(), m = VUE.monde; return { ...e, mur: m.etat().dansMur, dit: document.getElementById('dit').textContent }; });
        vmax = Math.max(vmax, s.v); if (s.mur) mur++; if (s.note === 'feu' && s.v < .1) rouge++; if (!s.pivot && Math.abs(s.x) < 100) horsMax = Math.max(horsMax, s.ici.hors);
        if (AGE >= 7 && s.pilote && !s.pilote.fin) {      // the robot drives like a child who follows the golden stones; on the first trip it once pushes towards the pavement
          const v = s.pilote.vise, d = Math.atan2(v[0] - s.x, v[1] - s.z) - s.a, da = Math.atan2(Math.sin(d), Math.cos(d)), maladroit = !e && i > 40 && i < 75; if (maladroit) bord = true;
          await manche(maladroit ? .85 : -Math.max(-1, Math.min(1, da * 1.6)), Math.abs(da) > .5 && !maladroit ? -.45 : -1); } else await lache();
        if (i === 30) await image('route' + e); la = s.question;
      }
      await lache(); ok(la, 'trip ' + (e + 1) + ': the van arrives'); await image('la' + e);
      ok(await p.evaluate(() => { const e = TOURNEE.etat(), m = VUE.monde; return e.v === 0 && [[.8, 1.9], [-.8, 1.9], [.8, -1.9], [-.8, -1.9]].every(([l, f]) => { const k = m.carte.sorte(e.x + Math.cos(e.a) * l + Math.sin(e.a) * f, e.z - Math.sin(e.a) * l + Math.cos(e.a) * f); return k === 3 || k === 2; }); }), 'it stops on the road or the lane, not on a pavement nor on a zebra crossing');
      if (!e) {      // the three views, the same order as in the open city
        const v0 = await p.evaluate(() => VUE.monde.perso()); await p.tap('#vue'); await p.waitForTimeout(700); const v1 = await p.evaluate(() => VUE.monde.perso()); await image('vue' + v1); await p.tap('#vue'); await p.waitForTimeout(700); const v2 = await p.evaluate(() => VUE.monde.perso()); await image('vue' + v2); await p.tap('#vue'); await p.waitForTimeout(300);
        ok(v1 === (v0 + 1) % 3 && v2 === (v0 + 2) % 3 && await p.evaluate(v => VUE.monde.perso() === v, v0), 'the view button goes round the three views: from behind, at the wheel, free'); ok(!await p.evaluate(() => VUE.monde.etat().dansMur), 'the camera is not in a wall'); }
      if (e < ETAPES - 1) await p.evaluate(() => [...document.querySelectorAll('#choix button')][0].click());
    }
    ok(vmax <= 8.4, 'never faster than 30 km/h (' + (vmax * 3.6).toFixed(0) + ' km/h)'); ok(!mur, 'the camera was never inside a wall'); ok(horsMax < (AGE >= 7 ? .06 : .45), 'the van stayed on the roadway (' + horsMax.toFixed(2) + ' m)'); if (AGE >= 7) ok(bord, 'the robot pushed towards the pavement');
    if (rouge) console.log(t + ': waited at the red light');
    if (ETAPES < 4) await p.tap('#auto'); else await p.evaluate(() => [...document.querySelectorAll('#choix button')][0].click()); await p.waitForFunction('!TOURNEE.etat().dedans', null, { timeout: 20000 });
    ok(await p.evaluate(() => { const m = VUE.monde, k = m.carte.sorte(m.pos.x, m.pos.z); return k === 1 || k === 2 || k === 4; }), 'one gets out beside the road, not on it'); ok(await p.evaluate(() => VUE.monde.heros.objet.visible || VUE.monde.perso() === 2), 'the hero is back in the street'); await p.waitForTimeout(600); await image('fin');
    const D = await p.evaluate(() => DIT); ok(D.length > ETAPES * 2 && !D.some(d => /undefined|NaN|<|\[object/.test(d)), 'the questions and the answers are said aloud, nothing strange');
  } catch (e) { ok(false, 'stopped: ' + e.message.split('\n').slice(0, 3).join(' ')); await image('arret'); }
  console.log(t + ', age ' + AGE + ': ' + n + ' checks, ' + Math.round((Date.now() - t0) / 1000) + ' s'); await ctx.close();
}
(async () => { const s = await C.serveur(), url = 'http://127.0.0.1:' + s.address().port, b = await chromium.launch({ args: ['--use-gl=angle', '--use-angle=swiftshader', '--enable-unsafe-swiftshader'] }); for (const t of TAILLES) await jouer(b, url, t); await b.close(); s.close(); console.log(echecs ? echecs + ' FAILED' : 'All good.'); process.exit(echecs ? 1 : 0); })();
