/* Joue toutes les cartes de « L’œil qui enquête » avec de vrais touchers : parie, glisse, se trompe exprès une fois par question, retourne les questions de la fin, ouvre « En vrai », vérifie les points et la mémoire.
 *   node jeu-internet/outils/image.js [--taille=390x844] [--cartes=pluie,ombres] [--age=7] [--captures=DOSSIER] [--ensemble=3]
 * Une taille dure moins d’une minute ; sans --taille, les cinq tailles à la suite. */
'use strict';
const fs = require('fs'), path = require('path'), C = require('../../outils-jeux/tous.js'), V = require('../../outils-jeux/voix.js'), { chromium } = require('playwright'), option = C.option;
const TAILLES = (option('taille') || '390x844,844x390,768x1024,1024x768,320x568').split(','), CAP = option('captures'), AGE = option('age') || '9', SEULES = option('cartes') ? option('cartes').split(',') : null, ENSEMBLE = +option('ensemble') || 3;
let n = 0, ko = 0; const vus = {}; function ok(v, t) { n++; if (!v) { ko++; if (!vus[t]) { vus[t] = 1; console.log('✗ ' + t); } } return v; }
(async () => {
  const s = await C.serveur(), U = 'http://127.0.0.1:' + s.address().port + '/', nav = await chromium.launch(); if (CAP) fs.mkdirSync(CAP, { recursive: true });
  async function page(taille) {
    const [w, h] = taille.split('x').map(Number), c = await nav.newContext({ viewport: { width: w, height: h }, hasTouch: true, isMobile: true, reducedMotion: 'reduce' }), p = await c.newPage(); p.setDefaultTimeout(9000);
    p.on('pageerror', e => ok(false, taille + ' erreur : ' + e.message.slice(0, 200))); p.on('response', r => { if (r.status() >= 400) ok(false, 'absent : ' + r.url().replace(U, '')); });
    await c.route(u => u.origin + '/' !== U, r => { const u = r.request().url(); if (/^(data|blob):/.test(u)) return r.continue(); ok(false, 'appelle ailleurs : ' + u); r.abort(); });
    await p.addInitScript(C.outilsPage); await p.addInitScript(V.fausseVoix);
    await p.addInitScript(a => { try { if (!localStorage.getItem('joueurs-v1')) localStorage.setItem('joueurs-v1', JSON.stringify({ actif: 'essai1', liste: [{ id: 'essai1', nom: 'Essai', perso: 'chat', couleur: '#e2543b', age: a, tenue: {} }] })); } catch (e) { /* rien */ } }, AGE);
    const cdp = await c.newCDPSession(p); let ou = '';
    const J = { p, dit: () => p.evaluate(() => (__voix.dit.slice(-1)[0] || {}).texte || ''), etat: () => p.evaluate(() => { const o = Oeil.etat(), q = o.etape, e = o.e || {}; return { x: o.x, k: o.k, verrou: o.verrou, sorte: !q ? '' : q.choix ? 'choix' : q.pari ? 'pari' : q.touche ? 'touche' : 'manip', e: JSON.parse(JSON.stringify(e, (c, v) => c === 'cas' ? { cle: v.cle, monde: v.monde, dates: 1, ou: !v.ind.ou } : v)) }; }) };
    J.controle = async nom => {
      let l; for (let i = 0; i < 4; i++) {
        l = await p.evaluate(() => { const r = __tous.examiner(), l = r.graves.concat(r.doutes), z = document.querySelector('#scene'), o = document.querySelector('#outils'), H = innerHeight, vu = e => e && e.getClientRects().length;
          if (vu(z) && !vu(document.querySelector('#feuille'))) { const b = z.getBoundingClientRect(); if (b.width < 200 || b.height < 170) l.push('scène trop petite ' + Math.round(b.width) + 'x' + Math.round(b.height)); [...o.querySelectorAll('button')].forEach(e => { const q = e.getBoundingClientRect(); if (q.bottom > H + 1) l.push('bouton sous l’écran : ' + e.textContent + ' ' + Math.round(q.bottom - H)); if (q.height < 44) l.push('bouton bas : ' + e.textContent); });
            const m = z.querySelector('svg').getScreenCTM(); [...z.querySelectorAll('[data-p] .prise')].forEach(e => { const q = e.getBoundingClientRect(); if (q.width < 44 || q.height < 44) l.push('prise trop petite ' + Math.round(q.width) + 'x' + Math.round(q.height)); if (q.left + q.width / 2 < 0 || q.left + q.width / 2 > innerWidth || q.top + q.height / 2 > H) l.push('prise hors écran'); }); if (m.a * 13 < (z.classList.contains('fige') || o.querySelector('.parier') ? 8.5 : 9.5)) l.push('scène illisible, échelle ' + m.a.toFixed(2)); }
          return l; }); if (!l.length) break; await C.pause(150); }
      l.forEach(t => ok(false, taille + ' ' + ou + ' (' + nom + ') : ' + t)); n++; if (CAP) await p.screenshot({ path: path.join(CAP, taille + '-' + ou + '-' + nom + '.png') });
    };
    J.tape = async sel => { const l = p.locator(sel).first(); await l.scrollIntoViewIfNeeded(); const b = await l.boundingBox(); if (!b) throw new Error('introuvable ' + sel); await p.touchscreen.tap(b.x + b.width / 2, b.y + b.height / 2); await C.pause(60); };
    // glisser une prise de (dx, dy), en unités du dessin
    J.glisse = async (id, dx, dy) => {
      const q = await p.evaluate(id => { const g = document.querySelector('#scene [data-p="' + id + '"]'), z = g.querySelector('.prise') || g.querySelector('rect'), b = z.getBoundingClientRect(), m = document.querySelector('#scene > svg').getScreenCTM(); return { x: b.x + b.width / 2, y: b.y + b.height / 2, k: m.a }; }, id), T = (type, x, y) => cdp.send('Input.dispatchTouchEvent', { type, touchPoints: type === 'touchEnd' ? [] : [{ x, y, id: 1 }] });
      const X = q.x + dx * q.k, Y = q.y + dy * q.k, bon = (v, m) => Math.max(1, Math.min(m - 1, v)); await T('touchStart', q.x, q.y); for (let i = 1; i <= 6; i++) { await T('touchMove', bon(q.x + (X - q.x) * i / 6, w), bon(q.y + (Y - q.y) * i / 6, h)); await C.pause(12); } await T('touchEnd'); await C.pause(80);
    };
    J.ici = o => { ou = o; }; J.taille = taille; return J;
  }
  /* ---------- la solution de chaque manipulation, geste par geste ---------- */
  const placer = async (J, f) => { const k = (await J.etat()).k; for (let i = 0; i < 4; i++) { const z = await J.etat(), a = z.e.f; if (!a || z.k !== k) return; if (Math.abs(a.l - f.l) > 5) await J.glisse('coin', f.l - a.l, (f.l - a.l) * 2 / 3); else if (Math.abs(a.x - f.x) + Math.abs(a.y - f.y) > 5) await J.glisse('cadre', f.x - a.x, f.y - a.y); else break; } };
  const soleil = async (J, but) => { for (let i = 0; i < 5; i++) { const { e, sorte, k } = await J.etat(); if (sorte !== 'manip') return; const X = g => 180 - 150 * Math.cos(g * Math.PI / 180); if (Math.abs(X(but) - X(e.a)) < 2) return; await J.glisse('soleil', X(but) - X(e.a), 0); if ((await J.etat()).k !== k) return; } };
  const jouet = async (J, d) => { for (let i = 0; i < 5; i++) { const { e, sorte, k } = await J.etat(); if (sorte !== 'manip') return; if (Math.abs(e.d - d) < 3) return; await J.glisse('jouet', (d - e.d) / 2, 0); if ((await J.etat()).k !== k) return; } };
  const FAIRE = {
    pluie: [, async J => placer(J, { x: 0, y: 0, l: 360 }), async J => placer(J, { x: 26, y: 88, l: 176 })], course: [, async J => placer(J, { x: 0, y: 0, l: 360 }), async J => placer(J, { x: 160, y: 58, l: 198 })], salle: [, async J => placer(J, { x: 0, y: 0, l: 360 }), async J => placer(J, { x: 14, y: 14, l: 148 })],
    miel: [, async J => { for (const i of [1, 2, 3]) await J.tape('#outils .gros:nth-child(' + i + ')'); }], buts: [, async J => { await J.tape('#outils .gros:nth-child(3)'); await J.tape('#outils .gros:nth-child(1)'); }, async J => { await J.tape('#outils .gros:nth-child(2)'); await J.tape('#outils .gros:nth-child(3)'); }, async J => { await J.tape('#outils .gros:nth-child(2)'); }],
    geant: [, J => jouet(J, 100), J => jouet(J, 540)], egaux: [, J => jouet(J, 200)], calcul: [, async (J, e) => { await jouet(J, 300); await jouet(J, e.juste); }],
    ombres: [, async (J, e) => { await soleil(J, 80); await soleil(J, e.v); }], heure: [, (J, e) => soleil(J, e.v), J => soleil(J, 90)], reflet: [, async J => { await J.glisse('pli', 0, -80); await J.glisse('pli', 0, -190); }], soleils: [, async J => { await soleil(J, 135); }],
    saison: [, async (J, e) => { for (const m of [e.v]) for (let i = 0; i < 4; i++) { const a = await J.etat(); if (a.sorte !== 'manip' || a.e.m === m) break; await J.glisse('mois', (m - a.e.m) * 26.5, 0); } }]
  };
  async function enquete(J) {
    let conclu = false; for (const d of ['qui', 'quand', 'ou', 'pourquoi', 'autour']) {
      if ((await J.etat()).sorte !== 'manip') return; await J.tape('.doigt[data-doigt="' + d + '"]'); await J.controle('doigt-' + d); const { e } = await J.etat();
      if (d === 'quand') { await J.tape('#scene [data-g="copie2"]'); ok(!(await J.etat()).e.copie, 'la mauvaise copie est acceptée'); await J.tape('#scene [data-g="copie0"]'); }
      if (d === 'ou' && e.cas.ou) await J.glisse('jouet', 190, 0); if (d === 'autour' && !e.fini.autour) await placer(J, { x: 0, y: 0, l: 360 });
      const f = (await J.etat()).e.fini; ok(f[d], J.taille + ' ' + e.cas.monde + ' : le doigt ' + d + ' ne donne rien'); if (Object.keys(f).length === 3 && !conclu) { conclu = true; await J.tape('#outils .un'); if ((await J.etat()).sorte !== 'manip') return; }
    } if ((await J.etat()).sorte === 'manip') await J.tape('#outils .un');
  }
  async function carte(J, id) {
    J.ici(id); await J.p.goto(U + 'jeu-internet/image.html?presse&graine=' + (3 + id.length) + '#' + id); await J.p.waitForFunction(() => window.Oeil && Oeil.etat().x); let avant = -1, tours = 0, faute = -1;
    while (tours++ < 40) {
      const q = await J.etat(); if (await J.p.locator('#feuille').isVisible()) break; if (q.verrou || !q.sorte) { await C.pause(60); continue; }
      if (q.k !== avant) { avant = q.k; await J.controle('etape' + q.k); const d = await J.dit(), b = (await J.p.evaluate(() => document.querySelector('#bulle').textContent)).replace(/\u00a0/g, ' '); ok(d.replace(/\u00a0/g, ' ').includes(b.slice(0, 40)), id + ' : écrit mais pas dit « ' + b.slice(0, 50) + ' »'); }
      if (q.sorte === 'pari') { await J.tape('#outils .parier:nth-child(2)'); continue; }
      if (q.sorte === 'choix') { if (faute !== q.k) { faute = q.k; await J.tape('#outils .reponse[data-n="1"]'); ok(await J.p.locator('#outils .faux').count() === 1 && (await J.etat()).k === q.k, id + ' : une erreur doit laisser réessayer'); await J.controle('erreur' + q.k); } await J.tape('#outils .reponse[data-n="0"]'); await C.pause(60); continue; }
      if (q.sorte === 'touche') { if (id === 'mamain') { const bon = q.e.ordre[q.e.k], f = q.e.ordre[(q.e.k + 1) % 5]; if (q.e.k < 1) { await J.tape('#scene [data-g="' + f + '"]'); ok((await J.etat()).e.k === q.e.k, 'mamain : mauvais doigt accepté'); } await J.tape('#scene [data-g="' + bon + '"]'); } else { if (faute !== q.k) { faute = q.k; await J.tape('#scene [data-g="' + (q.e.i + 1) % 4 + '"]'); ok((await J.etat()).k === q.k, id + ' : mauvais objet accepté'); } await J.tape('#scene [data-g="' + q.e.i + '"]'); } continue; }
      if (/^cas-/.test(id)) await enquete(J); else await FAIRE[id][q.k](J, q.e); await C.pause(60); if ((await J.etat()).k === q.k) { ok(false, J.taille + ' ' + id + ' : étape ' + q.k + ' impossible, ' + JSON.stringify((await J.etat()).e).slice(0, 160)); break; }
    }
    if (!ok(await J.p.locator('#feuille').isVisible(), J.taille + ' ' + id + ' : pas de fin')) return; await J.controle('fin'); if (await J.p.locator('.tourne').count()) { await J.tape('.tourne'); ok(await J.p.locator('.tourne span').first().isVisible(), id + ' : la question ne se retourne pas'); }
    ok(await J.p.evaluate(id => JSON.parse(localStorage.getItem('internet-malin-v1-image')).faits[id] === 1, id), id + ' : pas gardé'); const l = await J.p.evaluate(() => [...document.querySelectorAll('.liens a')].map(a => a.href)); l.forEach(h => { if (h.startsWith(U)) { let f = decodeURIComponent(new URL(h).pathname); if (f.endsWith('/')) f += 'index.html'; ok(fs.existsSync(path.join(__dirname, '../..', f)), id + ' : lien mort ' + f); } });
  }
  for (const taille of TAILLES) {
    const d = Date.now(), J0 = await page(taille); J0.ici('accueil'); await J0.p.goto(U + 'jeu-internet/image.html?presse'); await J0.p.waitForFunction(() => window.Oeil); await J0.controle('main'); const ids = await J0.p.evaluate(() => Cartes.liste.map(x => x.id));
    for (const g of ['qui', 'quand', 'ou', 'pourquoi', 'autour', 'paume']) { await J0.tape('#plan [data-g="' + g + '"]'); await J0.controle(g); ok(await J0.p.locator('.carte').count() >= 2, 'peu de cartes : ' + g); } await J0.tape('#musee'); await J0.controle('musee');
    const pts = () => J0.p.evaluate(() => Joueurs.compte('essai1').solde), p0 = await pts(); await J0.tape('#envrai'); await J0.controle('envrai'); await J0.tape('#faitVrai'); ok(await J0.p.evaluate(() => Missions.attente('essai1').some(m => m.i === 'labo/image-geant')), 'la demande au parent n’arrive pas'); await J0.tape('#fermer');
    await J0.p.evaluate(() => { location.hash = 'miel'; }); await C.pause(80); await J0.tape('#maison'); ok(await J0.p.evaluate(() => document.body.dataset.ecran === 'accueil'), 'on ne revient pas à la main'); await J0.tape('#son'); ok(await J0.p.evaluate(() => Son.muet), 'le son ne se coupe pas'); await J0.tape('#son');
    const file = ids.filter(i => !SEULES || SEULES.includes(i)); await Promise.all(Array.from({ length: ENSEMBLE }, async () => { const J = await page(taille); await J.p.goto(U + 'jeu-internet/image.html?presse'); await J.tape('#titre'); while (file.length) { const id = file.shift(); try { await carte(J, id); } catch (e) { ok(false, taille + ' ' + id + ' PANNE ' + e.message.split('\n')[0]); } } ok(await J.p.evaluate(() => Joueurs.compte('essai1').solde) > 0, 'aucun point gagné'); await J.p.context().close(); }));
    ok(await pts() === p0, 'parier ou demander ne doit pas donner de point'); await J0.p.context().close(); console.log(taille + ' : ' + Math.round((Date.now() - d) / 1000) + ' s');
  }
  await nav.close(); s.close(); console.log(n + ' contrôles, ' + ko + ' échec(s).'); process.exit(ko ? 1 : 0);
})();
