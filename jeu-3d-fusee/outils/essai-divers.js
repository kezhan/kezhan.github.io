// Mission fusée — les autres vérifications : sans WebGL, sans ../cartes/paquet.js, onglet caché, bouton du son,
// voix des 4 ans, qualité allégée toute seule, mouvements réduits, tailles d'écran de l'accueil et du plan.
//   node jeu-3d-fusee/outils/essai-divers.js [dossier des captures]
const { chromium } = require('playwright');
const fs = require('fs');
const DOS = process.argv[2] || '';
const BASE = process.env.FUSEE_URL || 'http://localhost:8765/jeu-3d-fusee/';
const pause = ms => new Promise(r => setTimeout(r, ms));
const soucis = [];
const souci = t => { soucis.push(t); console.log('  !! ' + t); };
const bien = t => console.log('  ok  ' + t);

(async () => {
  const nav = await chromium.launch({ args: ['--use-gl=angle', '--use-angle=swiftshader', '--enable-unsafe-swiftshader', '--ignore-gpu-blocklist'] });
  const page = async (o = {}, avant) => {
    const ctx = await nav.newContext({ viewport: { width: 1180, height: 820 }, ...o });
    const p = await ctx.newPage();
    p.on('console', m => { const t = m.text(); if ((m.type() === 'error' || m.type() === 'warning') && !/ReadPixels|GPU stall/i.test(t) && !(o.tolere && o.tolere.test(t))) souci('console ' + m.type() + ' : ' + t); });
    p.on('pageerror', e => souci('erreur de page : ' + e.message));
    if (avant) await avant(p, ctx);
    return p;
  };
  const pret = p => p.waitForFunction(() => window.__jeu && document.body.dataset.ecran !== 'charge', null, { timeout: 60000 });
  const capture = async (p, nom) => { if (DOS) { fs.mkdirSync(DOS, { recursive: true }); await p.screenshot({ path: `${DOS}/${nom}.png` }); } };
  const dedans = p => p.evaluate(() => { const mal = [], d = document.documentElement; if (d.scrollWidth > innerWidth + 1 || d.scrollHeight > innerHeight + 1) mal.push('page ' + d.scrollWidth + 'x' + d.scrollHeight);
    for (const e of document.querySelectorAll('button, a, h1, h2, p')) { if (!e.offsetParent && getComputedStyle(e).position !== 'fixed') continue; const b = e.getBoundingClientRect(); if (b.width && (b.left < -1 || b.top < -1 || b.right > innerWidth + 1 || b.bottom > innerHeight + 1)) mal.push((e.id || e.className || e.tagName) + ' ' + Math.round(b.left) + ',' + Math.round(b.top) + ',' + Math.round(b.right) + ',' + Math.round(b.bottom)); } return mal; });

  console.log('— sans WebGL');
  let p = await page();
  await p.goto(BASE + '?sansgl=1'); await pause(1500);
  const sg = await p.evaluate(() => ({ ecran: document.body.dataset.ecran, vu: !document.getElementById('sansgl').hidden, txt: document.getElementById('sansgl').innerText, lien: !!document.querySelector('#sansgl a[href="../jeux/"], #retour[href="../jeux/"]') }));
  if (sg.ecran !== 'sansgl' || !sg.vu || !/3D|WebGL/i.test(sg.txt) || !sg.lien) souci('message sans WebGL : ' + JSON.stringify(sg)); else bien('message affiché : ' + sg.txt.replace(/\s+/g, ' ').slice(0, 140));
  await capture(p, 'sansgl'); await p.context().close();

  console.log('— sans ../cartes/paquet.js');
  p = await page({ tolere: /paquet\.js|Failed to load resource/ }, async p => { await p.route('**/cartes/paquet.js', r => r.abort()); });
  await p.goto(BASE + '?age=4&m=2&q=2&vite=4'); await pret(p);
  for (let i = 0; i < 400 && await p.evaluate(() => __jeu.ecran) !== 'fin'; i++) {
    const c = await p.evaluate(() => __jeu.etat.attente === 'cible' ? __jeu.cibles().find(x => x.bon && x.ou) : null);
    if (c) await p.mouse.click(c.ou.x, c.ou.y);
    await pause(300);
  }
  const sp = await p.evaluate(() => ({ ecran: __jeu.ecran, paquet: typeof window.Paquet, lien: !document.getElementById('paquet').hidden, sauve: localStorage.getItem('mission-fusee') }));
  if (sp.ecran !== 'fin' || sp.paquet !== 'undefined' || sp.lien || !/"4":\[1\]/.test(sp.sauve || '')) souci('sans paquet.js : ' + JSON.stringify(sp)); else bien('mission jouée et gardée sans paquet.js, pas de bouton « paquet de cartes »');
  await capture(p, 'sans-paquet'); await p.context().close();

  console.log('— paquet donné une seule fois, voix, son, onglet caché');
  p = await page({}, async p => { await p.addInitScript(() => { window.__dit = []; const s = window.speechSynthesis; if (s) { s.speak = u => { if (u.text.trim()) window.__dit.push(u.text + ' [' + u.lang + ']'); }; s.cancel = () => {}; } }); });
  await p.goto(BASE + '?q=2&vite=4'); await pret(p);
  await p.evaluate(() => { localStorage.clear(); window.__dons = []; const d = Paquet.donner.bind(Paquet); Paquet.donner = (a, r) => { const x = d(a, r); window.__dons.push([a, r, x]); return x; }; });
  await p.click('.age[data-age="4"]', { force: true }); await p.waitForFunction(() => __jeu.ecran === 'plan');
  const joue = async () => { for (let i = 0; i < 400 && await p.evaluate(() => __jeu.ecran) !== 'fin'; i++) { const c = await p.evaluate(() => __jeu.etat.attente === 'cible' ? __jeu.cibles().find(x => x.bon && x.ou) : null); if (c) await p.mouse.click(c.ou.x, c.ou.y); await pause(300); } };
  await p.click('.mission:not([disabled])', { force: true }); await p.waitForFunction(() => __jeu.ecran === 'jeu'); await pause(1500);
  // le bouton du son
  const s0 = await p.evaluate(() => ({ actif: __jeu.Son.actif, ctx: __jeu.Son.ctx && __jeu.Son.ctx.state, presse: document.getElementById('son').getAttribute('aria-pressed') }));
  await p.click('#son'); await pause(300);
  const s1 = await p.evaluate(() => ({ actif: __jeu.Son.actif, ctx: __jeu.Son.ctx && __jeu.Son.ctx.state, presse: document.getElementById('son').getAttribute('aria-pressed'), garde: localStorage.getItem('mission-fusee-son'), dit: window.__dit.length }));
  await p.evaluate(() => __jeu.etat.attente); const c1 = await p.evaluate(() => __jeu.cibles().find(x => !x.bon && x.ou)); if (c1) await p.mouse.click(c1.ou.x, c1.ou.y); await pause(400);
  const s1b = await p.evaluate(() => window.__dit.length);
  await p.click('#son'); await pause(300);
  const s2 = await p.evaluate(() => ({ actif: __jeu.Son.actif, ctx: __jeu.Son.ctx && __jeu.Son.ctx.state, presse: document.getElementById('son').getAttribute('aria-pressed'), garde: localStorage.getItem('mission-fusee-son') }));
  if (!(s0.actif && s0.ctx === 'running' && s0.presse === 'true' && !s1.actif && s1.ctx === 'suspended' && s1.presse === 'false' && s1.garde === '0' && s1b === s1.dit && s2.actif && s2.ctx === 'running' && s2.garde === '1')) souci('bouton du son : ' + JSON.stringify([s0, s1, s1b, s2]));
  else bien('son : WebAudio en marche, coupé (contexte suspendu, voix muette, choix gardé), puis remis');
  // l'onglet caché met la boucle en pause
  const img = () => p.evaluate(() => __jeu.E.t);
  await p.evaluate(() => { Object.defineProperty(document, 'hidden', { configurable: true, get: () => true }); document.dispatchEvent(new Event('visibilitychange')); });
  const t1 = await img(); await pause(1200); const t2 = await img();
  const cache = await p.evaluate(() => ({ pause: __jeu.E.pause, ctx: __jeu.Son.ctx.state }));
  await p.evaluate(() => { Object.defineProperty(document, 'hidden', { configurable: true, get: () => false }); document.dispatchEvent(new Event('visibilitychange')); });
  await pause(1000); const t3 = await img();
  if (t2 !== t1 || !cache.pause || cache.ctx !== 'suspended' || !(t3 > t2)) souci('onglet caché : ' + JSON.stringify({ t1, t2, t3, cache })); else bien('onglet caché : boucle et son en pause, puis reprise');
  await joue();
  const v = await p.evaluate(() => ({ dit: window.__dit, dons: window.__dons }));
  if (v.dit.length < 5 || !v.dit.every(x => /\[fr-FR\]$/.test(x))) souci('voix des 4 ans : ' + JSON.stringify(v.dit)); else bien(`4 ans : ${v.dit.length} phrases lues à voix haute en français, par exemple « ${v.dit[0]} »`);
  // rejouer la même mission ne redonne pas de paquet
  await p.click('#finPlan', { force: true }); await p.waitForFunction(() => __jeu.ecran === 'plan');
  await p.click('.mission.faite', { force: true }); await p.waitForFunction(() => __jeu.ecran === 'jeu'); await joue();
  const d = await p.evaluate(() => ({ dons: window.__dons, lien: !document.getElementById('paquet').hidden }));
  if (d.dons.length !== 2 || !d.dons[0][2] || d.dons[1][2] || d.lien) souci('paquet rejoué : ' + JSON.stringify(d)); else bien('paquet de cartes : donné à la première réussite (' + d.dons[0][2] + '), pas à la seconde');
  await p.context().close();

  console.log('— 7 ans : pas de lecture automatique, bouton « réécouter »');
  p = await page({}, async p => { await p.addInitScript(() => { window.__dit = []; const s = window.speechSynthesis; if (s) { s.speak = u => { if (u.text.trim()) window.__dit.push(u.text); }; s.cancel = () => {}; } }); });
  await p.goto(BASE + '?age=7&m=1&q=2'); await pret(p); await pause(2500);
  const a7 = await p.evaluate(() => window.__dit.length); await p.click('#redire'); await pause(300); const b7 = await p.evaluate(() => window.__dit.length);
  if (a7 !== 0 || b7 !== 1) souci('voix à 7 ans : ' + a7 + ' puis ' + b7); else bien('7 ans : rien n’est lu d’office ; le bouton haut-parleur lit la consigne');
  await p.context().close();

  console.log('— qualité allégée toute seule quand l’appareil peine');
  p = await page();
  await p.goto(BASE + '?age=4&m=6'); await pret(p);
  const q0 = await p.evaluate(() => __jeu.E.qualite); let q1 = q0, ips = 0;
  for (let i = 0; i < 40 && q1 < 2; i++) { await pause(1000); ({ q1, ips } = await p.evaluate(() => ({ q1: __jeu.E.qualite, ips: __jeu.E.ips }))); }
  if (q1 <= q0) souci(`qualité : restée à ${q1} à ${ips} images/s`); else bien(`qualité passée de ${q0} à ${q1} (rendu logiciel de l’essai : ${ips} images/s)`);
  await p.context().close();

  console.log('— mouvements réduits');
  p = await page({ reducedMotion: 'reduce' });
  await p.goto(BASE + '?age=4&m=1&q=2'); await pret(p); await pause(2500);
  const calme = await p.evaluate(() => ({ calme: __jeu.calme, animations: [...document.querySelectorAll('#consigne, .mission, #fleche, #suite')].map(e => getComputedStyle(e).animationName + ' ' + getComputedStyle(e).animationDuration).join(', ') }));
  if (!calme.calme) souci('mouvements réduits non détectés');
  bien('prefers-reduced-motion : ' + JSON.stringify(calme));
  await capture(p, 'calme'); await p.context().close();

  console.log('— accueil, plan et fin à plusieurs tailles');
  for (const [w, h] of [[1180, 820], [820, 1180], [844, 390], [390, 844], [360, 640], [667, 375], [1366, 768]]) {
    p = await page({ viewport: { width: w, height: h }, hasTouch: w < 900 });
    await p.goto(BASE + '?q=2&tout'); await pret(p); await pause(700);
    let mal = await dedans(p); await capture(p, `accueil-${w}x${h}`);
    await p.evaluate(() => document.querySelector('.age[data-age="7"]').click()); await pause(700);
    mal = mal.concat(await dedans(p)); await capture(p, `plan-${w}x${h}`);
    if (mal.length) souci(`${w}×${h} : ` + mal.join(' ; ')); else bien(`${w}×${h} : accueil et plan tiennent dans l’écran`);
    await p.context().close();
  }
  console.log(soucis.length ? `\n${soucis.length} SOUCI(S)` : '\nTOUT VA BIEN');
  await nav.close(); process.exit(soucis.length ? 1 : 0);
})().catch(e => { console.error(e); process.exit(2); });
