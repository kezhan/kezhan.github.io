// Mission fusée — les doigts et les pannes : boutons de pilotage tenus appuyés (appui long, doigt qui glisse hors du
// bouton, toucher annulé par le système, deux boutons à la fois, onglet caché pendant l'appui), pincement à deux
// doigts, deuxième doigt posé sur la scène, sauvegarde abîmée, rechargement en pleine mission, ni voix ni son.
//   node jeu-3d-fusee/outils/essai-doigts.js [largeur] [hauteur]
const { chromium } = require('playwright');
const [, , W = '844', H = '390'] = process.argv;
const BASE = process.env.FUSEE_URL || 'http://localhost:8765/jeu-3d-fusee/';
const pause = ms => new Promise(r => setTimeout(r, ms));
const soucis = [];
const souci = t => { soucis.push(t); console.log('  !! ' + t); };
const bien = t => console.log('  ok  ' + t);

(async () => {
  const nav = await chromium.launch({ args: ['--use-gl=angle', '--use-angle=swiftshader', '--enable-unsafe-swiftshader', '--ignore-gpu-blocklist'] });
  const ouvre = async (adresse, avant) => {
    const ctx = await nav.newContext({ viewport: { width: +W, height: +H }, hasTouch: true, isMobile: true });
    const p = await ctx.newPage();
    p.on('console', m => { const t = m.text(); if ((m.type() === 'error' || m.type() === 'warning') && !/ReadPixels|GPU stall/i.test(t)) souci('console ' + m.type() + ' : ' + t); });
    p.on('pageerror', e => souci('erreur de page : ' + e.message));
    if (avant) await avant(p);
    await p.goto(BASE + adresse);
    const cdp = await ctx.newCDPSession(p);
    const doigts = new Map(), points = () => [...doigts].map(([id, d]) => ({ x: Math.round(d.x), y: Math.round(d.y), id }));
    const T = {
      pose: async (id, x, y) => { doigts.set(id, { x, y }); await cdp.send('Input.dispatchTouchEvent', { type: 'touchStart', touchPoints: points() }); },
      bouge: async (id, x, y) => { doigts.set(id, { x, y }); await cdp.send('Input.dispatchTouchEvent', { type: 'touchMove', touchPoints: points() }); },
      leve: async id => { const d = doigts.get(id); doigts.delete(id); await cdp.send('Input.dispatchTouchEvent', { type: 'touchEnd', touchPoints: [{ x: Math.round(d.x), y: Math.round(d.y), id }] }); },   // le point levé, pas ceux qui restent
      annule: async () => { doigts.clear(); await cdp.send('Input.dispatchTouchEvent', { type: 'touchCancel', touchPoints: [] }); }
    };
    return { p, cdp, T, ctx };
  };
  const milieu = (p, k) => p.evaluate(n => { const r = document.querySelector(`#manette [data-k="${n}"]`).getBoundingClientRect(); return { x: r.left + r.width / 2, y: r.top + r.height / 2, w: r.width, h: r.height }; }, k);
  const tenu = (p, k) => p.evaluate(n => __jeu.tenu[n], k);

  console.log(`— 7 ans, amarrage : les boutons tenus au doigt (${W}×${H})`);
  let { p, T, ctx } = await ouvre('?age=7&m=5&q=2');
  await p.waitForFunction(() => window.__jeu && __jeu.etat.etape === 'piloter', null, { timeout: 90000 });
  await pause(500);
  const av = await milieu(p, 'avance'), fr = await milieu(p, 'frein'), ha = await milieu(p, 'haut'), ga = await milieu(p, 'gauche');
  for (const [n, b] of [['avance', av], ['frein', fr], ['haut', ha], ['gauche', ga]]) if (Math.min(b.w, b.h) < 44) souci(`bouton ${n} trop petit : ${Math.round(b.w)}×${Math.round(b.h)} px`);
  // 1. appui long : la poussée dure tant que le doigt est posé
  const v0 = await p.evaluate(() => __jeu.etat.capsule().vd);
  await T.pose(1, av.x, av.y); await pause(700); const v1 = await p.evaluate(() => __jeu.etat.capsule().vd); await pause(1300); const v2 = await p.evaluate(() => __jeu.etat.capsule().vd);
  const t1 = await tenu(p, 'avance');
  if (!(t1 && v1 > v0 + .05 && v2 > v1 + .2)) souci(`appui long sur Avancer : vitesses ${v0} → ${v1} → ${v2}, tenu ${t1}`); else bien(`appui long : la capsule accélère tant que le doigt reste posé (${v0.toFixed(2)} → ${v1.toFixed(2)} → ${v2.toFixed(2)} m/s)`);
  // 2. le doigt glisse hors du bouton sans se lever : le bouton reste tenu
  await T.bouge(1, av.x - 30, av.y - 70); await pause(200); await T.bouge(1, av.x - 60, av.y - 130); await pause(300);
  const t2 = await tenu(p, 'avance');
  if (!t2) souci('le doigt a glissé hors du bouton : la poussée s’est coupée alors qu’il est toujours posé'); else bien('doigt qui glisse hors du bouton : toujours tenu');
  await T.leve(1); await pause(150);
  if (await tenu(p, 'avance')) souci('doigt levé hors du bouton : le bouton est resté enfoncé'); else bien('doigt levé (hors du bouton) : relâché');
  // 3. deux boutons à la fois, puis on en lâche un
  await T.pose(1, fr.x, fr.y); await T.pose(2, ha.x, ha.y); await pause(300);
  const d1 = [await tenu(p, 'frein'), await tenu(p, 'haut')];
  await T.leve(1); await pause(150);
  const d2 = [await tenu(p, 'frein'), await tenu(p, 'haut')];
  await T.leve(2); await pause(150);
  const d3 = [await tenu(p, 'frein'), await tenu(p, 'haut')];
  if (d1.join() !== 'true,true' || d2.join() !== 'false,true' || d3.join() !== 'false,false') souci('deux boutons à la fois : ' + JSON.stringify([d1, d2, d3])); else bien('deux doigts sur deux boutons : chacun tient le sien, lâcher l’un ne lâche pas l’autre');
  // 4. deux doigts sur le même bouton : en lever un ne coupe pas
  await T.pose(1, fr.x - 8, fr.y); await T.pose(2, fr.x + 8, fr.y); await pause(150); await T.leve(1); await pause(150);
  const m1 = await tenu(p, 'frein'); await T.leve(2); await pause(150); const m2 = await tenu(p, 'frein');
  if (!m1 || m2) souci(`deux doigts sur le même bouton : ${m1} puis ${m2}`); else bien('deux doigts sur le même bouton : tenu jusqu’au dernier doigt levé');
  // 5. le système annule le toucher (appel, geste du système…)
  await T.pose(1, ga.x, ga.y); await pause(200); const c1 = await tenu(p, 'gauche'); await T.annule(); await pause(200); const c2 = await tenu(p, 'gauche');
  if (!c1 || c2) souci(`toucher annulé : ${c1} puis ${c2}`); else bien('toucher annulé par le système : bouton relâché');
  // 6. l'onglet se cache pendant l'appui : au retour, rien ne reste enfoncé
  await T.pose(1, av.x, av.y); await pause(200);
  await p.evaluate(() => { Object.defineProperty(document, 'hidden', { configurable: true, get: () => true }); document.dispatchEvent(new Event('visibilitychange')); });
  await pause(200);
  await p.evaluate(() => { Object.defineProperty(document, 'hidden', { configurable: true, get: () => false }); document.dispatchEvent(new Event('visibilitychange')); });
  await pause(300); const o1 = await tenu(p, 'avance'), o2 = await p.evaluate(() => !!document.querySelector('#manette .tenue'));
  await T.annule();
  if (o1 || o2) souci('onglet caché pendant l’appui : un bouton est resté enfoncé au retour'); else bien('onglet caché pendant l’appui : tout est relâché au retour');
  // 7. appui long : ni menu, ni sélection, ni zoom de la page
  const sel = await p.evaluate(() => ({ sel: String(getSelection()), ech: window.visualViewport ? visualViewport.scale : 1, def: getComputedStyle(document.querySelector('#manette .touche')).touchAction + ' / ' + getComputedStyle(document.body).userSelect }));
  if (sel.sel || sel.ech !== 1) souci('appui long : ' + JSON.stringify(sel)); else bien('appui long : pas de sélection, pas de zoom (' + sel.def + ')');
  await ctx.close();

  console.log('— pincement à deux doigts et deuxième doigt sur la scène');
  ({ p, T, ctx } = await ouvre('?age=4&m=1&q=2'));
  const cdp2 = await ctx.newCDPSession(p);
  await p.waitForFunction(() => window.__jeu && __jeu.etat.attente === 'cible', null, { timeout: 90000 });
  await pause(800);
  const e0 = await p.evaluate(() => ({ etape: __jeu.etat.etape, err: __jeu.etat.erreurs }));
  // pincer sur la scène, puis sur la consigne et sur le bas de l'écran : la page ne doit pas zoomer, la mission ne doit pas avancer toute seule
  for (const [x, y] of [[+W / 2, +H / 2], [+W / 2, 40], [+W / 2, +H - 30]]) {
    await cdp2.send('Input.synthesizePinchGesture', { x, y, scaleFactor: 2.2, relativeSpeed: 600, gestureSourceType: 'touch' }).catch(() => {});
    await pause(300);
    await T.pose(1, x - 40, y); await T.pose(2, x + 40, y); for (let i = 1; i <= 6; i++) { await T.bouge(1, x - 40 - i * 12, y); await T.bouge(2, x + 40 + i * 12, y); await pause(25); } await T.leve(1); await T.leve(2); await pause(250);
  }
  const e1 = await p.evaluate(() => ({ etape: __jeu.etat.etape, err: __jeu.etat.erreurs, ech: window.visualViewport ? +visualViewport.scale.toFixed(3) : 1, sx: scrollX, sy: scrollY, ecran: __jeu.ecran }));
  if (e1.ech !== 1 || e1.sx || e1.sy) souci('pincement : la page a zoomé ou glissé ' + JSON.stringify(e1)); else bien('pincement (scène, consigne, bas de l’écran) : la page ne zoome pas');
  if (e1.etape !== e0.etape || e1.err !== e0.err || e1.ecran !== 'jeu') souci(`pincement : la mission a bougé toute seule (${JSON.stringify(e0)} → ${JSON.stringify(e1)})`); else bien('pincement : ni réponse ni erreur comptée par mégarde');
  // une paume posée sur la scène : un autre doigt peut quand même toucher la bonne pièce
  const c = await p.evaluate(() => __jeu.cibles().find(x => x.bon && x.ou));
  await T.pose(5, 30, +H - 30); await pause(100);
  await T.pose(6, c.ou.x, c.ou.y); await pause(60); await T.leve(6); await pause(400);
  const e2 = await p.evaluate(() => __jeu.etat.attente);                      // la pièce touchée part se poser : on n'attend plus de cible
  await T.leve(5); await pause(300);
  const e3 = await p.evaluate(() => __jeu.etat.erreurs);
  if (e3 !== e1.err) souci('la paume qui se lève a compté pour une réponse');
  if (e2 === 'cible') souci('une paume posée sur l’écran empêche de toucher la bonne pièce'); else bien('paume posée + toucher d’un autre doigt : la pièce est bien prise');
  await ctx.close();

  console.log('— sauvegarde abîmée');
  for (const abime of ['null', 'bonjour', '[1,2]', '{"4":"x","7":5}', '{"4":[99,-3,"a",1.5,2,2,null],"7":{"a":1}}', '42', '{"4":[0,1']) {
    ({ p, ctx } = await ouvre('?q=2', async p => { await p.addInitScript(v => { if (!sessionStorage.getItem('pose')) { localStorage.setItem('mission-fusee', v); sessionStorage.setItem('pose', '1'); } }, abime); }));
    await p.waitForFunction(() => window.__jeu && __jeu.ecran === 'accueil', null, { timeout: 90000 });
    const r = [];
    for (const age of [4, 7]) {
      await p.evaluate(a => document.querySelector(`.age[data-age="${a}"]`).click(), age); await pause(300); await p.waitForFunction(() => __jeu.ecran !== 'charge', null, { timeout: 60000 });      // plus rapide que le chargement : l'attente d'abord, puis le plan
      r.push(await p.evaluate(() => ({ ecran: __jeu.ecran, ouvertes: [...document.querySelectorAll('.mission')].filter(b => !b.disabled).length, n: document.querySelectorAll('.mission').length })));
      await p.evaluate(() => document.getElementById('changerAge').click()); await pause(200);
    }
    if (r.some(x => x.ecran !== 'plan' || x.n !== 8 || x.ouvertes < 1)) souci(`sauvegarde « ${abime} » : ` + JSON.stringify(r)); else bien(`sauvegarde « ${abime} » : le plan s’ouvre (${r.map(x => x.ouvertes + ' ouvertes').join(', ')})`);
    await ctx.close();
  }

  console.log('— rechargement en pleine mission');
  ({ p, ctx } = await ouvre('?q=2&vite=3'));
  await p.waitForFunction(() => window.__jeu && __jeu.ecran === 'accueil', null, { timeout: 90000 });
  await p.evaluate(() => { localStorage.setItem('mission-fusee', '{"7":[0,1,2]}'); });
  await p.reload(); await p.waitForFunction(() => window.__jeu && __jeu.ecran === 'accueil', null, { timeout: 90000 });
  await p.evaluate(() => document.querySelector('.age[data-age="7"]').click()); await pause(300); await p.waitForFunction(() => __jeu.ecran !== 'charge', null, { timeout: 60000 });
  await p.evaluate(() => document.querySelector('.mission.suivante').click());
  await p.waitForFunction(() => __jeu.ecran === 'jeu' && __jeu.mission === 3, null, { timeout: 30000 }); await pause(2500);
  await p.reload(); await p.waitForFunction(() => window.__jeu && __jeu.ecran === 'accueil', null, { timeout: 90000 });
  await p.evaluate(() => document.querySelector('.age[data-age="7"]').click()); await pause(300); await p.waitForFunction(() => __jeu.ecran !== 'charge', null, { timeout: 60000 });
  const rc = await p.evaluate(() => ({ sauve: localStorage.getItem('mission-fusee'), faites: document.querySelectorAll('.mission.faite').length, suivante: [...document.querySelectorAll('.mission')].findIndex(b => b.classList.contains('suivante')) }));
  if (rc.faites !== 3 || rc.suivante !== 3) souci('rechargement en pleine mission : ' + JSON.stringify(rc)); else bien('rechargement en pleine mission 4 : retour à l’accueil, les 3 missions réussies sont gardées, la 4 est à refaire');
  await ctx.close();

  console.log('— ni voix ni son (navigateur sans synthèse vocale ni WebAudio)');
  ({ p, T, ctx } = await ouvre('?age=4&m=2&q=2&vite=4', async p => { await p.addInitScript(() => { delete window.speechSynthesis; try { Object.defineProperty(window, 'speechSynthesis', { value: undefined, configurable: true }); } catch (e) {} window.SpeechSynthesisUtterance = undefined; window.AudioContext = undefined; window.webkitAudioContext = undefined; }); }));
  await p.waitForFunction(() => window.__jeu && __jeu.ecran === 'jeu', null, { timeout: 90000 });
  for (let i = 0; i < 300 && await p.evaluate(() => __jeu.ecran) !== 'fin'; i++) {
    const c = await p.evaluate(() => __jeu.etat.attente === 'cible' ? __jeu.cibles().find(x => x.bon && x.ou) : null);
    if (c) await p.touchscreen.tap(c.ou.x, c.ou.y);
    if (i === 3) { await p.touchscreen.tap(...Object.values(await p.evaluate(() => { const r = document.getElementById('redire').getBoundingClientRect(); return { x: r.left + r.width / 2, y: r.top + r.height / 2 }; }))); await p.touchscreen.tap(...Object.values(await p.evaluate(() => { const r = document.getElementById('son').getBoundingClientRect(); return { x: r.left + r.width / 2, y: r.top + r.height / 2 }; }))); }
    await pause(300);
  }
  const sv = await p.evaluate(() => ({ ecran: __jeu.ecran, consigne: document.getElementById('texte').textContent }));
  if (sv.ecran !== 'fin') souci('sans voix ni son : la mission ne se termine pas ' + JSON.stringify(sv)); else bien('sans voix ni son : la mission se joue jusqu’au bout, les consignes restent écrites');
  await ctx.close();

  console.log(soucis.length ? `\n${soucis.length} SOUCI(S)` : '\nTOUT VA BIEN');
  await nav.close(); process.exit(soucis.length ? 1 : 0);
})().catch(e => { console.error(e); process.exit(2); });
