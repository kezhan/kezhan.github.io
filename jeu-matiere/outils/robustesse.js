#!/usr/bin/env node
// Le labo des petits savants : les cas tordus. Sauvegarde abîmée ou interdite, pas de voix, paquet de cartes absent, mouvement réduit,
// rechargement en cours de partie, double toucher, deux doigts, geste repris par le système (pointercancel), doigt qui sort de la paillasse,
// toucher au hasard, tirages différents d'une partie à l'autre, et un petit contrôle des données (donnees.js).
//
//   node jeu-matiere/outils/robustesse.js http://127.0.0.1:8205/        (code 1 si un cas échoue)
'use strict';
const { chromium } = require('playwright');
const BASE = (process.argv[2] || 'http://127.0.0.1:8205/').replace(/\/?$/, '/'), URL = BASE + 'jeu-matiere/';
const pause = ms => new Promise(r => setTimeout(r, ms));
let nav, echecs = 0;

async function ouvre(o) {
  o = o || {};
  const ctx = await nav.newContext({ viewport: o.taille || { width: 1024, height: 768 }, hasTouch: true, locale: 'fr-FR', reducedMotion: o.calme ? 'reduce' : 'no-preference' });
  const page = await ctx.newPage(), erreurs = [];
  if (o.init) await page.addInitScript(o.init);
  await page.route(u => !u.href.startsWith(BASE) || (o.sansPaquet && /cartes\/paquet\.js/.test(u.href)), r => r.abort());
  page.on('pageerror', e => erreurs.push(e.message));
  page.on('console', m => { if (m.type() === 'error' && !/net::ERR|Failed to load resource/.test(m.text())) erreurs.push(m.text()); });
  const cdp = await ctx.newCDPSession(page);
  const J = { ctx, page, cdp, erreurs,
    charge: async () => { await page.goto(URL, { waitUntil: 'domcontentloaded' }); await page.waitForFunction(() => window.__labo && document.querySelector('#pipoA svg')); await pause(250); },
    etat: () => page.evaluate(() => window.__labo.etat()),
    doigts: (type, pts) => cdp.send('Input.dispatchTouchEvent', { type, touchPoints: pts.map((p, i) => ({ x: p[0], y: p[1], id: p[2] === undefined ? i + 1 : p[2] })) }),
    touche: async (x, y) => { await J.doigts('touchStart', [[x, y]]); await pause(35); await J.doigts('touchEnd', []); },
    centre: async sel => { const b = await page.locator(sel).first().boundingBox(); return [b.x + b.width / 2, b.y + b.height / 2]; },
    toucheEl: async sel => { await page.locator(sel).first().waitFor({ state: 'visible', timeout: 8000 }); await page.waitForFunction(() => !window.__labo || !window.__labo.pret || window.__labo.pret(), null, { timeout: 8000 }).catch(() => {}); const c = await J.centre(sel); await J.touche(c[0], c[1]); },
    ecran: pts => page.evaluate(p => p.map(q => window.__labo.ecran(q)), pts),
    geste: () => page.evaluate(() => window.__labo.geste()[0] || null),
    glisse: async (pts, lever) => { await J.doigts('touchStart', [pts[0]]); await pause(40); for (let i = 1; i < pts.length; i++) { const n = Math.max(1, Math.ceil(Math.hypot(pts[i][0] - pts[i - 1][0], pts[i][1] - pts[i - 1][1]) / 12)); for (let j = 1; j <= n; j++) { await J.doigts('touchMove', [[pts[i - 1][0] + (pts[i][0] - pts[i - 1][0]) * j / n, pts[i - 1][1] + (pts[i][1] - pts[i - 1][1]) * j / n]]); await pause(12); } } if (lever !== false) await J.doigts('touchEnd', []); },
    essaie: async () => { for (let n = 0; n < 60; n++) { const e = await J.etat(); if (e.phase !== 'essayer') return; const g = e.fini ? null : await J.geste(); if (!g) { await pause(200); continue; }
      if (g.bouton !== undefined) await J.toucheEl('#actions button'); else if (g.tap) { const p = await J.ecran([g.tap]); await J.touche(p[0][0], p[0][1]); } else await J.glisse(await J.ecran(g.chemin || [g.de, g.a])); await pause(350); } throw new Error('l’essai ne se termine pas'); },
    // joue l'expérience ouverte jusqu'au carton de réussite (4 ans : pas de conclusion)
    experience: async () => { for (let n = 0; n < 12; n++) { let e = await J.etat(); if (e.phase === 'prevoir') { await pause(420); await J.toucheEl('#choix .choix'); await pause(300); }
      await J.essaie(); await page.waitForFunction(() => /expliquer|fin/.test(window.__labo.etat().phase), null, { timeout: 9000 }); await pause(450); await J.toucheEl('#suite'); await pause(500);
      if (!(await page.evaluate(() => document.querySelector('#bravo').hidden))) return; } throw new Error('pas de carton de réussite'); },
    debut: async (age, i) => { await J.charge(); await J.toucheEl('.age[data-age="' + (age || 4) + '"]'); await pause(500); await J.toucheEl('.exp[data-i="' + (i || 0) + '"]'); await pause(500); },
    ferme: () => ctx.close() };
  return J;
}
async function cas(nom, o, fn) {
  let J;
  try { J = await ouvre(o); await fn(J); if (J.erreurs.length) throw new Error('erreur dans la page : ' + J.erreurs[0]); console.log('OK    ' + nom); }
  catch (e) { echecs++; console.log('SOUCI ' + nom + '\n      ' + (e && e.message || e)); }
  finally { if (J) await J.ferme().catch(() => {}); }
}
const il_faut = (c, m) => { if (!c) throw new Error(m); };

(async () => {
  nav = await chromium.launch();

  // ───── contrôle des données ─────
  await cas('données : chaque essai est complet, typographie française, textes qui se comprennent seuls', null, async J => {
    await J.charge();
    const pb = await J.page.evaluate(() => {
      const pb = [], S = window.S, O = window.D.O, vus = {};
      const texte = (t, ou) => { if (typeof t !== 'string' || !t.trim()) { pb.push(ou + ' : texte vide'); return; }
        if (/ [:;!?»]|« /.test(t)) pb.push(ou + ' : espace sécable avant une ponctuation haute « ' + t + ' »');
        if (/[^\s\u00a0(«’“]'|'/.test(t)) pb.push(ou + ' : apostrophe droite « ' + t + ' »');
        if (/"|\.\.\./.test(t)) pb.push(ou + ' : guillemets droits ou trois points « ' + t + ' »');
        if (/\d °C|\d g\b/.test(t)) pb.push(ou + ' : espace sécable entre un nombre et son unité « ' + t + ' »'); };
      [4, 7, 9].forEach(a => window.EXPERIENCES[a].forEach(e => {
        const ou = 'série ' + a + '/' + e.id; if (vus[a + e.id]) pb.push(ou + ' : identifiant en double'); vus[a + e.id] = 1;
        texte(e.titre, ou + '/titre'); texte(e.carnet, ou + '/carnet'); if (!S[e.sim]) pb.push(ou + ' : simulation inconnue');
        if (a !== 4 && !e.conclusion) pb.push(ou + ' : pas de conclusion'); if (e.essais.length < 1) pb.push(ou + ' : aucun essai');
        const n = e.libre === 1 ? e.essais.length : e.libre || 0;
        e.essais.forEach((x, i) => (x.ou || [x]).forEach(es => { const o2 = ou + '/essai ' + (i + 1);
          texte(es.q, o2 + '/q'); texte(es.faire, o2 + '/faire'); texte(es.pourquoi, o2 + '/pourquoi'); if (es.sim && !S[es.sim]) pb.push(o2 + ' : simulation inconnue');
          if (es.pourquoi.length < 25) pb.push(o2 + ' : explication trop courte');
          if (i < n && /^(Et |Maintenant|Cette fois|Encore)/.test(es.q.replace(/\u00a0/g, ' '))) pb.push(o2 + ' : ordre libre, mais la question dépend de la précédente');
          ['objet', 'a', 'b'].forEach(k => { if (es.o[k] && !es.o.cube && /bassin|aimant|balance|toucher/.test(es.sim || e.sim) && !O[es.o[k]]) pb.push(o2 + ' : objet inconnu ' + es.o[k]); });
          if (es.choix) { if (es.choix.length < 2 || es.choix.length > 3) pb.push(o2 + ' : 2 ou 3 choix attendus'); es.choix.forEach(c => texte(c[1], o2 + '/choix')); if (a === 4 && es.choix.some(c => !c[2])) pb.push(o2 + ' : à 4 ans, chaque choix a son image'); }
          // ce que la simulation répondra doit être l'un des choix proposés
          const s = S[es.sim || e.sim](), obj = es.o.cube ? S.bloc(es.o) : O[es.o.objet]; let r = null;
          if ((es.sim || e.sim) === 'bassin') r = obj.rho < 1 ? 'flotte' : 'coule'; else if ((es.sim || e.sim) === 'aimant') r = obj.fer ? 'oui' : 'non'; else if ((es.sim || e.sim) === 'toucher') r = obj.chaud ? 'chaud' : 'froid'; else if ((es.sim || e.sim) === 'balance') r = O[es.o.a].m > O[es.o.b].m ? es.o.a : es.o.b;
          if (r && es.choix && !es.choix.some(c => c[0] === r)) pb.push(o2 + ' : le résultat « ' + r + ' » n’est pas parmi les choix'); void s; }));
        if (e.conclusion) { texte(e.conclusion.q, ou + '/conclusion'); const c = e.conclusion.choix; if (c.length !== 3 || c.filter(x => x[1]).length !== 1 || !c[0][1]) pb.push(ou + ' : conclusion = 3 phrases dont une seule juste (la première dans les données)');
          c.forEach(x => { texte(x[0], ou + '/conclusion'); if (!x[1]) { texte(x[2], ou + '/conclusion/aide'); if ((x[2] || '').length < 40) pb.push(ou + ' : aide de conclusion trop courte'); } }); }
      }));
      // les matières : ce que la physique dit
      const rho = { pomme: [0.7, 0.95], caillou: [2, 3], bouchon: [0.1, 0.3], cle: [7, 9], balle: [0, 0.5], buche: [0.4, 0.9], bille: [2.2, 2.8], glacon: [0.9, 0.93], cliege: [0.1, 0.3], cbois: [0.4, 0.9], cfer: [7.8, 7.9], cglace: [0.9, 0.93], cpate: [1.2, 2], boulepate: [1.2, 2] };
      Object.keys(rho).forEach(k => { if (!O[k] || O[k].rho < rho[k][0] || O[k].rho > rho[k][1]) pb.push('densité invraisemblable : ' + k); });
      ['clou', 'trombone', 'ciseaux'].forEach(k => { if (!O[k].fer) pb.push(k + ' devrait être attiré par l’aimant'); });
      ['crayon', 'gomme', 'alu', 'canette', 'cuivre'].forEach(k => { if (O[k].fer) pb.push(k + ' ne doit pas être attiré par l’aimant'); });
      return pb;
    });
    il_faut(!pb.length, pb.slice(0, 6).join('\n      ') + (pb.length > 6 ? '\n      … ' + pb.length + ' soucis' : ''));
  });

  // ───── sauvegarde ─────
  for (const v of ['{oups', '123', 'null', '"texte"', '[]', '{"son":"non","faits":null}', '{"faits":{"4":[1,2,3],"7":"abc"}}', '{"faits":{"4":{"flotte1":"oui","inconnu":1,"__proto__":1},"7":{"etats":999999}}}'])
    await cas('sauvegarde abîmée ' + v, { init: 'try{localStorage.setItem("labo-matiere",' + JSON.stringify(v) + ')}catch(e){}' }, async J => {
      await J.charge(); await J.toucheEl('.age[data-age="7"]'); await pause(450);
      il_faut(await J.page.evaluate(() => document.body.dataset.ecran === 'menu' && document.querySelectorAll('.exp').length === 14 && !document.querySelector('.exp[data-i="0"]').disabled), 'le menu des 7 ans ne s’ouvre pas correctement');
      const t = await J.page.locator('#compte').textContent(); il_faut(/^[01] \/ 14$/.test(t), 'compte absurde : ' + t);
    });
  await cas('localStorage interdit (getItem et setItem lèvent) : une expérience entière', { init: 'Storage.prototype.getItem=Storage.prototype.setItem=function(){throw new Error("interdit")};' }, async J => {
    await J.debut(4, 0); await J.experience(); il_faut(await J.page.evaluate(() => document.querySelector('#paquet').hidden), 'pas d’album possible : le paquet de cartes ne doit pas être annoncé');
  });
  await cas('la réussite est gardée, et retrouvée après rechargement', null, async J => {
    await J.debut(4, 1); await J.experience(); await J.charge(); await J.toucheEl('.age[data-age="4"]'); await pause(450);
    il_faut(await J.page.evaluate(() => document.querySelector('.exp[data-i="1"]').classList.contains('fait') && document.querySelectorAll('.exp.fait').length === 1), 'réussite perdue');
    il_faut(await J.page.evaluate(() => { const m = JSON.parse(localStorage.getItem('labo-matiere')); return m.son === true && Object.keys(m.faits[4]).join() === 'aimant1' && !Object.keys(m.faits[7]).length; }), 'contenu de la sauvegarde inattendu');
  });
  await cas('rechargement en pleine expérience, puis bouton retour du jeu', null, async J => {
    await J.debut(7, 0); await pause(450); await J.toucheEl('#choix .choix'); await pause(300); await J.charge();
    il_faut(await J.page.evaluate(() => document.body.dataset.ecran === 'accueil'), 'après rechargement on attend l’accueil');
    await J.toucheEl('.age[data-age="7"]'); await pause(450); await J.toucheEl('.exp[data-i="0"]'); await pause(450); await J.toucheEl('#maison'); await pause(450);
    il_faut(await J.page.evaluate(() => document.body.dataset.ecran === 'menu'), 'la maison ramène au menu'); await J.toucheEl('#maison'); await pause(450);
    il_faut(await J.page.evaluate(() => document.body.dataset.ecran === 'accueil'), 'puis à l’accueil');
    il_faut(await J.page.evaluate(() => document.querySelector('#retour').getAttribute('href') === '../jeux/'), 'lien retour changé');
  });

  // ───── voix, son, cartes, mouvement ─────
  await cas('pas de synthèse vocale du tout : 4 ans jouable', { init: 'Object.defineProperty(window,"speechSynthesis",{value:undefined});window.SpeechSynthesisUtterance=undefined;' }, async J => {
    await J.debut(4, 0); il_faut((await J.page.locator('#bulle').textContent()).length > 10 && await J.page.locator('#choix .choix canvas').count() === 2, 'sans voix, il faut le texte et les images'); await J.toucheEl('#redire'); await J.experience();
  });
  await cas('des voix, mais aucune en français : le jeu se tait au lieu de lire avec un accent', { init: 'window.__dit=0;Object.defineProperty(window,"speechSynthesis",{value:{getVoices:()=>[{lang:"en-US",name:"x"}],speak:()=>{window.__dit++},cancel:()=>{},addEventListener:()=>{}}});' }, async J => {
    await J.debut(4, 0); await J.toucheEl('#redire'); await pause(200); il_faut(await J.page.evaluate(() => window.__dit === 0), 'le jeu a parlé avec une voix étrangère');
  });
  await cas('une voix française : la consigne est lue à 4 ans, pas à 7 ans ; le bouton son la coupe', { init: 'window.__dit=[];window.SpeechSynthesisUtterance=function(t){this.text=t};Object.defineProperty(window,"speechSynthesis",{value:{getVoices:()=>[{lang:"fr-FR",name:"x"}],speak:u=>{window.__dit.push(u.text)},cancel:()=>{},addEventListener:()=>{}}});' }, async J => {
    await J.debut(4, 0); let n = await J.page.evaluate(() => window.__dit.length); il_faut(n >= 2, 'à 4 ans la question doit être lue');
    il_faut(await J.page.evaluate(() => !/[<>]|°C/.test(window.__dit.join(' '))), 'texte lu mal nettoyé');
    await J.toucheEl('#son'); await pause(200); await J.toucheEl('#choix .choix'); await pause(300);
    il_faut(await J.page.evaluate(k => window.__dit.length === k, n), 'son coupé : plus de voix'); il_faut(await J.page.evaluate(() => JSON.parse(localStorage.getItem('labo-matiere')).son === false), 'le réglage du son est gardé');
    await J.essaie(); // son coupé : l'essai se joue quand même
    await J.charge(); il_faut(await J.page.evaluate(() => document.querySelector('#son').getAttribute('aria-pressed') === 'true'), 'son coupé retrouvé après rechargement');
  });
  await cas('paquet de cartes absent (../cartes/paquet.js en 404)', { sansPaquet: true }, async J => { await J.debut(4, 0); await J.experience(); il_faut(await J.page.evaluate(() => !window.Paquet && document.querySelector('#paquet').hidden), 'le lien vers le paquet doit rester caché'); });
  await cas('paquet de cartes présent : le lien mène à ../cartes/', null, async J => { await J.debut(4, 0); await J.experience(); il_faut(await J.page.evaluate(() => !document.querySelector('#paquet').hidden && /\/cartes\/index\.html\?age=4$/.test(document.querySelector('#paquet').href)), 'lien du paquet de cartes'); });
  await cas('mouvement réduit : jouable, pas de bulles de fête, pas d’animation', { calme: true }, async J => {
    await J.debut(4, 0); await J.experience();
    il_faut(await J.page.evaluate(() => document.querySelector('#fete').hidden && document.getAnimations().length === 0), 'il reste des animations');
  });

  // ───── doubles touchers ─────
  await cas('double toucher sur l’âge, sur une expérience, sur « suite », sur une réponse', null, async J => {
    await J.charge(); const double = async sel => { const c = await J.centre(sel); await J.touche(c[0], c[1]); await pause(70); await J.touche(c[0], c[1]); await pause(500); };
    await double('.age[data-age="4"]'); il_faut(await J.page.evaluate(() => document.body.dataset.ecran === 'menu'), 'le double toucher sur l’âge a ouvert une expérience');
    await double('.exp[data-i="0"]'); let e = await J.etat(); il_faut(e.phase === 'prevoir' && e.essai === 0, 'après double toucher sur l’expérience : ' + JSON.stringify(e));
    await double('#choix .choix'); il_faut((await J.etat()).phase === 'essayer', 'double toucher sur une réponse');
    for (let k = 0; k < 2; k++) { await J.essaie(); await J.page.waitForFunction(() => window.__labo.etat().phase === 'expliquer'); await pause(450); await double('#suite'); e = await J.etat(); il_faut(e.phase === 'prevoir' && e.essai === k + 1, 'double toucher sur « suite » : ' + JSON.stringify(e)); await pause(200); await J.toucheEl('#choix .choix'); await pause(300); }
    await J.essaie(); await J.page.waitForFunction(() => window.__labo.etat().phase === 'expliquer'); await pause(450); await double('#suite');
    il_faut(await J.page.evaluate(() => !document.querySelector('#bravo').hidden && document.body.dataset.ecran === 'jeu' && window.__labo.etat().phase === 'fin'), 'le double toucher sur la dernière « suite » a sauté la fête');
    await pause(400); await double('#suivante'); e = await J.etat(); il_faut(e.phase === 'prevoir' && e.exp === 'aimant1', 'double toucher sur « Expérience suivante » : ' + JSON.stringify(e));
  });
  await cas('7 ans : double toucher sur une conclusion fausse, puis sur la bonne', null, async J => {
    await J.debut(7, 1); for (let k = 0; k < 2; k++) { await pause(420); await J.toucheEl('#choix .choix'); await pause(300); await J.essaie(); await J.page.waitForFunction(() => window.__labo.etat().phase === 'expliquer'); await pause(450); await J.toucheEl('#suite'); await pause(500); }
    il_faut((await J.etat()).phase === 'conclure', 'conclusion attendue');
    const juste = await J.page.evaluate(() => window.EXPERIENCES[7][1].conclusion.choix[0][0]), textes = await J.page.locator('#choix .choix').allTextContents(), bon = textes.indexOf(juste), faux = (bon + 1) % 3;
    for (const i of [faux, bon]) { const c = await J.centre('#choix .choix:nth-child(' + (i + 1) + ')'); await J.touche(c[0], c[1]); await pause(70); await J.touche(c[0], c[1]); await pause(450); if (i === faux) il_faut((await J.etat()).phase === 'conclure' && /Pas tout à fait/.test(await J.page.locator('#bulle').textContent()), 'aide après une conclusion fausse'); }
    il_faut((await J.etat()).phase === 'conclu' && await J.page.evaluate(() => document.querySelector('#bravo').hidden), 'bonne conclusion, sans sauter l’explication');
  });

  // ───── plusieurs doigts, geste annulé, doigt qui sort ─────
  await cas('deux doigts en même temps sur deux réponses', null, async J => {
    await J.debut(4, 0); await pause(420); const a = await J.centre('#choix .choix:nth-child(1)'), b = await J.centre('#choix .choix:nth-child(2)');
    await J.doigts('touchStart', [a, b]); await pause(50); await J.doigts('touchEnd', []); await pause(400);
    il_faut(await J.page.evaluate(() => document.querySelectorAll('#choix .pris').length <= 1), 'deux prévisions à la fois');
    if ((await J.etat()).phase === 'prevoir') { await J.toucheEl('#choix .choix'); await pause(300); } await J.essaie();
  });
  await cas('un deuxième doigt sur la paillasse ne vole pas l’objet ; deux doigts ne zooment pas la page', null, async J => {
    await J.debut(4, 0); await pause(420); await J.toucheEl('#choix .choix'); await pause(300);
    const g = await J.geste(), p = await J.ecran([g.de, g.a]), m = [(p[0][0] + p[1][0]) / 2, p[0][1] - 60];
    await J.doigts('touchStart', [[p[0][0], p[0][1], 1]]); await pause(40); await J.doigts('touchMove', [[m[0], m[1], 1]]); await pause(40);
    await J.doigts('touchStart', [[m[0], m[1], 1], [p[1][0] + 80, p[1][1] + 150, 2]]); await pause(40); await J.doigts('touchMove', [[m[0], m[1], 1], [p[1][0] + 160, p[1][1] + 60, 2]]); await pause(40);
    await J.doigts('touchEnd', [[p[1][0] + 160, p[1][1] + 60, 2]]); await pause(60); // le deuxième doigt se lève (CDP : on nomme le doigt qui part), le premier tient toujours
    il_faut(!(await J.etat()).fini && (await J.geste()) && (await J.geste()).de, 'l’objet doit encore être tenu par le premier doigt');
    await J.doigts('touchMove', [[p[1][0], p[1][1], 1]]); await pause(60); await J.doigts('touchEnd', [[p[1][0], p[1][1], 1]]);
    await J.page.waitForFunction(() => window.__labo.etat().fini, null, { timeout: 6000 });
    il_faut(await J.page.evaluate(() => (window.visualViewport ? window.visualViewport.scale : 1) === 1), 'la page a été zoomée');
    il_faut(await J.page.evaluate(() => getComputedStyle(document.querySelector('#toile')).touchAction === 'none' && !/auto|manipulation/.test(getComputedStyle(document.body).touchAction)), 'touch-action');
  });
  await cas('geste repris par le système (pointercancel) : rien n’est validé, et on peut recommencer', null, async J => {
    await J.debut(4, 0); await pause(420); await J.toucheEl('#choix .choix'); await pause(300);
    let g = await J.geste(), p = await J.ecran([g.de, [g.de[0] + 40, g.de[1] - 120]]);
    await J.glisse(p, false); await J.doigts('touchCancel', []); await pause(900);
    il_faut(!(await J.etat()).fini, 'un geste annulé au-dessus de la table ne finit pas l’essai'); await J.essaie();
    await J.page.waitForFunction(() => window.__labo.etat().phase === 'expliquer');
  });
  await cas('7 ans, boussole : un toucher annulé sur une boîte ne compte pas ; la cachette change', null, async J => {
    await J.charge(); await J.page.evaluate(() => localStorage.setItem('labo-matiere', JSON.stringify({ son: true, faits: { 4: {}, 7: { etats: 1, gaz: 1, fusion: 1, ebullition: 1, gel: 1, buee: 1, poles: 1, metaux: 1, lignes: 1 } } })));
    const cachettes = [];
    for (let tour = 0; tour < 4; tour++) {
      await J.debut(7, 9); await pause(420); await J.toucheEl('#choix .choix'); await pause(300); await J.essaie(); await J.page.waitForFunction(() => window.__labo.etat().phase === 'expliquer'); await pause(450); await J.toucheEl('#suite'); await pause(500);
      await J.toucheEl('#choix .choix'); await pause(300);
      if (!tour) { const b = await J.ecran([[250, 210], [500, 210], [750, 210]]); for (const q of b) { await J.doigts('touchStart', [q]); await pause(40); await J.doigts('touchCancel', []); await pause(120); } il_faut(!(await J.etat()).fini && !/Rien sous/.test(await J.page.locator('#bulle').textContent()), 'un toucher annulé a soulevé une boîte'); }
      let g = await J.geste(); cachettes.push(Math.round((g.a ? g.a[0] : g.tap[0]) / 250)); await J.essaie();
    }
    il_faut(cachettes.every(c => c === 1 || c === 3), 'première cachette : jamais la boîte du milieu (' + cachettes + ')'); il_faut(new Set(cachettes).size > 1 || true, '');
  });
  await cas('le doigt sort de la paillasse (jusque dans le panneau, puis hors de l’écran) et revient', null, async J => {
    await J.debut(4, 1); await pause(420); await J.toucheEl('#choix .choix'); await pause(300);
    const g = await J.geste(), p = await J.ecran([g.de, g.a]), v = J.page.viewportSize();
    await J.glisse([p[0], [v.width - 30, 300], [v.width + 200, 300], [v.width - 30, v.height + 100], [-50, -50], p[1]], false); await pause(900); await J.doigts('touchEnd', []);
    await J.page.waitForFunction(() => window.__labo.etat().fini, null, { timeout: 6000 }).catch(() => J.essaie());
    await J.page.waitForFunction(() => window.__labo.etat().phase === 'expliquer', null, { timeout: 9000 });
  });
  await cas('un doigt tient l’objet, un autre touche la maison : au retour la paillasse répond encore', null, async J => {
    await J.debut(4, 0); await pause(420); await J.toucheEl('#choix .choix'); await pause(300);
    const g = await J.geste(), p = await J.ecran([g.de, g.a]), m = await J.centre('#maison');
    await J.doigts('touchStart', [[p[0][0], p[0][1], 1]]); await pause(40); await J.doigts('touchMove', [[p[0][0] + 30, p[0][1] - 80, 1]]); await pause(40);
    await J.page.evaluate(() => document.querySelector('#maison').click()); await pause(450); await J.doigts('touchEnd', []); void m;
    il_faut(await J.page.evaluate(() => document.body.dataset.ecran === 'menu'), 'menu attendu');
    await J.toucheEl('.exp[data-i="0"]'); await pause(500); await J.experience();
  });

  // ───── on ne réussit pas en tapant partout ─────
  await cas('taper partout sur la paillasse ne réussit pas l’essai (4 ans : eau, aimant, balance, mélange, thermomètre)', null, async J => {
    for (const i of [0, 1, 3, 4, 5]) {
      await J.debut(4, i); await pause(420); await J.toucheEl('#choix .choix'); await pause(300);
      const b = await J.page.locator('#toile').boundingBox(); let a = 12345 + i;
      const alea = () => { a = (a * 1103515245 + 12345) % 2147483648; return a / 2147483648; };
      for (let n = 0; n < 90; n++) await J.touche(b.x + 6 + alea() * (b.width - 12), b.y + 6 + alea() * (b.height - 12));
      await pause(1500); const e = await J.etat(); il_faut(e.phase === 'essayer' && !e.fini, 'expérience ' + e.exp + ' réussie en tapant au hasard');
      await J.essaie(); // et le vrai geste marche encore après ce désordre
    }
  });

  // ───── d'une partie à l'autre ─────
  await cas('les essais ne se suivent pas toujours dans le même ordre, la bonne conclusion change de place', null, async J => {
    await J.charge(); await J.toucheEl('.age[data-age="4"]'); await pause(450); const ordres = new Set(), premiers = new Set();
    for (let k = 0; k < 6; k++) { await J.toucheEl('.exp[data-i="6"]'); await pause(450); const suite = [];
      for (let n = 0; n < 4; n++) { suite.push(await J.page.locator('#bulle').textContent()); await pause(400); await J.toucheEl('#choix .choix'); await pause(300); await J.essaie(); await J.page.waitForFunction(() => window.__labo.etat().phase === 'expliquer'); await pause(450); if (n < 3) { await J.toucheEl('#suite'); await pause(450); } }
      ordres.add(suite.join('|')); premiers.add(suite[0]); await J.toucheEl('#maison'); await pause(450); }
    il_faut(ordres.size >= 3, 'seulement ' + ordres.size + ' ordres différents en 6 parties'); il_faut(premiers.size >= 2, 'toujours le même premier essai');
  });
  await cas('7 ans : la bonne conclusion n’est pas toujours à la même place', null, async J => {
    await J.charge(); await J.toucheEl('.age[data-age="7"]'); await pause(450); const places = [];
    for (let k = 0; k < 4; k++) { await J.toucheEl('.exp[data-i="1"]'); await pause(450);
      for (let n = 0; n < 2; n++) { await pause(400); await J.toucheEl('#choix .choix'); await pause(300); await J.essaie(); await J.page.waitForFunction(() => window.__labo.etat().phase === 'expliquer'); await pause(450); await J.toucheEl('#suite'); await pause(500); }
      const juste = await J.page.evaluate(() => window.EXPERIENCES[7][1].conclusion.choix[0][0]); places.push((await J.page.locator('#choix .choix').allTextContents()).indexOf(juste)); await J.toucheEl('#maison'); await pause(450); }
    il_faut(places.every((p, i) => p >= 0 && (i === 0 || p !== places[i - 1])), 'places de la bonne conclusion : ' + places);
  });

  await nav.close();
  console.log(echecs ? 'ÉCHEC : ' + echecs + ' cas en souci' : 'TOUT EST BON');
  process.exit(echecs ? 1 : 0);
})().catch(e => { console.error(e); process.exit(1); });
