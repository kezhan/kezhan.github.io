// Joue toutes les enquêtes dans un vrai navigateur : node outils/jouer.js [--captures dossier] [--taille 1180x820] [--url http://…/jeu-foret/]
//   [--etapes 0,1] [--missions suivre,carre] [--fautes 1] ; seulement les cas difficiles : --enfant 1 ou --pauvre 1
// Il faut Playwright (npm i playwright, ou celui de la machine). Sans --url, la page est ouverte depuis le disque.
// 1) un joueur appliqué, aux deux âges, des quatre saisons jusqu'au carnet complet, à chaque taille d'écran ;
// 2) un enfant pressé (erreurs, touches en rafale, glisser-lâcher raté, retour à la carte et rechargement en pleine enquête) ;
// 3) un appareil pauvre (mémoire interdite ou pleine, pas de voix, pas de paquet de cartes).
// À chaque écran : pas d'erreur JavaScript, rien hors de l'écran, pas de cible de moins de 44 px, pas de texte coupé.
'use strict';
const path = require('path'), fs = require('fs');
const { chromium } = require('playwright');
const CLE = 'jeu-foret-v1';
const arg = n => { const i = process.argv.indexOf('--' + n); return i > 0 ? process.argv[i + 1] : ''; };
const URL0 = arg('url') || 'file://' + path.resolve(__dirname, '..', 'index.html');
const CAPT = arg('captures'), TAILLES = (arg('taille') || '1180x820,1024x768,820x1180,390x844,844x390').split(',').map(t => t.split('x').map(Number));
let soucis = 0, controles = 0, nCapt = 0, CAPT_ON = true;
const note = (ok, quoi) => { controles++; if (!ok) { soucis++; console.log('  SOUCI ' + quoi); } };

const AUDIT = () => {
  const W = innerWidth, H = innerHeight, pb = [];
  const vu = e => { if (e.closest('[hidden]')) return false; const s = getComputedStyle(e), r = e.getBoundingClientRect(); return s.visibility !== 'hidden' && s.display !== 'none' && +s.opacity > 0.05 && r.width > 0 && r.height > 0; };
  const nom = e => (e.id ? '#' + e.id : e.tagName.toLowerCase() + '.' + String(e.getAttribute('class') || '').trim().split(/\s+/).join('.')) + ' « ' + (e.getAttribute('aria-label') || e.textContent || '').trim().slice(0, 28) + ' »';
  const dessus = document.querySelector('#carnet:not([hidden])') || document.querySelector('#fin:not([hidden])');
  document.querySelectorAll('button, a[href], [role=button]').forEach(e => {
    if (!vu(e) || (dessus && !dessus.contains(e))) return; const r = e.getBoundingClientRect();
    if (!e.disabled && (r.width < 43.5 || r.height < 43.5)) pb.push('cible de ' + Math.round(r.width) + '×' + Math.round(r.height) + ' : ' + nom(e));
    if (r.left < -1 || r.top < -1 || r.right > W + 1 || r.bottom > H + 1) { const p = e.closest('.fin-dedans, .carnet-dedans, main, .scene'); if (!(p && /auto|scroll/.test(getComputedStyle(p).overflowY))) pb.push('hors écran : ' + nom(e)); }
  });
  document.querySelectorAll('p, h1, h2, h3, h4, b, small, li, button span, .choix-nom, .option-nom, .carte-animal span').forEach(e => {
    if (!vu(e) || (dessus && !dessus.contains(e))) return; const s = getComputedStyle(e);
    if ((e.scrollWidth > e.clientWidth + 2 && s.overflowX !== 'visible') || (e.scrollHeight > e.clientHeight + 2 && s.overflowY !== 'visible' && s.overflowY !== 'auto')) pb.push('texte coupé : ' + nom(e));
    const r = e.getBoundingClientRect(); if (e.children.length === 0 && e.textContent.trim() && (r.left < -1 || r.right > W + 1)) pb.push('texte hors écran : ' + nom(e));
  });
  if (document.documentElement.scrollWidth > W + 1) pb.push('la page déborde en largeur');
  return pb;
};

async function ouvrir(nav, taille, prep, sansPaquet) {
  const ctx = await nav.newContext({ viewport: { width: taille[0], height: taille[1] }, hasTouch: taille[0] < 900, locale: 'fr-FR' });
  if (prep) await ctx.addInitScript(prep);
  const page = await ctx.newPage(); page.fautes = [];
  if (sansPaquet) await page.route('**/cartes/paquet.js', r => r.abort());
  const clic = page.click.bind(page); page.click = (s, o) => clic(s, Object.assign({ force: true }, o));   // les boutons qui battent ne sont jamais « stables »
  page.on('pageerror', e => page.fautes.push(String(e)));
  page.on('console', m => { if (m.type() === 'error' && !/fonts\.g|ERR_|Failed to load/.test(m.text())) page.fautes.push(m.text()); });
  await page.goto(URL0); await page.waitForSelector('.age');
  return page;
}
async function voir(page, nomEcran, taille) {
  taille = taille || [page.viewportSize().width, page.viewportSize().height];
  await page.waitForTimeout(CAPT ? 1100 : 300);
  const pb = await page.evaluate(AUDIT);
  note(!pb.length, taille.join('×') + ' ' + nomEcran + ' : ' + pb.join(' ; '));
  note(!page.fautes.length, nomEcran + ' : erreur JavaScript ' + page.fautes.join(' | ')); page.fautes = [];
  if (CAPT && CAPT_ON) { fs.mkdirSync(CAPT, { recursive: true }); await page.screenshot({ path: path.join(CAPT, taille.join('x') + '-' + String(++nCapt).padStart(3, '0') + '-' + nomEcran.replace(/[^a-z0-9]+/gi, '_') + '.png') }); }
}
const etat = page => page.evaluate(() => window.__foret.etat());
const attendre = (page, f, a) => page.waitForFunction(f, a, { timeout: 20000 });
const donnees = (page, e) => page.evaluate(e => window.Foret.ETAPES[e].enquetes, e);
const ETAPES = (arg('etapes') || '0,1,2,3,4,5').split(',').map(Number), SEULE = arg('missions').split(',').filter(Boolean), SERIE = ['4', '4', '7', '7', '9', '9'];
// les enquêtes où l'on agit : le robot lit dans la page où il en est, et fait le geste, avec une erreur d'abord si fautes
const essai = async page => (await etat(page)).essai;
async function regle(page, v, fautes, n) {
  await attendre(page, () => window.__foret.etat().essai.etape === 'regler'); await v('nombre-' + n); let e = await essai(page);
  const va = async (x) => { let r = x - +(await page.locator('.valeur').textContent()); for (const p of e.pas.slice().sort((a, b) => b - a)) while (Math.abs(r) >= p) { await page.click('.cran[data-p="' + (r > 0 ? p : -p) + '"]'); r -= Math.sign(r) * p; } };
  if (fautes) { for (let t = 0; t < 2; t++) { await va(e.bon + 1 + t); await page.click('.valider-geste'); await page.waitForTimeout(1000); } note((await essai(page)).etape === 'regler' && await page.locator('.mot.aide').count() === 1, 'nombre faux : refusé et expliqué'); await v('nombre-' + n + '-aide'); }
  await va(e.bon); await page.click('.valider-geste'); await attendre(page, () => window.__foret.etat().essai.etape === 'juste'); await v('nombre-' + n + '-juste'); await page.click('.suite-geste');
}
async function geste(page, q, fautes, v) {
  const g = q.geste, T = ms => page.waitForTimeout(ms);
  if (g === 'lit') {
    await attendre(page, () => window.__foret.etat().essai.etape === 'lit'); await v('lit');
    const f = await page.locator('.feuille-lit').first().boundingBox(), t = await page.locator('.lit-tas').boundingBox(); await page.mouse.move(f.x + f.width / 2, f.y + f.height / 2); await page.mouse.down(); await page.mouse.move(t.x + t.width / 2, t.y + t.height / 2, { steps: 8 }); await page.mouse.up(); await T(700);
    note((await essai(page)).reste === q.feuilles - 1, 'la feuille glissée jusqu’au lit est prise');
    for (let n = q.feuilles - 1; n > 0; n--) { await page.locator('.feuille-lit:not([disabled])').first().click({ force: true }); await T(120); if (n === 4) await v('lit-moitie'); }
    await attendre(page, () => window.__foret.etat().essai.etape === 'dort'); await T(1300); await v('dort'); if (fautes) await page.click('.lit-bete');
    await attendre(page, () => window.__foret.etat().essai.etape === 'nuages'); await T(900); await v('nuages'); for (let i = 0; i < 3; i++) { await page.locator('.nuage-lit:not([disabled])').last().click({ force: true }); await T(200); }
    await attendre(page, () => window.__foret.etat().essai.etape === 'reveil'); await T(1500); await v('reveil');
  } else if (g === 'cachettes') {
    const coin = i => page.click('.coin[data-i="' + i + '"]'); await v('cacher'); if (fautes) { await coin(0); await T(600); await coin(0); await T(300); note(await page.locator('.mot.aide').count() === 1, 'deux noisettes au même endroit : refusé'); await v('cacher-aide'); }
    for (const i of [0, 2, 3, 5, 6, 7].slice(fautes ? 1 : 0)) { await coin(i); await T(150); } await v('cachees');
    await attendre(page, () => window.__foret.etat().essai.etape === 'chercher'); await T(800); let e = await essai(page); await v('hiver');
    if (fautes) { await coin(1); await T(700); await coin(4); await T(700); await v('chercher-aide'); }
    for (const i of e.pris.slice(0, e.M)) { await coin(i); await T(700); }
    await attendre(page, () => window.__foret.etat().essai.etape === 'compter'); await T(700); await v('pousses'); for (const i of e.pris.slice(e.M)) { await coin(i); await T(200); } await page.waitForSelector('.suite-geste'); await v('compte'); await page.click('.suite-geste');
  } else if (g === 'suivre') {
    for (let t = 0; t < 2; t++) { for (let k = 0; k < 5; k++) { await attendre(page, a => { const e = window.__foret.etat().essai; return e.etape === 'suivre' && e.tour === a[0] && e.k === a[1]; }, [t, k]); await T(350); const e = await essai(page); if (k === 0 || k === 4) await v('piste-' + t + k); if (fautes && k < 2) { await page.click('.trace[data-c="' + k + '"][data-r="' + (e.bon + 1) % 3 + '"]'); await T(300); note((await essai(page)).k === k, 'mauvaise trace : on n’avance pas'); await v('piste-aide-' + t + k); await T(800); } await page.click('.trace[data-c="' + k + '"][data-r="' + e.bon + '"]'); } await page.waitForSelector('.suite-geste'); await v('arrivee-' + t); await page.click('.suite-geste'); }
  } else if (g === 'carre') {
    await v('carre'); if (fautes) { await page.click('.bac-pattes[data-n="6"]'); await T(300); }
    for (let i = 0; i < 9; i++) { await attendre(page, n => { const e = window.__foret.etat().essai; return e.etape === 'carre' && !e.main && e.reste === n; }, 9 - i); await page.click('.couvert[data-i="' + i + '"]'); await T(300); const e = await essai(page); if (i === 0) await v('soulevee'); if (!e.main) continue; if (e.connue) continue; if (fautes && i < 3) { for (let t = 0; t < 2; t++) { await page.click('.bac-pattes[data-n="' + (e.n === 6 ? 8 : 6) + '"]'); await T(1000); } await v('carre-aide-' + i); } await page.click('.bac-pattes[data-n="' + e.n + '"]'); await T(150); }
    await v('carre-fini'); await regle(page, v, fautes, 1); await attendre(page, () => window.__foret.etat().essai.etape === 'regler'); await regle(page, v, fautes, 2);
  } else if (g === 'pelote') {
    await v('pelote'); let premier = 1; for (;;) { await attendre(page, () => { const e = window.__foret.etat().essai; return e.etape !== 'pelote' || !e.main; }); let e = await essai(page); if (e.etape !== 'pelote' || !e.reste) break; await page.click('.la-pelote'); await T(250); e = await essai(page); if (!e.main || e.connue) continue; if (premier) await v('os'); if (fautes) { for (let t = 0; t < 2; t++) { await page.click('.bac-os[data-k="' + (e.main === 'cote' ? 'crane' : 'cote') + '"]'); await T(1000); } if (premier) await v('os-aide'); } premier = 0; await page.click('.bac-os[data-k="' + e.main + '"]'); }
    await v('os-ranges'); await regle(page, v, fautes, 1); await regle(page, v, fautes, 2);
  } else if (g === 'hauteur') {
    await v('hauteur'); if (fautes) { const e = await essai(page); await page.click('.valider-geste'); await T(1000); note((await essai(page)).etape === 'hauteur' && e.d !== e.bon, 'mal aligné : refusé'); await v('hauteur-aide'); const b = await page.locator('.vue').boundingBox(); await page.mouse.move(b.x + b.width * .6, b.y + b.height * .6); await page.mouse.down(); await page.mouse.move(b.x + b.width * .5, b.y + b.height * .6, { steps: 5 }); await page.mouse.up(); note((await essai(page)).d === 7, 'le doigt déplace l’enfant : ' + (await essai(page)).d + ' m'); }
    for (;;) { const e = await essai(page); if (e.d === e.bon) break; await page.click('.cran[data-p="' + (e.d < e.bon ? 1 : -1) + '"]'); } await page.click('.valider-geste'); await attendre(page, () => window.__foret.etat().essai.etape === 'juste'); await v('hauteur-juste'); await page.click('.suite-geste'); await regle(page, v, fautes, 1); await regle(page, v, fautes, 2);
  }
  await attendre(page, () => window.__foret.etat().fin && !!document.querySelector('#fin-suite'));
}
async function grand(page, q, fautes, v) {
  for (let k = 0; ; k++) {
    await attendre(page, k => { const s = window.__foret.etat(); return s.fin || s.essai.etape === 'grand' && s.essai.i === k && !s.essai.fini; }, k); const s = await etat(page); if (s.fin) break; const e = s.essai, t = x => String(x).replace(/\u00a0/g, ' ');
    if (k < 2 || k > 5) await v('q' + (k + 1));
    if (e.r === 'choix') { const clic = async j => page.evaluate(o => { [...document.querySelectorAll('.rep9')].find(x => !x.disabled && (x.textContent.replace(/\u00a0/g, ' ') === o.b) === o.j).click(); }, { b: t(e.bon), j }); if (fautes && !k) { await clic(false); await page.waitForTimeout(1100); await v('q-aide'); } await clic(true); }
    else { for (const x of e.bon) await page.click('.noeud[data-n="' + x + '"]'); await page.click('#valider9'); }
    await page.waitForTimeout(150); if (await page.locator('#suite9:not([hidden])').count()) await page.click('#suite9');
  }
}

// Une enquête, jouée juste. fautes : true pour se tromper d'abord partout où c'est possible.
async function jouer(page, q, age, fautes, capt) {
  const v = n => capt ? voir(page, 'etape' + age + '-' + q.id + '-' + n) : null;
  if (q.type === 'geste') return geste(page, q, fautes, v);
  if (q.type === 'grand') return grand(page, q, fautes, v);
  if (age < 2) {
    await attendre(page, () => window.__foret.etat().essai.etape === 'cherche');
    await v('cherche');
    let s = await etat(page);
    if (fautes) for (let i = 0, n = 0; n < 2; i++) if (i !== s.essai.bon) { n++; await page.click('.cachette-bouton[data-i="' + i + '"]'); await page.waitForTimeout(900); }
    if (fautes) await v('cherche-aide');
    await page.click('.cachette-bouton[data-i="' + s.essai.bon + '"]');
    await attendre(page, () => window.__foret.etat().essai.etape === 'associe');
    await v('associe');
    if (fautes) {
      const faux = await page.locator('.option:not([data-o="' + q.bon + '"])').first().getAttribute('data-o');
      await page.click('.option[data-o="' + faux + '"]'); await page.waitForTimeout(300);
      note((await page.evaluate(() => document.querySelector('#consigne-txt').textContent)).replace(/\u00a0/g, ' ').startsWith(q.autres[faux]), q.id + ' : l’erreur « ' + faux + ' » est expliquée');
      await page.click('.option[data-o="' + q.bon + '"]'); await page.waitForTimeout(400);   // trop tôt : la pause après l'erreur ne laisse pas passer
      note((await etat(page)).essai.etape === 'associe' && !(await etat(page)).fin, q.id + ' : pas de réponse au hasard pendant l’explication');
      await v('associe-aide'); await page.waitForTimeout(1500);
    }
    await page.click('.option[data-o="' + q.bon + '"]');
  } else if (q.type === 'empreintes' || q.type === 'indices') {
    if (q.type === 'empreintes') { await v('piste'); await page.click('#piste'); await page.waitForSelector('.choix'); }
    else for (let i = 0; i < q.indices.length; i++) { await page.click('.indice[data-i="' + i + '"]'); await page.waitForTimeout(150); }
    await v('observer');
    if (fautes) {
      const faux = await page.locator('.choix:not([data-a="' + q.animal + '"])').first().getAttribute('data-a');
      await page.click('.choix[data-a="' + faux + '"]'); await page.waitForTimeout(500);
      note((await page.evaluate(() => document.querySelector('#scene').textContent)).includes(q.pourquoi[faux]), q.id + ' : le faux suspect « ' + faux + ' » est expliqué');
      await v('comparer'); await page.waitForTimeout(1500);
    }
    await page.click('.choix[data-a="' + q.animal + '"]');
  } else if (q.type === 'tri') {
    await v('tri');
    for (const c of q.cartes) {
      if (fautes && c === q.cartes[0]) { const autre = q.bacs.find(b => b.id !== c.bac).id; await page.click('.carte-animal[data-a="' + c.a + '"]'); await page.click('.bac[data-b="' + autre + '"]'); await page.waitForTimeout(700); await v('tri-aide'); await page.waitForTimeout(1300); }
      await page.click('#rang .carte-animal[data-a="' + c.a + '"]'); await page.click('.bac[data-b="' + c.bac + '"]', { position: { x: 30, y: 20 } }); await page.waitForTimeout(250);
    }
    await v('tri-fini');
  } else if (q.type === 'chaine') {
    await v('chaine');
    if (fautes) { await page.click('#rang .carte-animal[data-m="' + q.maillons[2] + '"]'); await page.click('.maillon[data-i="0"]'); await page.waitForTimeout(700); await v('chaine-aide'); await page.waitForTimeout(1300); }
    for (let i = 0; i < q.maillons.length; i++) { await page.click('#rang .carte-animal[data-m="' + q.maillons[i] + '"]'); await page.click('.maillon[data-i="' + i + '"]'); await page.waitForTimeout(250); }
  } else throw new Error('type inconnu ' + q.type);
  await attendre(page, () => window.__foret.etat().fin && !!document.querySelector('#fin-suite'));
}

const entrer = async (page, e) => { if (await page.locator('#accueil:not([hidden])').count()) await page.click('.age[data-age="' + (await page.evaluate(() => document.documentElement.getAttribute('data-palier')) || '4') + '"]'); await page.waitForSelector('#carte:not([hidden])'); await page.click('.marche[data-e="' + e + '"]'); await page.waitForTimeout(150); note((await etat(page)).marche === e, 'étape ' + e + ' ouverte'); };
async function partie(page, age, fautes, capt) {
  await entrer(page, age);
  if (capt) await voir(page, 'etape' + age + '-carte');
  const tout = await donnees(page, age), qs = SEULE.length ? tout.filter(q => SEULE.includes(q.id)) : tout; if (!qs.length) return;
  await page.click('.enquete[data-id="' + qs[0].id + '"]');
  for (let k = 0; k < qs.length; k++) {
    const q = qs[k]; await attendre(page, id => window.__foret.etat().q === id && !window.__foret.etat().fin, q.id);
    await jouer(page, q, age, fautes, capt);
    if (capt) await voir(page, 'etape' + age + '-' + q.id + '-page');
    if (SEULE.length) { await page.click(await page.locator('#fin-carte').count() ? '#fin-carte' : '#fin-suite', { force: true }); await page.waitForSelector('#carte:not([hidden])'); if (qs[k + 1]) await page.click('.enquete[data-id="' + qs[k + 1].id + '"]'); continue; }
    await page.click('#fin-suite', { force: true });
    if (k === qs.length - 1) {
      await page.waitForSelector('.finale'); if (capt) await voir(page, 'etape' + age + '-fin');
      if (page.sansPaquet !== 'libre') note(await page.locator('#lien-paquet').count() === (page.sansPaquet ? 0 : 1), 'étape ' + age + ' : paquet de cartes ' + (page.sansPaquet ? 'non annoncé' : 'offert'));
      await page.click('#fin-suite', { force: true });
    }
  }
  if (SEULE.length) return;
  await page.waitForSelector('#carte:not([hidden])'); await page.waitForTimeout(300); note((await etat(page)).marche === Math.min(5, age + 1), 'étape ' + age + ' finie : la suivante s’ouvre'); await entrer(page, age);
  note(await page.locator('.enquete.faite').count() === qs.length && await page.locator('.marche.faite[data-e="' + age + '"]').count() === 1, 'étape ' + age + ' : les ' + qs.length + ' enquêtes sont marquées résolues');
  if (capt) await voir(page, 'etape' + age + '-carte-finie');
  await page.click('#btn-carnet'); await page.waitForSelector('#carnet:not([hidden])');
  const n = await page.locator('.vignette-carnet.trouvee').count(), voulus = new Set(qs.map(q => q.animal)).size; note(n >= voulus, 'étape ' + age + ' : ' + n + ' animaux dans le carnet');
  if (capt) await voir(page, 'etape' + age + '-carnet');
  for (let i = 0; i < n; i++) { await page.click('.vignette-carnet.trouvee >> nth=' + i); await page.waitForSelector('#retour-carnet'); if (capt && (i < 2 || age === 2)) await voir(page, 'etape' + age + '-carnet-fiche-' + i); await page.click('#retour-carnet'); }
  await page.waitForTimeout(900); await page.click('#fermer-carnet');   // le carnet arrive en glissant : un clic forcé trop tôt manquerait la croix
  await page.waitForSelector('#carnet', { state: 'hidden' });
}

// L'enfant pressé : il se trompe partout, tape en rafale, lâche les cartes n'importe où, s'en va et revient.
async function enfant(nav) {
  const taille = [1024, 768]; let page = await ouvrir(nav, taille); CAPT_ON = false;
  // 4 ans : toutes les cachettes en rafale, puis toutes les images en rafale : rien ne se gagne au hasard
  await entrer(page, 1); await page.click('.enquete.prochaine');
  let qs = await donnees(page, 1);
  await attendre(page, () => window.__foret.etat().essai.etape === 'cherche');
  for (let t = 0; t < 3; t++) for (let i = 0; i < 6; i++) await page.click('.cachette-bouton[data-i="' + i + '"]', { noWaitAfter: true, timeout: 500 }).catch(() => {});
  await page.waitForTimeout(300);
  note(await page.locator('.cachette-bouton.vide, .cachette-bouton.trouve, .cachette-bouton.fouille').count() <= 2, 'cachettes en rafale : une seule fouillée à la fois');
  let s = await etat(page); await page.waitForTimeout(800);
  if (!await page.locator('.cachette-bouton.trouve').count()) await page.click('.cachette-bouton[data-i="' + s.essai.bon + '"]');
  await attendre(page, () => window.__foret.etat().essai.etape === 'associe');
  const bon = qs[0].bon, faux = await page.locator('.option:not([data-o="' + bon + '"])').first().getAttribute('data-o');
  await page.click('.option[data-o="' + faux + '"]');
  for (let t = 0; t < 6; t++) await page.click('.option[data-o="' + bon + '"]', { timeout: 500 }).catch(() => {});
  note(!(await etat(page)).fin && !await page.locator('.option.juste').count(), 'images en rafale après une erreur : la bonne réponse n’est pas prise pendant l’explication');
  // le doigt qui glisse : l'animal lâché dans le vide revient à sa place, lâché sur le bon abri il est accepté
  await page.waitForTimeout(2000);
  const h = await page.locator('#heros').boundingBox();
  await page.mouse.move(h.x + h.width / 2, h.y + h.height / 2); await page.mouse.down(); await page.mouse.move(h.x + 5, h.y - 30, { steps: 6 }); await page.mouse.up(); await page.waitForTimeout(400);
  note(!(await etat(page)).fin && (await page.locator('#heros').getAttribute('style') || '').indexOf('translate') < 0, 'animal lâché à côté : il revient, rien n’est validé');
  const o = await page.locator('.option[data-o="' + bon + '"]').boundingBox();
  await page.mouse.move(h.x + h.width / 2, h.y + h.height / 2); await page.mouse.down(); await page.mouse.move(o.x + o.width / 2, o.y + o.height / 2, { steps: 10 }); await page.mouse.up();
  await attendre(page, () => window.__foret.etat().fin && !!document.querySelector('#fin-suite'));
  note(true, 'animal glissé jusqu’à la bonne image : accepté');
  for (let t = 0; t < 5; t++) await page.click('#fin-suite', { timeout: 400 }).catch(() => {});   // « suivant » en rafale : une seule enquête d'avance
  await page.waitForTimeout(500); s = await etat(page);
  note(s.q === qs[1].id && !s.fin, '« suivant » en rafale : on passe à l’enquête suivante, pas plus loin (' + s.q + ')');
  // retour à la carte en pleine enquête, puis rechargement en pleine enquête
  await page.waitForTimeout(700); await page.click('#btn-carte'); await page.waitForSelector('#carte:not([hidden])'); await page.waitForTimeout(3500);
  s = await etat(page);
  note(s.ecran === 'carte' && !s.fin && await page.locator('.enquete.faite').count() === 1, 'retour à la carte en pleine enquête : rien ne continue derrière, une enquête gardée');
  await page.click('.enquete.prochaine'); await page.waitForTimeout(500); await page.reload(); await page.waitForSelector('.age');
  await entrer(page, 1);
  note(await page.locator('.enquete.faite').count() === 1 && await page.locator('.enquete.prochaine').getAttribute('data-id') === qs[1].id, 'rechargement en pleine enquête : la progression est gardée, l’enquête reprend au début');
  await voir(page, 'enfant-4ans', taille);
  // toutes les erreurs possibles, partout, à chaque étape
  for (const e of ETAPES) await partie(page, e, true, false); await voir(page, 'enfant-fautes', taille);
  // deux parties de suite ne posent pas les mêmes faux suspects ni le même ordre
  const tirages = new Set(); await entrer(page, 3); qs = await donnees(page, 3); const q0 = qs.find(q => q.type === 'indices');
  for (let t = 0; t < 8; t++) { await page.click('.enquete[data-id="' + q0.id + '"]'); await page.waitForSelector('.indice'); tirages.add(await page.evaluate(() => window.Foret.ENQUETES['7'].find(q => q.type === 'indices').choix.join(','))); await page.click('#btn-carte'); await page.waitForSelector('#carte:not([hidden])'); }
  note(tirages.size >= 3, 'les suspects changent d’une partie à l’autre (' + tirages.size + ' tirages différents sur 8)');
  // on recharge : tout est gardé, à chaque étape
  await page.reload(); await page.waitForSelector('.age'); for (const e of ETAPES) { await entrer(page, e); note(await page.locator('.enquete:not(.faite)').count() === 0, 'après rechargement, l’étape ' + e + ' est toujours finie'); }
  await page.context().close();
  // anciennes sauvegardes : abîmée, d'un autre format, ou d'une version où tout était fait
  for (const [nom, v, faites] of [['abîmée', '{"fait":', 0], ['tableau', '[1,2,3]', 0], ['mauvais types', '{"muet":"oui","fait":{"4":"x","7":[1]},"saisons":7}', 0], ['partie en cours', '{"muet":true,"age":"4","fait":{"4":{"mesange":1,"inconnue":1},"7":{}},"saisons":{"4":{},"7":{}}}', 1], ['d’avant les étapes', '{"muet":true,"age":"9","fait":{"4":{"mesange":1,"grenouille":1,"lapin":1,"renard":1,"pic":1,"ecureuil":1,"herisson":1,"chouette":1,"chevreuil":1,"blaireau":1},"7":{"lapin":1},"9":{"cle-arbres":1}},"saisons":{"4":{"printemps":1,"ete":1,"automne":1,"hiver":1},"7":{}}}', 6]]) {
    page = await ouvrir(nav, taille, 'try { if (!sessionStorage.getItem("pose")) { localStorage.setItem("' + CLE + '", ' + JSON.stringify(v) + '); sessionStorage.setItem("pose", "1"); } } catch (e) {}');
    await entrer(page, 1);
    note(await page.locator('.enquete.faite').count() === faites, 'sauvegarde ' + nom + ' : le jeu démarre, ' + faites + ' enquête(s) gardée(s)');
    if (faites === 6) { const vus = []; for (const e of [0, 2, 4]) { await entrer(page, e); vus.push(await page.locator('.enquete.faite').count()); } note(vus.join() === '4,1,1', 'sauvegarde d’avant les étapes : ' + vus); }
    await voir(page, 'sauvegarde-' + nom, taille); await page.context().close();
  }
  CAPT_ON = true; console.log('l’enfant pressé : fait');
}

// L'appareil pauvre : pas de mémoire, mémoire pleine, pas de voix ni de son, pas de paquet de cartes.
async function pauvre(nav) {
  const taille = [1024, 768]; CAPT_ON = false;
  const cas = [
    ['mémoire interdite', 'Object.defineProperty(window, "localStorage", { get() { throw new Error("interdit"); } });', false],
    ['mémoire pleine', 'Storage.prototype.setItem = function () { throw new DOMException("plein", "QuotaExceededError"); };', false],
    ['ni voix ni son', 'delete window.speechSynthesis; try { delete Window.prototype.speechSynthesis; } catch (e) {} window.SpeechSynthesisUtterance = undefined; window.AudioContext = undefined; window.webkitAudioContext = undefined;', false],
    ['sans paquet de cartes', '', true]
  ];
  for (const [nom, prep, sansPaquet] of cas) {
    const page = await ouvrir(nav, taille, prep || undefined, sansPaquet); page.sansPaquet = sansPaquet ? true : nom.startsWith('mémoire') ? 'libre' : false;
    for (const e of ETAPES) await partie(page, e, false, false);
    await voir(page, 'pauvre-' + nom, taille); note(true, nom + ' : les étapes vont au bout'); await page.context().close();
  }
  CAPT_ON = true; console.log('l’appareil pauvre : fait');
}

(async () => {
  const nav = await chromium.launch();
  if (!arg('enfant') && !arg('pauvre')) for (const taille of TAILLES) {
    const page = await ouvrir(nav, taille); await voir(page, 'accueil');
    for (const e of ETAPES) await partie(page, e, !!arg('fautes'), true);
    if (!SEULE.length) { const album = await page.evaluate(() => ['4', '7'].map(a => (JSON.parse(localStorage.getItem('cartes-album-' + a) || '{}').paquets || 0))); note(album[0] === ETAPES.filter(e => e < 2).length && album[1] === ETAPES.filter(e => e > 1).length, 'un paquet par étape dans l’album : ' + album); }
    console.log(taille.join('×') + ' : étapes ' + ETAPES + ' jouées'); await page.context().close();
  }
  if (!arg('taille') || arg('enfant')) await enfant(nav);
  if (!arg('taille') || arg('pauvre')) await pauvre(nav);
  console.log(controles + ' contrôles, ' + soucis + ' souci(s)');
  await nav.close(); process.exit(soucis ? 1 : 0);
})().catch(e => { console.error(e); process.exit(2); });
