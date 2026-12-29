// Joue toutes les enquêtes dans un vrai navigateur : node outils/jouer.js [--captures dossier] [--taille 1180x820] [--url http://…/jeu-foret/]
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
const donnees = (page, age) => page.evaluate(a => window.Foret.ENQUETES[a], age);

// Une enquête, jouée juste. fautes : true pour se tromper d'abord partout où c'est possible.
async function jouer(page, q, age, fautes, capt) {
  const v = n => capt ? voir(page, age + 'ans-' + q.id + '-' + n) : null;
  if (age === '4') {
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

async function partie(page, age, fautes, capt) {
  await page.click('.age[data-age="' + age + '"]'); await page.waitForSelector('#carte:not([hidden])');
  if (capt) await voir(page, age + 'ans-carte');
  const qs = await donnees(page, age);
  await page.click('.enquete.prochaine');
  for (let k = 0; k < qs.length; k++) {
    const q = qs[k]; await attendre(page, id => window.__foret.etat().q === id && !window.__foret.etat().fin, q.id);
    await jouer(page, q, age, fautes, capt);
    if (capt) await voir(page, age + 'ans-' + q.id + '-page');
    const finSaison = k === qs.length - 1 || qs[k + 1].saison !== q.saison;
    await page.click('#fin-suite', { force: true });
    if (finSaison) {
      await page.waitForSelector('.finale'); if (capt) await voir(page, age + 'ans-fin-' + q.saison);
      if (page.sansPaquet !== 'libre') note(await page.locator('#lien-paquet').count() === (page.sansPaquet ? 0 : 1), age + ' ans, ' + q.saison + ' : paquet de cartes ' + (page.sansPaquet ? 'non annoncé' : 'offert'));
      await page.click('#fin-suite', { force: true });
    }
  }
  await page.waitForSelector('#carte:not([hidden])'); await page.waitForTimeout(300);
  note(await page.locator('.enquete.faite').count() === qs.length, age + ' ans : les ' + qs.length + ' enquêtes sont marquées résolues');
  if (capt) await voir(page, age + 'ans-carte-finie');
  await page.click('#btn-carnet'); await page.waitForSelector('#carnet:not([hidden])');
  const n = await page.locator('.vignette-carnet').count();
  note(await page.locator('.vignette-carnet.trouvee').count() === n, age + ' ans : le carnet est complet (' + n + ' animaux)');
  if (capt) await voir(page, age + 'ans-carnet');
  for (let i = 0; i < n; i++) { await page.click('.vignette-carnet >> nth=' + i); await page.waitForSelector('#retour-carnet'); if (capt && (i < 2 || age === '7')) await voir(page, age + 'ans-carnet-fiche-' + i); await page.click('#retour-carnet'); }
  await page.waitForTimeout(900); await page.click('#fermer-carnet');   // le carnet arrive en glissant : un clic forcé trop tôt manquerait la croix
  await page.waitForSelector('#carnet', { state: 'hidden' });
}

// L'enfant pressé : il se trompe partout, tape en rafale, lâche les cartes n'importe où, s'en va et revient.
async function enfant(nav) {
  const taille = [1024, 768]; let page = await ouvrir(nav, taille); CAPT_ON = false;
  // 4 ans : toutes les cachettes en rafale, puis toutes les images en rafale : rien ne se gagne au hasard
  await page.click('.age[data-age="4"]'); await page.click('.enquete.prochaine');
  let qs = await donnees(page, '4');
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
  await page.click('.age[data-age="4"]'); await page.waitForSelector('#carte:not([hidden])');
  note(await page.locator('.enquete.faite').count() === 1 && await page.locator('.enquete.prochaine').getAttribute('data-id') === qs[1].id, 'rechargement en pleine enquête : la progression est gardée, l’enquête reprend au début');
  await voir(page, 'enfant-4ans', taille);
  // 7 ans : toutes les erreurs possibles, partout, sur les dix enquêtes
  await page.click('#btn-carte'); await page.waitForSelector('#accueil:not([hidden])');
  await partie(page, '7', true, false); await voir(page, 'enfant-7ans-fautes', taille);
  // deux parties de suite ne posent pas les mêmes faux suspects ni le même ordre
  const tirages = new Set(); qs = await donnees(page, '7'); const q0 = qs.find(q => q.type === 'indices');
  for (let t = 0; t < 8; t++) { await page.click('.enquete[data-id="' + q0.id + '"]'); await page.waitForSelector('.indice'); tirages.add(await page.evaluate(() => window.Foret.ENQUETES['7'].find(q => q.type === 'indices').choix.join(','))); await page.click('#btn-carte'); await page.waitForSelector('#carte:not([hidden])'); }
  note(tirages.size >= 3, 'les suspects changent d’une partie à l’autre (' + tirages.size + ' tirages différents sur 8)');
  await page.context().close();
  // 4 ans en se trompant partout, jusqu'au bout
  page = await ouvrir(nav, taille); await partie(page, '4', true, false); await voir(page, 'enfant-4ans-fautes', taille); await page.context().close();
  // anciennes sauvegardes : abîmée, d'un autre format, ou d'une version où tout était fait
  for (const [nom, v, faites] of [['abîmée', '{"fait":', 0], ['tableau', '[1,2,3]', 0], ['mauvais types', '{"muet":"oui","fait":{"4":"x","7":[1]},"saisons":7}', 0], ['partie en cours', '{"muet":true,"age":"4","fait":{"4":{"mesange":1,"inconnue":1},"7":{}},"saisons":{"4":{},"7":{}}}', 1]]) {
    page = await ouvrir(nav, taille, 'try { if (!sessionStorage.getItem("pose")) { localStorage.setItem("' + CLE + '", ' + JSON.stringify(v) + '); sessionStorage.setItem("pose", "1"); } } catch (e) {}');
    await page.click('.age[data-age="4"]'); await page.waitForSelector('#carte:not([hidden])');
    note(await page.locator('.enquete.faite').count() === faites, 'sauvegarde ' + nom + ' : le jeu démarre, ' + faites + ' enquête(s) gardée(s)');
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
    await partie(page, '4', false, false); await page.click('#btn-carte'); await page.waitForSelector('#accueil:not([hidden])'); await partie(page, '7', false, false);
    await voir(page, 'pauvre-' + nom, taille); note(true, nom + ' : les deux parties vont au bout'); await page.context().close();
  }
  CAPT_ON = true; console.log('l’appareil pauvre : fait');
}

(async () => {
  const nav = await chromium.launch();
  for (const taille of TAILLES) {
    const page = await ouvrir(nav, taille);
    await voir(page, 'accueil');
    for (const age of ['4', '7']) { await partie(page, age, false, true); await page.click('#btn-carte'); await page.waitForSelector('#accueil:not([hidden])'); }
    const album = await page.evaluate(() => [localStorage.getItem('cartes-album-4'), localStorage.getItem('cartes-album-7')]);
    note(/"paquets":4/.test(album[0]) && /"paquets":4/.test(album[1]), 'quatre paquets par âge dans l’album : ' + album.join(' '));
    console.log(taille.join('×') + ' : deux parties complètes');
    await page.context().close();
  }
  if (!arg('taille') || arg('enfant')) { await enfant(nav); await pauvre(nav); }
  console.log(controles + ' contrôles, ' + soucis + ' souci(s)');
  await nav.close(); process.exit(soucis ? 1 : 0);
})().catch(e => { console.error(e); process.exit(2); });
