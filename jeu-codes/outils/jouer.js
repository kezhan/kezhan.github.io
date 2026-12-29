// Joue toutes les enquêtes dans un vrai navigateur : node outils/jouer.js [--captures dossier] [--taille 1180x820] [--url http://…/jeu-codes/]
// Il faut Playwright (npm i playwright, ou celui de la machine). Sans --url, la page est ouverte depuis le disque.
// Trois passes : 1) un joueur appliqué, aux deux âges, jusqu'à la carte d'agent ; 2) un enfant pressé (erreurs, touches
// en rafale, retour au tableau et rechargement en pleine enquête) ; 3) un appareil pauvre (mémoire interdite ou pleine,
// pas de voix, pas de paquet de cartes). À chaque écran : pas d'erreur JavaScript, rien hors de l'écran, pas de cible
// de moins de 44 px (29 px pour les touches de la feuille sur un téléphone), pas de texte coupé.
'use strict';
const path = require('path'), fs = require('fs');
const { chromium } = require('playwright');
const arg = n => { const i = process.argv.indexOf('--' + n); return i > 0 ? process.argv[i + 1] : ''; };
const URL0 = arg('url') || 'file://' + path.resolve(__dirname, '..', 'index.html');
const CAPT = arg('captures'), TAILLES = (arg('taille') || '1180x820,1024x768,820x1180,390x844,844x390').split(',').map(t => t.split('x').map(Number));
let soucis = 0, controles = 0;
const note = (ok, quoi) => { controles++; if (!ok) { soucis++; console.log('  SOUCI ' + quoi); } };

// un bouton par son nom français, même quand la page est montrée dans une autre langue (data-fr garde le nom d'origine)
// le texte lu par la page est toujours le français, même quand l’écran est traduit
const choixCode = async (page, z, t) => { const i = await page.locator(z + '.codeChoix').evaluateAll((l, t) => l.findIndex(b => b.textContent.includes(t)), t); await page.locator(z + '.codeChoix').nth(i).click(); };
const nomme = n => '[aria-label="' + n + '"], [data-fr="' + n + '"]';

const AUDIT = () => {
  const W = innerWidth, H = innerHeight, pb = [];
  const vu = e => { if (e.closest('[hidden]')) return false; const s = getComputedStyle(e), r = e.getBoundingClientRect(); return s.visibility !== 'hidden' && s.display !== 'none' && +s.opacity > 0.05 && r.width > 0 && r.height > 0; };
  const nom = e => (e.id ? '#' + e.id : e.tagName.toLowerCase() + (e.className && e.className.baseVal === undefined ? '.' + String(e.className).trim().split(/\s+/).join('.') : '')) + ' « ' + (e.getAttribute('aria-label') || e.textContent || '').trim().slice(0, 24) + ' »';
  document.querySelectorAll('button, a[href], [role=button]').forEach(e => {
    if (!vu(e)) return; const r = e.getBoundingClientRect();
    // sur un téléphone (moins de 500 px de côté), les touches de la feuille ne peuvent pas toutes faire 44 px : on exige 29
    const mini = Math.min(W, H) < 500 && e.closest('#feuille') ? 29 : 43.5;
    if (!e.disabled && (r.width < mini || r.height < mini)) pb.push('cible de ' + Math.round(r.width) + '×' + Math.round(r.height) + ' : ' + nom(e));
    if (r.left < -1 || r.top < -1 || r.right > W + 1 || r.bottom > H + 1) pb.push('hors écran : ' + nom(e));
  });
  document.querySelectorAll('p, h1, h2, h3, b, small, li, button, .mot, .message, .secret, #feuille, .outil, .travail').forEach(e => {
    if (!vu(e)) return; const s = getComputedStyle(e);
    if ((e.scrollWidth > e.clientWidth + 2 && s.overflowX !== 'visible') || (e.scrollHeight > e.clientHeight + 2 && s.overflowY !== 'visible' && s.overflowY !== 'auto')) pb.push('contenu coupé : ' + nom(e));
  });
  if (document.documentElement.scrollWidth > W + 1) pb.push('la page déborde en largeur');
  return pb;
};

async function ouvrir(nav, taille, prep) {
  const ctx = await nav.newContext({ viewport: { width: taille[0], height: taille[1] }, hasTouch: taille[0] < 900, locale: 'fr-FR' });
  if (prep) await ctx.addInitScript(prep);
  const page = await ctx.newPage(); page.fautes = [];
  const clic = page.click.bind(page); page.click = (s, o) => clic(s, Object.assign({ force: true }, o));   // les boutons qui battent ne sont jamais « stables »
  page.on('pageerror', e => page.fautes.push(String(e)));
  page.on('console', m => { if (m.type() === 'error' && !/fonts\.g|ERR_|Failed to load/.test(m.text())) page.fautes.push(m.text()); });
  await page.goto(URL0); await page.waitForSelector('.badge');
  return page;
}
let nCapt = 0, CAPT_ON = true;
async function voir(page, nomEcran, taille) {
  await page.waitForTimeout(CAPT ? 1300 : 350);
  const pb = await page.evaluate(AUDIT);
  note(!pb.length, taille.join('×') + ' ' + nomEcran + ' : ' + pb.join(' ; '));
  note(!page.fautes.length, nomEcran + ' : erreur JavaScript ' + page.fautes.join(' | ')); page.fautes = [];
  if (CAPT && CAPT_ON) { fs.mkdirSync(CAPT, { recursive: true }); await page.screenshot({ path: path.join(CAPT, taille.join('x') + '-' + String(++nCapt).padStart(3, '0') + '-' + nomEcran.replace(/[^a-z0-9]+/gi, '_') + '.png') }); }
}
const etat = page => page.evaluate(() => window.__codes.etat());
const attendre = (page, f, a) => page.waitForFunction(f, a, { timeout: 15000 });
const nomG = (page, g) => page.evaluate(g => window.CODES_DONNEES.glyphes[g].n, g);

// Une étape, jouée juste. fautes : nombre d'erreurs voulues d'abord (l'enfant pressé).
async function jouerEtape(page, fautes) {
  const s = await etat(page), d = s.def, z = '#feuille ';
  if (d.type === 'suite') {
    for (const g of d.choix.filter(g => g !== d.reponse).slice(0, fautes)) { await page.click(z + '.plateau button:is(' + nomme(await nomG(page, g)) + ')'); await page.click(z + '.plateau button:is(' + nomme(await nomG(page, g)) + ')', { force: true }).catch(() => {}); await page.waitForTimeout(900); }
    await page.click(z + '.plateau button:is(' + nomme(await nomG(page, d.reponse)) + ')');
  } else if (d.type === 'intrus') {
    for (let k = 0, n = 0; k < d.cartes.length && n < fautes; k++) if (k !== d.reponse) { n++; await page.click(z + '.carteI >> nth=' + k); await page.waitForTimeout(900); }
    await page.click(z + '.carteI >> nth=' + d.reponse);
  } else if (d.type === 'coffre') {
    for (const g of d.code) {
      const faux = d.touches.filter(t => t !== g);
      for (let n = 0; n < fautes; n++) { await page.click(z + '.touche:is(' + nomme(await nomG(page, faux[n % faux.length])) + ')'); await page.waitForTimeout(700); }
      fautes = 0; await page.click(z + '.touche:is(' + nomme(await nomG(page, g)) + ')'); await page.waitForTimeout(120);
    }
  } else if (['symboles', 'cesar', 'morse', 'miroir'].includes(d.type)) {
    for (const c of d.clair.replace(/ /g, '')) {
      for (let n = 0; n < fautes; n++) { await page.keyboard.press(c === 'Q' ? 'W' : 'Q'); await page.waitForTimeout(650); }
      fautes = 0; await page.click(z + '.clavier button:text-is("' + c + '")'); await page.waitForTimeout(40);
    }
  } else if (d.type === 'nombres') {
    for (let n = 0; n < fautes; n++) { await page.click(z + '.pave button:text-is("7")'); await page.click(z + '.pave .vert'); await page.waitForTimeout(500); }
    for (const c of String(d.reponse)) await page.click(z + '.pave button:text-is("' + c + '")');
    await page.click(z + '.pave .vert');
  } else if (d.type === 'deduction') {
    const img = !/^\d$/.test(d.symboles[0]), bouton = async x => z + '.touchesM button' + (img ? ':is(' + nomme(await nomG(page, x)) + ')' : ':text-is("' + x + '")');
    for (let n = 0; n < fautes; n++) { for (const x of d.indices[n % d.indices.length].essai) await page.click(await bouton(x)); await page.click(z + '.essayer'); await page.waitForTimeout(500); }
    for (const x of d.code) { const b = await bouton(x); if (await page.isEnabled(b)) await page.click(b); }
    await page.click(z + '.essayer');
  } else if (d.type === 'ecrire') {
    for (const t of ['Roue', 'Morse', 'Miroir', 'Dessins']) {
      await choixCode(page, z, t);
      if (t === 'Roue') await page.click(z + '.reglage button >> nth=1');
    }
    for (const c of 'BRAVO LES AGENTS SECRETS DU MONDE') { if (c === ' ') await page.click(z + '.clavier .large'); else await page.click(z + '.clavier button:text-is("' + c + '")'); }
    await voir(page, 'ecrire-atelier-plein', [page.viewportSize().width, page.viewportSize().height]);
    for (const t of ['Roue', 'Morse', 'Miroir', 'Dessins']) { await choixCode(page, z, t); await voir(page, 'ecrire-' + t, [page.viewportSize().width, page.viewportSize().height]); }
    await page.click(z + '.clavier .vert'); await page.waitForSelector(z + '.montre');
    await voir(page, 'ecrire-montre', [page.viewportSize().width, page.viewportSize().height]);
    await page.click(z + '.gros-bouton.vert'); await page.waitForSelector(z + '.clavier');
    await voir(page, 'ecrire-deviner', [page.viewportSize().width, page.viewportSize().height]);
    const texte = await page.evaluate(() => [].map.call(document.querySelectorAll('#feuille .cles .cleS'), e => e.textContent.slice(-1)).join(''));
    note(texte.length === 26, 'atelier : la clé des dessins montre les 26 lettres (' + texte.length + ')');
    for (const c of 'BRAVOLESAGENTSSECRETSDUMONDE'.slice(0, await page.evaluate(() => document.querySelectorAll('#feuille .message .case').length))) await page.click(z + '.clavier button:text-is("' + c + '")');
  } else throw new Error('type inconnu : ' + d.type);
}

async function partie(page, age, taille, fautes) {
  await page.click('.badge[data-age="' + age + '"]'); await page.waitForSelector('#tableau:not([hidden])');
  await voir(page, age + 'ans-tableau', taille);
  const n = await page.evaluate(a => window.CODES_DONNEES.enquetes[a].length, age);
  await page.click('.fiche >> nth=0');
  for (let i = 0; i < n; i++) {
    let garde = 0;
    for (;;) {
      await attendre(page, () => document.querySelector('#feuille').children.length > 0 && document.body.dataset.ecran === 'enquete');
      const s = await etat(page); if (s.resolu) break;
      await voir(page, age + 'ans-' + (s.i + 1) + '.' + (s.e + 1) + '-' + s.def.type, taille);
      const avant = s.tour;
      try { await jouerEtape(page, fautes); } catch (e) { console.log('étape', JSON.stringify(s)); throw e; }
      await attendre(page, a => { const s = window.__codes.etat(); return s.resolu || s.tour !== a; }, avant);
      if (++garde > 12) throw new Error('enquête ' + (i + 1) + ' : trop de tours');
    }
    const s = await etat(page); note(s.i === i, age + ' ans : enquête ' + (i + 1) + ' résolue à sa place (' + (s.i + 1) + ')');
    if (i === 0 || i === n - 1) await voir(page, age + 'ans-' + (i + 1) + '-resolu', taille);
    await page.click('#suite', { force: true });
  }
  await page.waitForSelector('#fin:not([hidden])'); await page.waitForTimeout(600);
  await voir(page, age + 'ans-fin', taille);
}


// ---------- 2) l'enfant pressé ----------
async function enfant(nav) {
  const taille = [1024, 768], page = await ouvrir(nav, taille);
  const def11 = async () => { await attendre(page, () => document.querySelector('#feuille').children.length > 0); return (await etat(page)).def; };
  await page.click('.badge[data-age="4"]'); await page.click('.fiche >> nth=0');
  const d0 = await def11();
  // dix appuis en rafale sur la bonne réponse : une seule réussite, on reste dans l'enquête 1
  const bon = '#feuille .plateau button:is(' + nomme(await nomG(page, d0.reponse)) + ')';
  for (let k = 0; k < 10; k++) await page.click(bon, { force: true, noWaitAfter: true }).catch(() => {});
  await attendre(page, t => window.__codes.etat().tour !== t, (await etat(page)).tour);
  let s = await etat(page); note(s.i === 0 && s.e === 1 && !s.encore, 'rafale sur la bonne réponse : on passe à l’étape 2, pas plus loin (' + s.i + '.' + s.e + ')');
  // taper partout très vite : les boutons se reposent après une erreur, deux erreurs au plus en une seconde et demie
  await attendre(page, () => document.querySelector('#feuille').children.length > 0); await page.waitForTimeout(700);
  const faux = (await etat(page)).def.choix.filter(g => g !== s.def.reponse);
  const fin = Date.now() + 1500;
  while (Date.now() < fin) for (const g of faux) await page.click('#feuille .plateau button:is(' + nomme(await nomG(page, g)) + ')', { force: true, timeout: 500 }).catch(() => {});
  s = await etat(page); note(s.fautes <= 2 && !s.resolu, 'taper partout pendant 1,5 s : ' + s.fautes + ' erreur(s) comptée(s), pas plus de 2');
  await voir(page, 'enfant-apres-erreurs', taille);
  // deux erreurs puis la bonne réponse : l'étape se rejoue une fois avec d'autres dessins, puis l'enquête se termine
  await page.waitForTimeout(1300);
  if (s.fautes < 2) { await page.click('#feuille .plateau button:not([disabled]):not(:is(' + nomme(await nomG(page, s.def.reponse)) + '))').catch(() => {}); await page.waitForTimeout(1300); }
  const t0 = (await etat(page)).tour;
  await page.click('#feuille .plateau button:is(' + nomme(await nomG(page, (await etat(page)).def.reponse)) + ')');
  await attendre(page, t => window.__codes.etat().tour !== t || window.__codes.etat().resolu, t0);
  s = await etat(page); note(s.encore && s.i === 0 && s.e === 1 && !s.resolu, 'étape trouvée par élimination : elle se rejoue (encore=' + s.encore + ')');
  await attendre(page, () => document.querySelector('#feuille').children.length > 0); await voir(page, 'enfant-encore-une', taille);
  await jouerEtape(page, 0); await attendre(page, () => window.__codes.etat().resolu);
  // trois appuis en rafale sur « suivant » : on arrive à l'enquête 2, pas à la 4
  for (let k = 0; k < 3; k++) await page.click('#suite', { force: true, noWaitAfter: true }).catch(() => {});
  await attendre(page, () => !window.__codes.etat().resolu); s = await etat(page); note(s.i === 1, 'rafale sur « suivant » : enquête ' + (s.i + 1));
  // retour au tableau en pleine enquête, puis rechargement de la page en pleine enquête
  await page.click('.carteI >> nth=' + (s.def.reponse === 0 ? 1 : 0)); await page.click('#maison'); await page.waitForSelector('#tableau:not([hidden])');
  note(await page.locator('.fiche.ok').count() === 1 && await page.locator('.fiche.prochaine').count() === 1, 'retour au tableau en pleine enquête : 1 fiche résolue, la suivante attend');
  await page.waitForTimeout(1500); note(!(await etat(page)).resolu && await page.isHidden('#enquete'), 'aucune minuterie de l’enquête quittée ne se réveille');
  await page.click('.fiche >> nth=1'); await page.waitForTimeout(400); await page.reload(); await page.waitForSelector('.badge');
  await page.click('.badge[data-age="4"]'); await page.waitForSelector('#tableau:not([hidden])');
  note(await page.locator('.fiche.ok').count() === 1, 'après rechargement en pleine enquête : la progression est là');
  await voir(page, 'enfant-tableau-apres-rechargement', taille);
  await page.context().close();

  // une vieille sauvegarde (avant les séries), une sauvegarde abîmée, une sauvegarde illisible
  for (const [nom, valeur, attendu] of [['ancienne', '{"muet":true,"fait":{"4":[1,1,1],"7":[]}}', 3], ['abîmée', '{"fait":{"4":5,"7":"x"},"serie":null}', 0], ['illisible', 'xx{', 0], ['tableau', '[1,2]', 0]]) {
    const p2 = await ouvrir(nav, taille, v => { if (!sessionStorage.getItem('vu')) { localStorage.setItem('jeu-codes', v); sessionStorage.setItem('vu', '1'); } });
    await p2.evaluate(v => { localStorage.setItem('jeu-codes', v); }, valeur); await p2.reload(); await p2.waitForSelector('.badge');
    await p2.click('.badge[data-age="4"]'); await p2.waitForSelector('#tableau:not([hidden])');
    note(await p2.locator('.fiche.ok').count() === attendu && !p2.fautes.length, 'sauvegarde ' + nom + ' : ' + attendu + ' fiche(s) résolue(s), pas d’erreur ' + p2.fautes.join(' '));
    await p2.click('.fiche.prochaine'); await attendre(p2, () => document.querySelector('#feuille').children.length > 0);
    note((await etat(p2)).serie === 0, 'sauvegarde ' + nom + ' : on reste dans la première série');
    await p2.context().close();
  }

  // une série finie : « Nouvelles enquêtes » en propose d'autres, et un rechargement redonne les mêmes
  const p3 = await ouvrir(nav, taille);
  await p3.evaluate(() => localStorage.setItem('jeu-codes', JSON.stringify({ muet: true, fait: { 4: [1, 1, 1, 1, 1, 1, 1, 1, 1, 0], 7: [1, 1, 1, 1, 1, 1, 1, 1, 1, 1] }, serie: { 4: 0, 7: 0 } })));
  await p3.reload(); await p3.waitForSelector('.badge'); await p3.click('.badge[data-age="4"]'); await p3.click('.fiche.prochaine');
  for (;;) { await attendre(p3, () => document.querySelector('#feuille').children.length > 0); if ((await etat(p3)).resolu) break; const t = (await etat(p3)).tour; await jouerEtape(p3, 0); await attendre(p3, t => window.__codes.etat().resolu || window.__codes.etat().tour !== t, t); }
  await p3.click('#suite', { force: true }); await p3.waitForSelector('#fin:not([hidden])'); await p3.click('#rejouer'); await p3.waitForSelector('#tableau:not([hidden])');
  note(await p3.locator('.fiche.ok').count() === 0, '« Nouvelles enquêtes » : le tableau repart à zéro');
  const lire = async pg => { const r = []; for (let i = 0; i < 3; i++) { await pg.click('.fiche >> nth=' + i); await attendre(pg, () => document.querySelector('#feuille').children.length > 0); const s = await etat(pg); r.push(JSON.stringify(s.def)); await pg.click('#maison'); } return r; };
  const s1 = await lire(p3), base = await p3.evaluate(() => window.CODES_DONNEES.enquetes['4'].slice(0, 3).map(q => JSON.stringify(q.etapes[0])));
  note(s1.every((d, i) => d !== base[i]), 'la deuxième série ne repose pas les mêmes exercices');
  await p3.reload(); await p3.waitForSelector('.badge'); await p3.click('.badge[data-age="4"]');
  note(JSON.stringify(await lire(p3)) === JSON.stringify(s1), 'après rechargement, la série en cours est la même');
  await p3.click('#maison'); await p3.click('.badge[data-age="7"]'); await p3.waitForSelector('#tableau:not([hidden])');
  note(await p3.locator('.fiche.ok').count() === 0 && await p3.evaluate(() => window.__codes.etat().serie) === 1, '7 ans, série déjà finie : on en commence une nouvelle');
  await p3.click('.fiche >> nth=0'); await attendre(p3, () => document.querySelector('#feuille').children.length > 0);
  note((await etat(p3)).def.clair !== 'LA POULE DANSE LE ROCK', '7 ans : le premier message a changé (' + (await etat(p3)).def.clair + ')');
  // l'enfant de 7 ans qui se trompe : quatre erreurs sur une lettre, elle se pose seule ; le clavier de l'ordinateur marche
  for (let k = 0; k < 4; k++) { await p3.keyboard.press('x'); await p3.waitForTimeout(600); }
  await p3.waitForTimeout(800); note(await p3.locator('#feuille .case.aidee').count() === 1, 'quatre erreurs sur une lettre : elle se pose seule, marquée comme aidée');
  await voir(p3, 'enfant-7ans-lettre-aidee', taille);
  await p3.context().close();
  console.log('l’enfant pressé : fait');
}

// ---------- 3) l'appareil pauvre ----------
async function pauvre(nav) {
  const cas = {
    'mémoire interdite': () => { const non = () => { throw new Error('interdit'); }; Storage.prototype.getItem = non; Storage.prototype.setItem = non; },
    'mémoire pleine': () => { Storage.prototype.setItem = () => { throw new Error('plein'); }; },
    'ni voix ni son': () => { Object.defineProperty(window, 'speechSynthesis', { value: undefined }); window.SpeechSynthesisUtterance = undefined; window.AudioContext = undefined; window.webkitAudioContext = undefined; },
    'pas de paquet.js': () => { Object.defineProperty(window, 'Paquet', { get() { return undefined; }, set() {} }); }
  };
  for (const nom of Object.keys(cas)) {
    const taille = [1180, 820], page = await ouvrir(nav, taille, cas[nom]), sauve = CAPT_ON; CAPT_ON = false;
    await partie(page, '4', taille, 0); CAPT_ON = sauve;
    const lien = await page.isVisible('#paquet');
    note(nom === 'ni voix ni son' ? lien : !lien, nom + ' : partie de 4 ans finie, paquet ' + (lien ? 'offert' : 'non annoncé'));
    await voir(page, 'pauvre-' + nom, taille);
    await page.context().close();
  }
  console.log('l’appareil pauvre : fait');
}

// ---------- 4) la voix : à 4 ans tout se dit, sans couper le bravo, et tout peut se réécouter ----------
async function parle(nav) {
  const page = await ouvrir(nav, [1024, 768], () => {
    window.__dits = []; const s = { getVoices: () => [], cancel: () => window.__dits.push('§'), speak: u => window.__dits.push(u.text), addEventListener() {} };
    Object.defineProperty(window, 'speechSynthesis', { value: s }); window.SpeechSynthesisUtterance = function (t) { this.text = t; };
  });
  const dits = async () => (await page.evaluate(() => window.__dits.splice(0))).join(' ');
  await page.click('#reecouter'); note(/quatre ans.*sept ans/.test(await dits()), 'accueil : « réécouter » dit quel badge toucher');
  await page.click('.badge[data-age="4"]'); await page.waitForTimeout(200); note(/fiche numéro 1/.test(await dits()), '4 ans : le tableau dit quelle fiche toucher');
  await page.click('.fiche >> nth=0'); await page.waitForTimeout(300); note(/Regarde bien la suite/.test(await dits()), '4 ans : la consigne est dite');
  let d = (await etat(page)).def; await page.click('#feuille .plateau button:is(' + nomme(await nomG(page, d.choix.find(g => g !== d.reponse))) + ')'); await page.waitForTimeout(200);
  note(/petit groupe/.test(await dits()), '4 ans : l’aide est dite'); await page.click('#redire'); note(/Regarde bien la suite.*petit groupe/.test(await dits()), '« réécouter » redit la consigne et l’aide');
  await page.waitForTimeout(1300); let t = (await etat(page)).tour; await jouerEtape(page, 0); await attendre(page, t => window.__codes.etat().tour !== t, t); await page.waitForTimeout(200);
  let x = await dits(); note(/Oui ! C’est [^§]*Regarde bien la suite/.test(x), 'le bravo n’est pas coupé par la consigne suivante : ' + x);
  await jouerEtape(page, 0); await attendre(page, () => window.__codes.etat().resolu); await page.waitForTimeout(1200);
  note(/Enquête résolue.*Touche la flèche/.test(await dits()), 'enquête résolue : la voix dit quoi toucher');
  await page.click('#son'); await dits(); await page.click('#redire'); note(!/[a-z]/.test(await dits()), 'son coupé : la voix se tait');
  note(!page.fautes.length, 'voix : erreur JavaScript ' + page.fautes.join(' | ')); await page.context().close(); console.log('la voix : fait');
}

(async () => {
  const nav = await chromium.launch();
  // 1) le joueur appliqué, à toutes les tailles d'écran
  for (const taille of TAILLES) {
    const page = await ouvrir(nav, taille);
    await voir(page, 'accueil', taille);
    for (const age of ['4', '7']) {
      await partie(page, age, taille, 0);
      if (age === '4') { note(await page.isVisible('#paquet'), 'fin 4 ans : le paquet de cartes est offert'); await page.click('#changer'); }
    }
    const m = await page.evaluate(() => JSON.parse(localStorage.getItem('jeu-codes')));
    note(m.fait['4'].filter(Boolean).length === 10 && m.fait['7'].filter(Boolean).length === 10, 'la progression des deux âges est gardée');
    const album = await page.evaluate(() => [localStorage.getItem('cartes-album-4'), localStorage.getItem('cartes-album-7')]);
    note(/"paquets":1/.test(album[0]) && /"paquets":1/.test(album[1]), 'un paquet par âge dans l’album : ' + album.join(' '));
    console.log(taille.join('×') + ' : deux parties complètes');
    await page.context().close();
  }
  if (!arg('taille') || arg('enfant')) { await enfant(nav); await pauvre(nav); await parle(nav); }
  console.log(controles + ' contrôles, ' + soucis + ' souci(s)');
  await nav.close(); process.exit(soucis ? 1 : 0);
})().catch(e => { console.error(e); process.exit(2); });
