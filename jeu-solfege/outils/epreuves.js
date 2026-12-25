// Les épreuves de solidité : tout ce qu'un enfant, un vieux navigateur ou une tablette capricieuse peuvent faire subir au jeu.
//   node epreuves.js <adresse de base> [dossier de captures] [--seulement=mot]
// Double toucher, deux doigts, glisser au doigt, sauvegarde abîmée, mémoire interdite, rechargement en cours de partie, mouvement réduit,
// son coupé, moteur audio absent ou endormi, pas de voix, paquet de cartes introuvable, réponses au hasard. Sort avec le code 1 si une épreuve échoue.
'use strict';
const { chromium } = require('playwright');
const fs = require('fs'), path = require('path');
const BASE = (process.argv[2] || '').replace(/\/?$/, '/'), DOSSIER = (process.argv[3] || '').indexOf('--') === 0 ? '' : process.argv[3] || '';
const SEUL = (process.argv.find(a => a.indexOf('--seulement=') === 0) || '').slice(12);
if (!process.argv[2]) { console.error('usage : node epreuves.js <adresse de base> [dossier de captures]'); process.exit(2); }
if (DOSSIER) fs.mkdirSync(DOSSIER, { recursive: true });
const pause = ms => new Promise(r => setTimeout(r, ms));
let echecs = 0, navigateur;
const CLE = 'oiseaux-sur-le-fil';

// ouvre le jeu ; o : avant (script posé avant la page), contexte (options), lent, sans404 (on ne compte pas les 404 voulus)
async function ouvrir(o) {
  o = o || {};
  const ctx = await navigateur.newContext(Object.assign({ viewport: { width: 1180, height: 820 }, hasTouch: true, locale: 'fr-FR' }, o.contexte || {}));
  await ctx.route(u => !u.href.startsWith(BASE), r => r.abort());
  if (o.routes) await o.routes(ctx);
  if (o.avant) await ctx.addInitScript(o.avant);
  const page = await ctx.newPage(), erreurs = [];
  page.on('console', m => { if (m.type() === 'error' && !/Failed to load resource/.test(m.text())) erreurs.push(m.text()); });
  page.on('pageerror', e => erreurs.push('exception : ' + e.message));
  await page.goto(BASE + 'jeu-solfege/index.html?essai' + (o.lent ? '=lent' : ''), { waitUntil: 'domcontentloaded' });
  await page.waitForFunction(() => window.__essai && document.querySelector('#heros .plan'));
  const J = { page, ctx, erreurs, cdp: await ctx.newCDPSession(page) };
  J.E = (f, a) => page.evaluate(f, a);
  J.milieu = sel => page.evaluate(sel => { const r = document.querySelector(sel).getBoundingClientRect(); return { x: r.left + r.width / 2, y: r.top + r.height / 2 }; }, sel);
  J.deuxFois = async sel => {
    const p = await J.milieu(sel), T = (type, pts) => J.cdp.send('Input.dispatchTouchEvent', { type, touchPoints: pts }), pt = [{ x: p.x, y: p.y, id: 1 }];
    await Promise.all([T('touchStart', pt), T('touchEnd', []), T('touchStart', pt), T('touchEnd', [])]);
  };
  J.toucher = async sel => { const p = await J.milieu(sel); await page.touchscreen.tap(p.x, p.y); };
  J.jusqua = async (sel, f, quoi) => {
    for (let k = 0; k < 12; k++) { await J.toucher(sel); try { await page.waitForFunction(f, null, { timeout: 1500, polling: 40 }); return; } catch (e) { /* on retape */ } }
    throw new Error('toucher ' + sel + ' ne mène jamais à : ' + quoi);
  };
  J.libre = () => page.waitForFunction(() => { const e = window.__essai; return e.q && !e.verrou && !e.aide && !(performance.now() < e.calme); }, null, { polling: 40, timeout: 20000 });
  J.age = async a => { await J.toucher('.age[data-age="' + a + '"]'); await page.waitForFunction(() => window.__essai.ecran === 'carte'); await pause(450); };       // le jeu ignore les touchers pendant un tiers de seconde
  J.etape = async i => { await page.evaluate(i => document.querySelector('.etape[data-i="' + i + '"]').scrollIntoView({ block: 'center' }), i); await J.toucher('.etape[data-i="' + i + '"]'); await page.waitForFunction(() => window.__essai.ecran === 'jeu' && !!window.__essai.aide); await pause(150); };
  J.partir = async () => { await J.jusqua('#aideOk', () => !window.__essai.aide, 'la leçon fermée'); await J.libre(); };
  J.ouvrirTout = async a => { await page.evaluate(([c, a]) => { const m = { son: true, fait: { 4: {}, 7: {}, 9: {} } }; window.Solfege.ETAPES[a].forEach(x => { m.fait[a][x.id] = 1; }); localStorage.setItem(c, JSON.stringify(m)); }, [CLE, a]); await page.reload({ waitUntil: 'domcontentloaded' }); await page.waitForFunction(() => window.__essai && document.querySelector('#heros .plan')); };
  // joue l'étape 1 des 4 ans (aigu ou grave) jusqu'au carton, en touchant les bonnes cartes
  J.etape1 = async () => {
    await J.age(4); await J.etape(0); await J.partir();
    for (let k = 0; k < 12; k++) {
      await J.libre();
      const v = await J.E(() => { window.__essai.q.__vue = 1; return window.__essai.q.sol.carte; });
      await J.toucher('#reponses .carte[data-v="' + v + '"]');
      await page.waitForFunction(() => !document.querySelector('#bravo').hidden || (window.__essai.q && !window.__essai.q.__vue), null, { polling: 40, timeout: 20000 });
      if (await J.E(() => !document.querySelector('#bravo').hidden)) return true;
    }
    return false;
  };
  J.photo = async nom => { if (DOSSIER) await page.screenshot({ path: path.join(DOSSIER, 'epreuve-' + nom + '.png') }); };
  return J;
}
async function epreuve(nom, f) {
  if (SEUL && nom.indexOf(SEUL) < 0) return;
  let J = null;
  const jeu = async o => { J = await ouvrir(o); return J; };
  try {
    const r = await f(jeu);
    if (J && J.erreurs.length) throw new Error('erreur dans la console : ' + J.erreurs.join(' | '));
    console.log('  ok    ' + nom + (r ? ' — ' + r : ''));
  } catch (e) { echecs++; console.log('  ECHEC ' + nom + ' — ' + e.message.split('\n')[0]); if (J) await J.photo('ECHEC-' + nom.replace(/[^a-z0-9]+/gi, '-').slice(0, 40)).catch(() => {}); }
  if (J) await J.ctx.close();
}
function il(faut, quoi) { if (!faut) throw new Error(quoi); }

(async () => {
  navigateur = await chromium.launch();

  await epreuve('double toucher sur la bonne réponse : une seule réussite', async jeu => {
    const J = await jeu(); await J.age(4); await J.etape(0); await J.partir();
    const v = await J.E(() => window.__essai.q.sol.carte), p = await J.milieu('#reponses .carte[data-v="' + v + '"]');
    await J.page.touchscreen.tap(p.x, p.y); await J.page.touchscreen.tap(p.x, p.y); await J.page.touchscreen.tap(p.x, p.y);
    await pause(250); il((await J.E(() => window.__essai.acquis)) === 1, 'réussites = ' + await J.E(() => window.__essai.acquis));
    await J.libre(); await pause(100); il((await J.E(() => window.__essai.acquis)) === 1 && !(await J.E(() => !!window.__essai.aide)), 'le double toucher a répondu à la question suivante');
  });
  await epreuve('double toucher sur « C’est parti ! » et « J’ai compris » : aucune réponse donnée par accident', async jeu => {
    const J = await jeu(); await J.ouvrirTout(7); await J.age(7);
    for (const i of [1, 3, 7, 8, 10]) {        // des étapes dont les cartes de réponse apparaissent là où était le bouton
      await J.etape(i);
      await pause(450);                         // le panneau finit d'arriver
      await J.deuxFois('#aideOk');
      await pause(500);
      const e = await J.E(() => ({ aide: !!window.__essai.aide, premier: window.__essai.premier, fini: !!window.__essai.fini, acquis: window.__essai.acquis }));
      il(!e.aide && e.premier && !e.fini && e.acquis === 0, 'étape ' + (i + 1) + ' : le second toucher a répondu ' + JSON.stringify(e));
      await J.jusqua('#maison', () => window.__essai.ecran === 'carte', 'le chemin'); await pause(450);
    }
    // après une erreur : « J'ai compris » touché deux fois
    await J.etape(1); await J.partir();
    const faux = await J.E(() => { const v = String(window.__essai.q.sol.carte); return [].map.call(document.querySelectorAll('#reponses .carte'), c => c.dataset.v).filter(x => x !== v)[0]; });
    await J.toucher('#reponses .carte[data-v="' + faux + '"]'); await J.page.waitForFunction(() => !!window.__essai.aide); await pause(300);
    await J.deuxFois('#aideOk'); await pause(500);
    il(!(await J.E(() => !!window.__essai.aide)), 'le second toucher a rouvert une aide');
  });
  await epreuve('double toucher sur « Étape suivante » et sur la maison : un seul pas', async jeu => {
    const J = await jeu(); il(await J.etape1(), 'étape 1 non terminée'); await pause(500);
    await J.deuxFois('#suivante'); await pause(400);
    il((await J.E(() => window.__essai.i)) === 1, 'étape ouverte : ' + ((await J.E(() => window.__essai.i)) + 1));
    il(await J.E(() => !!window.__essai.aide && window.__essai.aide.lecon), 'la leçon de l’étape 2 a été sautée');
    await J.deuxFois('#maison'); await pause(300);
    il((await J.E(() => window.__essai.ecran)) === 'carte', 'le double toucher sur la maison mène à : ' + await J.E(() => window.__essai.ecran));
  });
  await epreuve('deux doigts en même temps sur deux réponses : pas de double réponse, pas d’erreur', async jeu => {
    const J = await jeu(); await J.age(4); await J.etape(0); await J.partir();
    const a = await J.milieu('#reponses .carte[data-v="0"]'), b = await J.milieu('#reponses .carte[data-v="1"]');
    await J.cdp.send('Input.dispatchTouchEvent', { type: 'touchStart', touchPoints: [{ x: a.x, y: a.y, id: 1 }, { x: b.x, y: b.y, id: 2 }] });
    await J.cdp.send('Input.dispatchTouchEvent', { type: 'touchEnd', touchPoints: [] });
    await pause(400);
    const e = await J.E(() => ({ acquis: window.__essai.acquis, aide: !!window.__essai.aide }));
    il(e.acquis <= 1, 'réussites = ' + e.acquis);
    return e.aide ? 'compté comme une erreur' : e.acquis ? 'compté comme une réponse' : 'ignoré';
  });
  await epreuve('deux doigts sur la portée, puis glisser au doigt : l’oiseau suit un seul doigt', async jeu => {
    const J = await jeu(); await J.ouvrirTout(7); await J.age(7); await J.etape(4); await J.partir();
    const g = await J.E(() => { const svg = document.querySelector('#scene svg'), ys = [].map.call(svg.querySelectorAll(':scope > line.fil'), l => { const r = l.getBoundingClientRect(); return r.top + r.height / 2; }).sort((a, b) => b - a), z = svg.querySelector('.zone').getBoundingClientRect(); return { y0: ys[0], pas: (ys[0] - ys[1]) / 2, x: z.left + z.width / 2, cible: window.__essai.q.sol.pos[0] }; });
    const Y = pos => g.y0 - pos * g.pas, T = (type, pts) => J.cdp.send('Input.dispatchTouchEvent', { type, touchPoints: pts });
    const lu = () => J.E(() => { const o = document.querySelector('#pose0'), svg = document.querySelector('#scene svg'), ys = [].map.call(svg.querySelectorAll(':scope > line.fil'), l => { const r = l.getBoundingClientRect(); return r.top + r.height / 2; }).sort((a, b) => b - a); const r = o.querySelector('ellipse').getBoundingClientRect(); return Math.round((ys[0] - (r.top + r.height / 2)) / ((ys[0] - ys[1]) / 2)); });
    await T('touchStart', [{ x: g.x, y: Y(2), id: 1 }]); await pause(40);
    await T('touchStart', [{ x: g.x, y: Y(2), id: 1 }, { x: g.x + 90, y: Y(7), id: 2 }]); await pause(60);
    il((await lu()) === 2, 'le deuxième doigt a déplacé l’oiseau en ' + await lu());
    await T('touchEnd', []); await pause(60);
    // glisser : on pose le doigt loin de la cible, on glisse jusqu'à elle
    const depart = g.cible > 3 ? 0 : 7;
    await T('touchStart', [{ x: g.x - 40, y: Y(depart), id: 1 }]);
    for (let k = 1; k <= 8; k++) { await T('touchMove', [{ x: g.x - 40 + 5 * k, y: Y(depart) + (Y(g.cible) - Y(depart)) * k / 8, id: 1 }]); await pause(20); }
    await T('touchEnd', []); await pause(80);
    il((await lu()) === g.cible, 'après le glisser l’oiseau est en ' + (await lu()) + ' au lieu de ' + g.cible);
    await pause(300); await J.jusqua('#reponses .carte[data-v="ok"]', () => window.__essai.acquis === 1 || !!window.__essai.aide, 'une réponse');
    il((await J.E(() => window.__essai.acquis)) === 1, 'la note posée en glissant n’a pas été acceptée');
  });
  await epreuve('deux touches du clavier en même temps, deux coups de tambour à deux doigts', async jeu => {
    const J = await jeu(); await J.ouvrirTout(7); await J.age(7); await J.etape(11); await J.partir();
    const n = await J.E(() => window.__essai.q.sol.touches[0]), a = await J.milieu('.touche[data-t="' + n + '"]'), b = await J.milieu('.touche[data-t="' + (n === 'si' ? 'la' : 'si') + '"]');
    await J.cdp.send('Input.dispatchTouchEvent', { type: 'touchStart', touchPoints: [{ x: a.x, y: a.y, id: 1 }, { x: b.x, y: b.y, id: 2 }] });
    await J.cdp.send('Input.dispatchTouchEvent', { type: 'touchEnd', touchPoints: [] }); await pause(200);
    il((await J.E(() => document.querySelectorAll('#scene .note.faite').length)) === 1, 'la bonne touche n’a pas été comptée une fois');
  });
  for (const [nom, valeur] of [['du texte qui n’est pas du JSON', 'oiseaux{{'], ['des valeurs absurdes', '{"son":"peut-être","fait":{"4":"tout","7":[1,2,3],"9":{}},"x":1e999}'], ['un tableau', '[1,2,3]'], ['des étapes inconnues', '{"son":false,"fait":{"4":{"inconnue":1,"fort-doux":"oui","echo":1},"7":null}}'], ['une sauvegarde énorme', JSON.stringify({ fait: { 4: Object.fromEntries(Array.from({ length: 5000 }, (x, i) => ['e' + i, i])) } })]]) {
    await epreuve('sauvegarde abîmée (' + nom + ') : le jeu s’ouvre et se joue', async jeu => {
      const J = await jeu({ avant: `try { if (!sessionStorage.getItem('pose')) { sessionStorage.setItem('pose', 1); localStorage.setItem('${CLE}', ${JSON.stringify(valeur)}); } } catch (e) {}` });
      il(await J.etape1(), 'étape 1 non terminée');
      const m = await J.E(c => JSON.parse(localStorage.getItem(c)), CLE);
      il(m && m.fait && m.fait[4] && m.fait[4]['aigu-grave'] === 1 && Object.keys(m.fait[4]).every(k => m.fait[4][k] === 1) && Object.keys(m.fait[4]).length <= 10, 'sauvegarde réécrite de travers : ' + JSON.stringify(m).slice(0, 120));
      if (nom === 'des étapes inconnues') { await pause(500); await J.jusqua('#versCarte', () => window.__essai.ecran === 'carte', 'le chemin'); await pause(200); il(await J.E(() => !document.querySelector('.etape[data-i="5"]').classList.contains('fermee') && document.querySelector('.etape[data-i="2"]').classList.contains('fermee')), 'les étapes ouvertes ne correspondent pas à la sauvegarde'); }
    });
  }
  await epreuve('mémoire du navigateur interdite (getItem et setItem lèvent) : le jeu se joue, sans paquet annoncé', async jeu => {
    const J = await jeu({ avant: `Storage.prototype.getItem = Storage.prototype.setItem = Storage.prototype.removeItem = function () { throw new DOMException('interdit', 'SecurityError'); };` });
    il(await J.etape1(), 'étape 1 non terminée');
    il(await J.E(() => document.querySelector('#paquet').hidden), 'un paquet de cartes est annoncé alors que rien ne peut être gardé');
    await pause(500); await J.jusqua('#suivante', () => window.__essai.i === 1, 'l’étape 2').catch(() => {}); il((await J.E(() => window.__essai.i)) === 1, 'l’étape suivante ne s’ouvre pas');
  });
  await epreuve('mémoire du navigateur absente (localStorage lève dès qu’on le touche)', async jeu => {
    const J = await jeu({ avant: `Object.defineProperty(window, 'localStorage', { get: function () { throw new DOMException('interdit', 'SecurityError'); } });` });
    il(await J.etape1(), 'étape 1 non terminée');
  });
  await epreuve('rechargement en cours de partie, puis retour : rien de cassé, les étapes réussies sont gardées', async jeu => {
    const J = await jeu(); il(await J.etape1(), 'étape 1 non terminée');
    await pause(500); await J.jusqua('#suivante', () => window.__essai.i === 1, 'l’étape 2'); await pause(300); await J.partir();
    await J.page.reload({ waitUntil: 'domcontentloaded' }); await J.page.waitForFunction(() => window.__essai && document.querySelector('#heros .plan'));
    il((await J.E(() => window.__essai.ecran)) === 'accueil', 'après rechargement : ' + await J.E(() => window.__essai.ecran));
    await J.age(4);
    il(await J.E(() => document.querySelector('.etape[data-i="0"]').classList.contains('faite') && !document.querySelector('.etape[data-i="1"]').disabled && document.querySelector('.etape[data-i="2"]').disabled), 'le chemin ne reflète pas la partie');
    await J.etape(1); await J.partir();
    await J.page.goto(BASE + 'jeux/', { waitUntil: 'domcontentloaded' }).catch(() => {}); await J.page.goBack({ waitUntil: 'domcontentloaded' });
    await J.page.waitForFunction(() => window.__essai && document.querySelector('#heros .plan')); await pause(200);
    await J.age(4); await J.etape(1); await J.partir();
    return 'retour par l’historique compris';
  });
  await epreuve('mouvement réduit (prefers-reduced-motion) : jouable, sans confettis ni animation', async jeu => {
    const J = await jeu({ contexte: { reducedMotion: 'reduce' } });
    il(await J.etape1(), 'étape 1 non terminée');
    il(await J.E(() => document.querySelector('#fete').children.length === 0), 'des confettis malgré le mouvement réduit');
    il(await J.E(() => document.getAnimations().filter(a => a.playState === 'running').length === 0), 'des animations tournent encore');
    await J.photo('mouvement-reduit');
  });
  await epreuve('son coupé : chaque son se montre en images, la voix se tait, l’étape se joue', async jeu => {
    const J = await jeu({ avant: `window.__dits = 0; try { var p = window.speechSynthesis; if (p) { var s = p.speak.bind(p); p.speak = function (u) { window.__dits++; return s(u); }; } } catch (e) {}` });
    await J.toucher('#son'); il(await J.E(() => document.body.classList.contains('muet')), 'le bouton du son ne coupe rien');
    await J.age(4); await J.etape(0); await J.toucher('#aideOk');
    await J.page.waitForFunction(() => !document.querySelector('#ruban').hidden && document.querySelectorAll('#ruban span').length > 0, null, { timeout: 5000 });
    await J.photo('son-coupe');
    il((await J.E(() => window.__dits)) === 0, 'la voix parle encore, son coupé');
    il((await J.E(c => JSON.parse(localStorage.getItem(c)).son, CLE)) === false, 'le choix « son coupé » n’est pas gardé');
  });
  await epreuve('son coupé à 4 ans : « do, ré, mi » reste faisable (noms montrés, nom demandé écrit)', async jeu => {
    const J = await jeu(); await J.ouvrirTout(4); await J.toucher('#son'); await J.age(4); await J.etape(6); await J.toucher('#aideOk');
    await J.page.waitForFunction(() => { const a = document.querySelector('#annonce'); return !a.hidden && /^(do|ré|mi)\s*\?$/.test(a.textContent.replace(/\u00a0/g, ' ')); }, null, { timeout: 8000 });
    await J.libre(); await J.photo('do-re-mi-sans-voix');
    const k = await J.E(() => window.__essai.q.sol.k);
    il((await J.E(() => document.querySelector('#annonce').textContent)).indexOf(k) === 0, 'le nom affiché n’est pas le nom demandé');
    await J.toucher('#scene [data-k="' + k + '"] > .hit'); await J.page.waitForFunction(() => window.__essai.acquis === 1 || !!window.__essai.aide, null, { timeout: 5000 }); il((await J.E(() => window.__essai.acquis)) === 1, 'bonne réponse non comptée');
  });
  for (const [nom, script] of [['absente', `try { delete window.speechSynthesis; } catch (e) {} Object.defineProperty(window, 'speechSynthesis', { value: undefined, configurable: true }); window.SpeechSynthesisUtterance = undefined;`],
    ['muette (rien ne commence jamais)', `try { speechSynthesis.speak = function () {}; speechSynthesis.getVoices = function () { return []; }; } catch (e) {}`],
    ['sans voix française', `try { speechSynthesis.getVoices = function () { return [{ lang: 'en-US', name: 'Samantha' }, { lang: 'de-DE', name: 'Anna' }]; }; window.__dits = 0; speechSynthesis.speak = function () { window.__dits++; }; } catch (e) {}`],
    ['qui lève une exception', `try { speechSynthesis.speak = function () { throw new Error('voix cassée'); }; speechSynthesis.cancel = function () { throw new Error('voix cassée'); }; } catch (e) {}`]]) {
    await epreuve('voix ' + nom + ', à 4 ans et à la vraie vitesse : le jeu n’attend pas une voix qui ne viendra pas', async jeu => {
      const J = await jeu({ avant: script, lent: true });
      await J.age(4); await pause(1300);                 // le temps de constater que la voix ne part pas
      await J.etape(0);
      const t0 = Date.now(); await J.toucher('#aideOk');
      await J.page.waitForFunction(() => document.querySelector('#chanteur.chante'), null, { timeout: 6000, polling: 30 });
      const d = Date.now() - t0; il(d < 1500, 'le chant ne commence qu’après ' + d + ' ms');
      il(await J.E(() => getComputedStyle(document.querySelector('#redire')).display === 'none'), 'le bouton « écouter la consigne » reste affiché alors qu’il ne dit rien');
      if (nom === 'sans voix française') il((await J.E(() => window.__dits)) === 0, 'le français est lu par une voix étrangère');
      return 'chant ' + d + ' ms après « C’est parti ! »';
    });
  }
  await epreuve('moteur audio créé seulement après un geste, endormi quand l’onglet est caché, réveillé au retour', async jeu => {
    const J = await jeu({ avant: `(function () { var C = window.AudioContext; window.__crees = 0; window.AudioContext = function () { window.__crees++; var a = new C(); window.__ac = a; return a; }; window.AudioContext.prototype = C.prototype; window.__cache = false; Object.defineProperty(Document.prototype, 'hidden', { get: function () { return window.__cache; } }); })();` });
    await pause(400); il((await J.E(() => window.__crees)) === 0, 'un moteur audio est créé avant tout geste');
    await J.age(4); il((await J.E(() => window.__crees)) === 1, 'moteurs créés après le premier toucher : ' + await J.E(() => window.__crees));
    await J.etape(0); await J.partir();
    await J.page.waitForFunction(() => window.__ac.state === 'running', null, { timeout: 3000 });
    await J.E(() => { window.__cache = true; document.dispatchEvent(new Event('visibilitychange')); });
    await J.page.waitForFunction(() => window.__ac.state === 'suspended', null, { timeout: 3000 });
    await J.E(() => { window.__cache = false; document.dispatchEvent(new Event('visibilitychange')); });
    await J.page.waitForFunction(() => window.__ac.state === 'running', null, { timeout: 3000 });
    il((await J.E(() => window.__crees)) === 1, 'un second moteur audio a été créé');
  });
  for (const [nom, script] of [['absent', `window.AudioContext = undefined; window.webkitAudioContext = undefined;`],
    ['endormi (suspendu, ne se réveille pas)', `(function () { var C = window.AudioContext; window.AudioContext = function () { var a = new C(); a.suspend(); a.resume = function () { return new Promise(function () {}); }; return a; }; window.AudioContext.prototype = C.prototype; })();`],
    ['qui lève une exception', `window.AudioContext = function () { throw new Error('pas de son ici'); }; window.webkitAudioContext = undefined;`]]) {
    await epreuve('moteur audio ' + nom + ' : le son se montre en images et l’étape se joue jusqu’au bout', async jeu => {
      const J = await jeu({ avant: script });
      await J.age(4); await J.etape(0); await J.toucher('#aideOk');
      await J.page.waitForFunction(() => !document.querySelector('#ruban').hidden && document.querySelectorAll('#ruban span').length > 0, null, { timeout: 5000 });
      await J.jusqua('#maison', () => window.__essai.ecran === 'carte', 'le chemin'); await pause(450); await J.jusqua('#maison', () => window.__essai.ecran === 'accueil', 'l’accueil'); await pause(450);
      il(await J.etape1(), 'étape 1 non terminée');
    });
  }
  await epreuve('paquet de cartes introuvable (../cartes/paquet.js en 404) : le jeu marche, sans lien vers un paquet', async jeu => {
    const J = await jeu({ routes: ctx => ctx.route(/cartes\/paquet\.js/, r => r.fulfill({ status: 404, body: 'introuvable' })) });
    il((await J.E(() => typeof window.Paquet)) === 'undefined', 'le paquet est quand même chargé');
    il(await J.etape1(), 'étape 1 non terminée');
    il(await J.E(() => document.querySelector('#paquet').hidden && !/paquet/.test(document.querySelector('#bravoTexte').textContent)), 'un paquet est annoncé sans paquet.js');
  });
  await epreuve('paquet de cartes présent : le lien mène à l’album du bon âge, donné une seule fois par étape', async jeu => {
    const J = await jeu(); il(await J.etape1(), 'étape 1 non terminée');
    const h = await J.E(() => document.querySelector('#paquet').hidden ? '' : document.querySelector('#paquet').getAttribute('href'));
    il(/cartes\/index\.html\?age=4$/.test(h), 'lien du paquet : ' + h);
    await pause(500); await J.jusqua('#versCarte', () => window.__essai.ecran === 'carte', 'le chemin'); await pause(450); await J.etape(0); await J.partir();
    for (let k = 0; k < 12 && await J.E(() => document.querySelector('#bravo').hidden); k++) { await J.libre(); const v = await J.E(() => { window.__essai.q.__vue = 1; return window.__essai.q.sol.carte; }); await J.toucher('#reponses .carte[data-v="' + v + '"]'); await J.page.waitForFunction(() => !document.querySelector('#bravo').hidden || (window.__essai.q && !window.__essai.q.__vue)); }
    il(await J.E(() => document.querySelector('#paquet').hidden), 'un second paquet est donné pour la même étape');
  });
  await epreuve('réponses au hasard : toujours la même carte, ou n’importe laquelle, ne réussit pas l’étape', async jeu => {
    const J = await jeu(); await J.age(4); await J.etape(0); await J.partir();
    let max = 0;
    for (let k = 0; k < 60; k++) {
      await J.libre();
      await J.E(() => { window.__essai.q.__vue = 1; });
      await J.toucher('#reponses .carte[data-v="' + (k < 30 ? 0 : Math.floor(Math.random() * 2)) + '"]');
      await J.page.waitForFunction(() => !!window.__essai.aide || !document.querySelector('#bravo').hidden || (window.__essai.q && !window.__essai.q.__vue), null, { polling: 40, timeout: 20000 });
      if (await J.E(() => !!window.__essai.aide)) { await pause(250); await J.jusqua('#aideOk', () => !window.__essai.aide, 'l’aide fermée'); }
      max = Math.max(max, await J.E(() => window.__essai.acquis));
      il(await J.E(() => document.querySelector('#bravo').hidden), 'étape réussie au hasard après ' + (k + 1) + ' touchers');
    }
    return '60 touchers, jamais plus de ' + max + ' oiseaux sur 5';
  });
  await epreuve('variété : deux parties ne posent pas les mêmes questions, la bonne réponse change de place', async jeu => {
    const J = await jeu(); await J.ouvrirTout(7); await J.age(7);
    const suites = [];
    for (let partie = 0; partie < 2; partie++) {
      await J.etape(3); await J.partir();                       // « De do à do » : huit notes possibles, quatre cartes
      const suite = [], places = {};
      for (let k = 0; k < 14 && await J.E(() => document.querySelector('#bravo').hidden); k++) {
        await J.libre();
        const r = await J.E(() => { const q = window.__essai.q; q.__vue = 1; const v = String(q.sol.carte); return { cle: window.__essai.dernier, v, place: [].map.call(document.querySelectorAll('#reponses .carte'), c => c.dataset.v).indexOf(v) }; });
        suite.push(r.cle); places[r.place] = 1;
        await J.toucher('#reponses .carte[data-v="' + r.v + '"]');
        await J.page.waitForFunction(() => !document.querySelector('#bravo').hidden || (window.__essai.q && !window.__essai.q.__vue), null, { polling: 40, timeout: 20000 });
      }
      for (let k = 1; k < suite.length; k++) il(suite[k] !== suite[k - 1], 'deux fois de suite la même question : ' + suite[k]);
      il(Object.keys(places).length >= 2, 'la bonne réponse est toujours à la même place');
      suites.push(suite.join(' '));
      await pause(600); await J.jusqua('#versCarte', () => window.__essai.ecran === 'carte', 'le chemin'); await pause(450);
    }
    il(suites[0] !== suites[1], 'les deux parties sont identiques : ' + suites[0]);
  });
  await epreuve('toucher partout sur l’écran (40 touchers au hasard) : ni erreur ni réussite', async jeu => {
    const J = await jeu(); await J.ouvrirTout(7); await J.age(7); await J.etape(3); await J.partir();
    for (let k = 0; k < 40; k++) { await J.page.touchscreen.tap(20 + Math.random() * 1140, 130 + Math.random() * 500); await pause(30); }
    il((await J.E(() => window.__essai.acquis)) === 0 && (await J.E(() => window.__essai.ecran)) === 'jeu', 'toucher la scène a compté comme une réponse');
  });
  await epreuve('écran tourné en cours de question : la scène se redessine, la question reste la même', async jeu => {
    const J = await jeu(); await J.ouvrirTout(7); await J.age(7); await J.etape(12); await J.partir();
    const cle = await J.E(() => window.__essai.dernier);
    await J.page.setViewportSize({ width: 820, height: 1180 }); await pause(500);
    il(await J.E(() => window.__essai.portrait === true), 'la scène n’est pas passée en hauteur');
    await J.page.setViewportSize({ width: 844, height: 390 }); await pause(500);
    il((await J.E(() => window.__essai.dernier)) === cle && await J.E(() => window.__essai.portrait === false), 'la question a changé');
    const r = await J.E(() => { const s = document.querySelector('#scene svg').getBoundingClientRect(); return s.width > 200 && s.bottom <= innerHeight + 1; }); il(r, 'scène hors écran après rotation');
  });

  await navigateur.close();
  console.log(echecs ? '\n' + echecs + ' épreuve(s) en échec.' : '\nToutes les épreuves sont réussies.');
  process.exit(echecs ? 1 : 0);
})();
