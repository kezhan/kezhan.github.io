#!/usr/bin/env node
// node joueurs/outils/langue.js : le choix de la langue (joueurs/langues.js) comme un enfant s'en sert. Le français d'abord ; le drapeau, à l'accueil et dans un jeu ; chaque enfant garde la sienne ; aucun mot français avant l'anglais ;
// une page sans textes reste entièrement en français ; sans réseau, ouverte comme un simple fichier ; une troisième langue ajoutée par des fichiers seuls, sans voix : l'appareil se tait. Une demi-minute.
'use strict';
const path = require('path'), fs = require('fs'), { chromium } = require('playwright'), C = require('../../outils-jeux/tous.js'), R = path.join(__dirname, '../..');
let n = 0, ko = 0; const ok = (v, t) => { n++; if (!v) { ko++; console.log('✗ ' + t); } };
const VOIX = () => { window.__dit = []; if (window.speechSynthesis) { speechSynthesis.speak = u => __dit.push([u.lang, u.text]); speechSynthesis.cancel = () => {}; } };
// tout ce qui a été peint : à chaque image, le texte montré
const PEINT = () => { window.__vu = []; const voir = () => { if (document.body) __vu.push(document.body.innerText); requestAnimationFrame(voir); }; requestAnimationFrame(voir); };
const lang = p => p.evaluate(() => document.documentElement.lang), h1 = p => p.evaluate(() => { const e = document.querySelector('h1'); return e ? e.innerText.replace(/\s+/g, ' ').trim() : ''; });
async function page(nav, plus) { const c = await nav.newContext({ viewport: { width: 1024, height: 768 } }), p = await c.newPage(); p.setDefaultTimeout(15000); p.on('pageerror', e => ok(false, e.message)); await p.addInitScript(VOIX); if (plus) await plus(p, c); return p; }
(async () => {
  const srv = await C.serveur(), base = 'http://127.0.0.1:' + srv.address().port + '/', nav = await chromium.launch();
  async function choix() {
    const p = await page(nav); await p.goto(base + 'jeux/'); ok(await lang(p) === 'fr' && await h1(p) === 'Curiopolis', 'le français d’abord'); ok(!(await p.evaluate(() => !!window.Langues)), 'en français, le module n’est pas chargé');
    await p.goto(base + 'joueurs/'); const ids = await p.evaluate(() => ['Léa', 'Tom'].map((nom, i) => Joueurs.creer({ nom, perso: 'renard', couleur: Joueurs.COULEURS[i], age: '6' }).id)); await p.evaluate(i => Joueurs.choisir(i), ids[0]);
    await p.goto(base + 'jeux/'); const b = p.getByLabel('Choisir la langue').first(), boite = await b.boundingBox(); ok(boite && boite.width >= 44 && boite.height >= 44, 'le drapeau de l’accueil se touche du doigt'); await b.click();
    const l = p.locator('#joueurs-langues .l'); await l.first().waitFor(); ok(await l.count() >= 2, 'le panneau montre les langues'); await p.locator('#joueurs-langues [lang=en] .v').click(); await p.locator('#joueurs-langues [lang=fr] .v').click(); await Promise.all([p.waitForNavigation(), p.locator('#joueurs-langues [lang=en] .l').click()]);
    await p.waitForTimeout(600); ok(await lang(p) === 'en' && await h1(p) === 'Curiopolis' && /games/.test(await p.title()), 'l’accueil en anglais : ' + await h1(p)); ok(await p.title() !== '' && !/jeux/i.test(await p.title()), 'le titre de l’onglet : ' + await p.title());
    await p.goto(base + 'jeu-train/'); await p.waitForTimeout(500); ok(await lang(p) === 'en', 'le jeu suit le choix de l’accueil'); ok(await p.getByLabel('Choisir la langue').count() + await p.getByLabel('Choose your language').count() > 0, 'le drapeau est aussi dans le jeu');
    await p.evaluate(i => Joueurs.choisir(i), ids[1]); await p.reload(); ok(await lang(p) === 'fr', 'l’autre enfant garde le français'); await p.evaluate(i => Joueurs.choisir(i), ids[0]); await p.reload(); ok(await lang(p) === 'en', 'le premier retrouve l’anglais');
    await p.context().close();
  }
  const anglais = p => p.addInitScript(() => { localStorage.setItem('joueurs-langue', '{"l":"en"}'); });
  async function eclair() {      // aucun mot français, à aucune image
    for (const [u, mots] of [['jeux/', /\bJeux\b|Qui joue|Chercher|Mots et nombres/], ['jeu-train/', /Le petit train|\bJeux\b|Jouer/], ['jeu-mythes/', /Le théâtre|Touche|\bJeux\b/], ['joueurs/', /Qui joue|Nouveau|Joueurs/]]) {
      const p = await page(nav, async q => { await anglais(q); await q.addInitScript(PEINT); await q.route('**/*', async r => { await new Promise(f => setTimeout(f, 60)); r.continue(); }); }); await p.goto(base + u); await p.waitForFunction(() => window.__vu.length > 3, null, { timeout: 15000 }).catch(() => {}); await p.waitForTimeout(700);      // une machine chargée peint moins d'images : on attend d'en avoir vu assez
      const vu = await p.evaluate(() => __vu), f = vu.map(t => mots.exec(t)).find(Boolean); ok(vu.length > 3, u + ' : assez d’images vues (' + vu.length + ')'); ok(!f, u + ' : du français avant l’anglais « ' + (f || '') + ' »'); await p.context().close();
    }
  }
  async function sansTextes() {
    const L = fs.readFileSync(path.join(R, 'joueurs/textes/liste.js'), 'utf8'), j = fs.readdirSync(R).find(d => /^jeu-/.test(d) && fs.existsSync(path.join(R, d, 'index.html')) && !L.includes('"' + d + '/"')); if (!j) return;
    const p = await page(nav, anglais); await p.goto(base + j + '/'); await p.waitForTimeout(800); ok(await lang(p) === 'fr', j + ' n’est pas traduit : la page reste en français'); ok(!/\b(Games|Play|Who is)\b/.test(await p.evaluate(() => document.body.innerText)), j + ' : pas de mélange'); await p.context().close();
  }
  async function fichier() {
    const p = await page(nav, anglais); await p.goto('file://' + path.join(R, 'jeu-train/index.html')); await p.waitForTimeout(700); ok(await lang(p) === 'en' && /train/i.test(await h1(p)) && !/petit/.test(await h1(p)), 'ouvert comme un fichier : ' + await h1(p)); await p.context().close();
  }
  async function troisieme() {      // « xx » : une fiche et un fichier de textes, rien d'autre
    const p = await page(nav, async q => {
      await q.addInitScript(() => localStorage.setItem('joueurs-langue', '{"l":"xx"}'));
      await q.route('**/textes/liste.js*', async r => { const s = await (await r.fetch()).text(); r.fulfill({ contentType: 'text/javascript', body: s + '\nLANGUES.langues.xx={nom:"Xx",bonjour:"Xo",locale:"de-DE",nombre:[".",","," "],drapeau:""};LANGUES.pages.xx={"jeu-train/":["jeu-train"]};LANGUES.fichiers.xx=["commun","jeu-train"];' }); });
      await q.route('**/textes/xx/*', r => { const x = /([\w-]+)\.js/.exec(r.request().url())[1]; r.fulfill({ contentType: 'text/javascript', body: `Langues.textes('xx','${x}',${x === 'commun' ? '{"Jeux":"Xeux"}' : '{"Le petit train des nombres":"Xe xain"}'})` }); });
    });
    await p.goto(base + 'jeu-train/'); await p.waitForTimeout(700); ok(await lang(p) === 'xx', 'une troisième langue sans changer de code'); const t = await p.evaluate(() => document.body.innerText); ok(/3 à 5 ans/.test(t) && !/undefined|\{\w\}/.test(t), 'ce qui lui manque se montre en français, entier');
    await p.evaluate(() => { const u = new SpeechSynthesisUtterance('Le petit train des nombres'); u.lang = 'fr-FR'; speechSynthesis.speak(u); }); ok((await p.evaluate(() => __dit)).every(d => !/Xe/.test(d[1])), 'une langue sans voix : l’appareil se tait'); await p.context().close();
  }
  await Promise.all([choix(), eclair(), sansTextes().then(fichier).then(troisieme)].map(x => x.catch(e => ok(false, e.message.split('\n')[0]))));
  await nav.close(); srv.close(); console.log(n + ' contrôles, ' + ko + ' échec(s).'); process.exit(ko ? 1 : 0);
})();
