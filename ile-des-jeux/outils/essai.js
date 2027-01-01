// Essai de bout en bout de l'île des jeux avec Playwright : on joue comme un enfant (souris, doigts, touchers
// trop rapides, retour, rechargement) et on casse ce qui peut casser (stockage interdit, pas de voix, pas de WebGL,
// contexte WebGL perdu, modèle introuvable), sur cinq tailles d'écran.
//
// Pour le lancer :
//   1. servir la racine du site :   python3 -m http.server 8765        (depuis la racine du dépôt)
//   2. dans un autre terminal :     node ile-des-jeux/outils/essai.js
//   Autre port :                    PORT=8804 node ile-des-jeux/outils/essai.js
//   Un seul morceau (1 à 5) :       PARTIE=2 node ile-des-jeux/outils/essai.js
//   Autre adresse :                 ILE_URL=http://localhost:8804/ile-des-jeux/ node ile-des-jeux/outils/essai.js
//
// Chaque ligne commence par OK ou ÉCHEC ; le script sort avec le code 1 au moindre ÉCHEC.
// À lancer avec outils/verifier.js (sans serveur), qui compare jeux.js, les sommaires et les dossiers.
const { chromium } = require('playwright');
const ARGS = ['--use-gl=angle', '--use-angle=swiftshader', '--enable-unsafe-swiftshader', '--ignore-gpu-blocklist'];
const URL = process.env.ILE_URL || `http://localhost:${process.env.PORT || 8765}/ile-des-jeux/`;
const ORIGINE = URL.split('/').slice(0, 3).join('/');
let echecs = 0;
// PARTIE=1 à 5 : un seul morceau, pour aller plus vite (1 : le parcours ; 2, 3, 4 : toucher chaque lieu, par taille ; 5 : les cinq tailles). Sans rien : tout.
const partie = n => !process.env.PARTIE || +process.env.PARTIE === n;
const ok = (c, m) => { if (!c) echecs++; console.log((c ? 'OK   ' : 'ÉCHEC') + ' ' + m); };
const titre = (t) => console.log('\n--- ' + t + ' ---');
const pret = (p) => p.waitForFunction(() => window.ileDesJeux && window.ileDesJeux.etat().images > 3, null, { timeout: 120000 });
const etat = (p) => p.evaluate(() => ileDesJeux.etat());
const lieu = (p, n) => p.evaluate((n) => ileDesJeux.lieux().find(l => l.nom === n), n);
// deux images dessinées de plus : la caméra est là où l'état le dit (le rendu logiciel est lent)
const dessine = async (p) => { const n = (await p.evaluate(() => ileDesJeux.etat().images)) + 2; await p.waitForFunction((n) => ileDesJeux.etat().images >= n, n, { timeout: 60000 }); };
const pose = (p) => p.waitForFunction(() => !ileDesJeux.etat().enVol, null, { timeout: 60000 });
// deux touchers au même endroit, sans délai entre eux (un doigt qui rebondit) : les événements partent de la page elle-même
const deuxFois = (p, x, y, type) => p.evaluate(([x, y, type]) => {
  const c = document.querySelector('#toile canvas'), r = c.getBoundingClientRect();
  for (let i = 0; i < 2; i++) for (const t of ['pointerdown', 'pointerup']) {
    c.dispatchEvent(new PointerEvent(t, { pointerId: 7, pointerType: type, isPrimary: true, button: 0, clientX: r.left + x, clientY: r.top + y, bubbles: true }));
  }
}, [x, y, type]);
const TAILLES = [[1180, 820], [1024, 768], [820, 1180], [390, 844], [844, 390]];

// une page neuve, qui note ses erreurs (les avertissements du pilote graphique logiciel ne comptent pas)
async function ouvrirPage(b, options, avant) {
  const ctx = await b.newContext(Object.assign({ viewport: { width: 1180, height: 820 } }, options));
  if (avant) await ctx.addInitScript(avant);
  const p = await ctx.newPage();
  p.erreurs = []; p.dehors = []; p.demandes = [];
  p.on('pageerror', e => p.erreurs.push('exception : ' + e.message));
  p.on('console', m => { if ((m.type() === 'error' || m.type() === 'warning') && !/GL Driver Message|GPU stall/.test(m.text())) p.erreurs.push(m.type() + ' : ' + m.text()); });
  p.on('response', r => { if (r.status() >= 400) p.erreurs.push(r.status() + ' : ' + r.url()); });
  p.on('request', r => { p.demandes.push(r.method() + ' ' + r.url()); if (!r.url().startsWith(ORIGINE) && !/^(data|blob):/.test(r.url())) p.dehors.push(r.url()); });
  return p;
}
// la scène est-elle vraiment dessinée ? on compte les couleurs d'une capture du canvas
async function couleurs(p) {
  const png = await p.locator('#toile canvas').screenshot();
  return p.evaluate(async (b64) => {
    const img = new Image(); img.src = 'data:image/png;base64,' + b64; await img.decode();
    const c = document.createElement('canvas'); c.width = 200; c.height = 140;
    const g = c.getContext('2d'); g.drawImage(img, 0, 0, 200, 140);
    const d = g.getImageData(0, 0, 200, 140).data, vus = new Set(); let vert = 0, bleu = 0;
    for (let i = 0; i < d.length; i += 4) { vus.add((d[i] >> 4) << 8 | (d[i + 1] >> 4) << 4 | d[i + 2] >> 4); if (d[i + 1] > d[i] + 25 && d[i + 1] > d[i + 2] + 25) vert++; if (d[i + 2] > d[i] + 40) bleu++; }
    return { nuances: vus.size, vert: vert / 28000, bleu: bleu / 28000 };
  }, png.toString('base64'));
}
// tourner l'île au clavier jusqu'à ce qu'un lieu soit touchable, loin des boutons
async function amener(p, nom, l, h) {
  let a;
  for (let n = 0; n < 40; n++) {
    a = await lieu(p, nom);
    if (!a.cache && a.y > 150 && a.y < h - 110 && a.x > 190 && a.x < l - 60) break;
    await p.keyboard.press('ArrowRight'); await p.waitForTimeout(450);
  }
  return a;
}

(async () => {
  const b = await chromium.launch({ args: ARGS });

  // ================= souris, tablette en paysage =================
  let p, e, L; const nJeux = (() => { const w = {}; new Function('window', require('fs').readFileSync(require('path').join(__dirname, '../jeux.js'), 'utf8'))(w); return w.ILE_DES_JEUX.jeux.length; })();
  if (partie(1)) {
  titre('souris, 1180 x 820');
  p = await ouvrirPage(b);
  await p.goto(URL); await pret(p);
  const c = await couleurs(p);
  ok(c.nuances > 150 && c.vert > 0.03 && c.bleu > 0.2, `la scène se dessine : ${c.nuances} nuances, ${(c.vert * 100).toFixed(0)} % de vert, ${(c.bleu * 100).toFixed(0)} % de bleu`);
  console.log('     rendu :', await p.evaluate(() => { const g = ileDesJeux.renderer.getContext(); const e = g.getExtension('WEBGL_debug_renderer_info'); return e ? g.getParameter(e.UNMASKED_RENDERER_WEBGL) : 'inconnu'; }));
  ok(await p.locator('#liste-jeux a.jeu').count() === nJeux, `la liste ordinaire a un lien par jeu : ${await p.locator('#liste-jeux a.jeu').count()} / ${nJeux}`);
  L = await p.evaluate(() => ileDesJeux.lieux());
  ok(L.length === (await p.evaluate(() => ILE_DES_JEUX.jeux.filter(j => j.lieu).length)) && L.every(l => l.ouvert), `chaque jeu qui a un lieu l'a, ouvert : ${L.filter(l => l.ouvert).length} / ${nJeux}`);
  ok(p.dehors.length === 0, 'aucune ressource extérieure au site' + (p.dehors.length ? ' : ' + p.dehors.join(', ') : ''));
  ok(p.demandes.filter(d => /ile\.glb/.test(d)).length === 1, 'le modèle n\'est téléchargé qu\'une fois (préchargement utilisé)');
  ok(p.demandes.filter(d => /\.jpg/.test(d)).length === 0, 'tant qu\'on regarde l\'île, aucune image de la liste n\'est téléchargée');
  ok(await p.evaluate(() => document.fonts.check('800 20px "Baloo 2"')), 'la police Baloo 2 est chargée depuis le site');
  // tourner à la souris
  let a = await lieu(p, 'horloge');
  await p.mouse.move(600, 420); await p.mouse.down(); await p.mouse.move(420, 430, { steps: 6 }); await p.mouse.up();
  await p.waitForTimeout(400);
  let a2 = await lieu(p, 'horloge');
  ok(Math.abs(a2.x - a.x) > 40, `glisser à la souris fait tourner l'île (horloge ${a.x.toFixed(0)} → ${a2.x.toFixed(0)} px)`);
  ok((await etat(p)).lieu === null, 'glisser ne choisit pas de lieu');
  // molette
  const avant = await lieu(p, 'horloge'), av2 = await lieu(p, 'marche');
  await p.mouse.wheel(0, -500); await p.waitForTimeout(400);
  const apres = await lieu(p, 'horloge'), ap2 = await lieu(p, 'marche');
  ok(Math.hypot(apres.x - ap2.x, apres.y - ap2.y) > Math.hypot(avant.x - av2.x, avant.y - av2.y) * 1.2, 'la molette rapproche');
  for (let i = 0; i < 8; i++) await p.mouse.wheel(0, -900);
  await p.waitForTimeout(300);
  e = await etat(p);
  ok(e.dist >= 45 && e.camY > 8, `molette à fond sans lieu choisi : la caméra reste au-dessus des arbres (distance ${e.dist.toFixed(0)}, hauteur ${e.camY.toFixed(0)})`);
  for (let i = 0; i < 8; i++) await p.mouse.wheel(0, 900);
  await p.waitForTimeout(300);
  // regarder au ras du sol : jamais sous l'eau
  await p.mouse.move(600, 300); await p.mouse.down(); await p.mouse.move(600, 10, { steps: 6 }); await p.mouse.up(); await p.waitForTimeout(200);
  e = await etat(p);
  ok(e.camY > 3, `caméra au plus bas : elle reste au-dessus de l'eau (hauteur ${e.camY.toFixed(1)})`);
  await p.mouse.move(600, 300); await p.mouse.down(); await p.mouse.move(600, 420, { steps: 6 }); await p.mouse.up(); await p.waitForTimeout(200);
  // survol
  a = await amener(p, 'horloge', 1180, 820);
  await p.mouse.move(a.x + 3, a.y + 3); await p.waitForTimeout(200); await p.mouse.move(a.x, a.y); await p.waitForTimeout(300);
  ok(await p.locator('#bulle').isVisible(), 'survol : bulle « ' + await p.locator('#bulle').textContent() + ' »');
  // toucher un lieu : la caméra vole ; un double clic involontaire n'ouvre pas le jeu
  await deuxFois(p, a.x, a.y, 'mouse');
  await p.waitForTimeout(250);
  e = await etat(p);
  ok(e.lieu === 'horloge' && e.enVol, 'un clic choisit le lieu et la caméra vole (enVol=' + e.enVol + ')');
  await p.waitForTimeout(900);
  ok(/ile-des-jeux\/$/.test(p.url()), 'deux clics coup sur coup n\'ouvrent pas le jeu par surprise');
  await pose(p);
  ok(await p.locator('#etiquette').isVisible(), 'étiquette : ' + await p.locator('#etiquette h2').textContent() + ' / image ' + await p.locator('#etiquette img').evaluate(i => i.complete && i.naturalWidth));
  // second clic : ouvre le jeu
  a = await lieu(p, 'horloge');
  await Promise.all([p.waitForURL(/jeu-horloge/, { timeout: 30000 }), p.mouse.click(a.x, a.y)]);
  ok(/(jeu-horloge\/|joueurs\/\?jeu=jeu-horloge)$/.test(p.url()), 'un second clic ouvre le jeu (en passant par « Qui joue ? » tant que personne n’est inscrit) : ' + p.url());
  await p.goBack(); await pret(p);
  e = await etat(p);
  ok(e.lieu === 'horloge' && await p.locator('#etiquette').isVisible() && e.enMarche, 'bouton retour du navigateur : on retrouve le lieu, son étiquette, et l\'île bouge (' + e.lieu + ')');
  // le bouton Jouer
  ok(await p.locator('#etiquette .jouer').getAttribute('href') === '../jeu-horloge/' && /horloge du réveillon/.test(await p.locator('#etiquette .jouer').getAttribute('aria-label')), 'le bouton Jouer porte le bon lien et le nom du jeu');
  await Promise.all([p.waitForURL(/jeu-horloge/), p.click('#etiquette .jouer')]);
  ok(true, 'le bouton Jouer ouvre aussi le jeu');
  await p.goBack(); await pret(p);
  await p.reload(); await pret(p);
  e = await etat(p);
  ok(e.lieu === 'horloge' && await p.locator('#etiquette').isVisible(), 'rechargement : on retrouve le lieu choisi');
  await p.click('#retour'); await pose(p);
  ok((await etat(p)).lieu === null && !(await p.locator('#etiquette').isVisible()), '« Toute l\'île » referme l\'étiquette');
  // un enfant qui tapote partout très vite
  for (let i = 0; i < 24; i++) await p.mouse.click(200 + (i * 173) % 800, 160 + (i * 97) % 520, { delay: 5 });
  await p.waitForTimeout(600);
  e = await etat(p);
  ok(/ile-des-jeux\/$/.test(p.url()) && (e.lieu !== null) === await p.locator('#etiquette').isVisible() && e.enMarche, 'vingt-quatre clics en rafale : la page reste là, cohérente (lieu : ' + e.lieu + ')');
  await p.keyboard.press('Escape'); await pose(p);
  ok((await etat(p)).lieu === null, 'Échap revient à toute l\'île');
  for (let i = 0; i < 12; i++) await p.click('#quartiers button[data-q="monde"]', { delay: 5 });
  await pose(p);
  ok((await etat(p)).quartier === null, 'douze clics en rafale sur un quartier : on y va, on en revient, sans se perdre');
  // quartier
  await p.click('#quartiers button[data-q="musique"]'); await pose(p);
  e = await etat(p);
  ok(e.quartier === 'musique' && await p.locator('#quartiers button[data-q="musique"]').getAttribute('aria-pressed') === 'true', 'le bouton de quartier vole vers le quartier');
  await p.click('#retour'); await pose(p);
  // l'heure
  const h0 = (await etat(p)).heure; await p.click('#bouton-heure'); await p.waitForTimeout(3000);
  ok((await etat(p)).heure > h0 + 0.2, 'le bouton du soleil avance l\'heure (' + h0.toFixed(2) + ' → ' + (await etat(p)).heure.toFixed(2) + ')');
  // veille : personne ne touche, on dessine moins ; un geste réveille
  await p.evaluate(() => ileDesJeux.repos(60)); await p.waitForTimeout(700);
  const dort = (await etat(p)).veille;
  await p.mouse.move(600, 400); await p.mouse.down(); await p.mouse.move(610, 400, { steps: 3 }); await p.mouse.up(); await p.waitForTimeout(400);
  ok(dort && !(await etat(p)).veille, 'sans geste depuis un moment l\'île passe en veille (une image sur deux), un geste la réveille');
  // la qualité s'adapte seule
  const q = await p.evaluate(() => {
    const I = ileDesJeux, r = {};
    I.niveau(3, true); I.juger(31, true); r.a = I.juger(31, true);            // calé à 30 : on essaie plus bas…
    I.juger(31, true); r.b = I.juger(31, true);                                 // … rien n'y gagne : on remonte
    for (let i = 0; i < 4; i++) r.c = I.juger(30, true);                       // et on n'y touche plus
    r.plafond = I.etat().plafond30;
    I.juger(18, false); r.d = I.juger(18, false);                               // vraiment lent : on descend
    for (let i = 0; i < 8; i++) r.e = I.juger(12, false);
    r.pixels = I.etat().pixels; r.ombres = I.etat().ombres;
    I.niveau(2, false);
    return r;
  });
  ok(q.a === 2 && q.b === 3 && q.c === 3 && q.plafond, `écran calé à 30 images/s (économie d'énergie) : essai plus bas, puis retour au niveau de départ (3 → ${q.a} → ${q.b}, reste ${q.c})`);
  ok(q.d === 2 && q.e === 0 && q.ombres === 0 && q.pixels <= 0.75, `appareil lent : la qualité descend seule jusqu'en bas (niveau ${q.d} puis ${q.e}, ombres ${q.ombres}, pixels x${q.pixels})`);
  await p.waitForTimeout(9000);
  e = await etat(p);
  ok(e.niveau < 2 || e.ips >= 34, `mesure réelle ici : ${e.ips} images/s, niveau descendu à ${e.niveau} (${e.cpuMs} ms de calcul par image)`);
  // pause quand l'onglet est caché
  const n0 = (await etat(p)).images;
  await p.evaluate(() => { Object.defineProperty(document, 'hidden', { configurable: true, get: () => true }); document.dispatchEvent(new Event('visibilitychange')); });
  await p.waitForTimeout(800); const n1 = (await etat(p)).images; await p.waitForTimeout(800); const n2 = (await etat(p)).images;
  ok(n2 === n1 && !(await etat(p)).enMarche, `onglet caché : le dessin s'arrête (${n0} → ${n1} → ${n2} images)`);
  await p.evaluate(() => { Object.defineProperty(document, 'hidden', { configurable: true, get: () => false }); document.dispatchEvent(new Event('visibilitychange')); });
  await p.waitForTimeout(800);
  ok((await etat(p)).images > n2, 'onglet revenu : le dessin reprend');
  // la liste, hors de l'écran : pause aussi ; ses images arrivent alors seulement
  await p.click('#vers-liste'); await p.waitForTimeout(1500);
  ok(!(await etat(p)).enMarche, 'la liste à l\'écran, l\'île hors de vue : le dessin s\'arrête');
  await p.evaluate(() => window.scrollTo(0, document.body.scrollHeight)); await p.waitForTimeout(800);
  await p.waitForFunction(() => [...document.querySelectorAll('#liste-jeux img')].every(i => i.complete && i.naturalWidth > 0), null, { timeout: 30000 }).catch(() => {});
  const imgs = await p.evaluate(() => [...document.querySelectorAll('#liste-jeux img')].filter(i => !(i.complete && i.naturalWidth > 0)).map(i => i.closest('a').getAttribute('href')));
  ok(imgs.length === 0, 'toutes les images de la liste se chargent quand on y va' + (imgs.length ? ' — manquent : ' + imgs.join(', ') : ''));
  const sem = await p.evaluate(() => ({ sections: document.querySelectorAll('#liste-jeux section[aria-labelledby]').length, h3: [...document.querySelectorAll('#liste-jeux h3')].map(h => h.textContent),
    sansNom: [...document.querySelectorAll('#liste-jeux a.jeu')].filter(a => !a.querySelector('b').textContent.trim() || !a.querySelector('span').textContent.trim() || a.querySelector('img').alt !== '').length }));
  ok(sem.sections === 5 && sem.sansNom === 0, 'liste pour lecteur d\'écran : 5 quartiers titrés (' + sem.h3.join(', ') + '), chaque lien a son titre et sa phrase');
  await p.click('#vers-ile'); await p.waitForTimeout(1500); await pret(p);
  ok((await etat(p)).enMarche, '« Retour à l\'île » : le dessin reprend');
  ok(p.erreurs.length === 0, 'aucune erreur ni avertissement dans la console' + (p.erreurs.length ? ' : ' + p.erreurs.join(' | ') : ''));
  await p.context().close();

  // ================= au clavier =================
  titre('au clavier');
  p = await ouvrirPage(b, { reducedMotion: 'reduce' });
  await p.goto(URL); await pret(p);
  const azC = (await etat(p)).az;
  await p.keyboard.press('ArrowRight'); await p.waitForTimeout(200);
  ok(Math.abs((await etat(p)).az - azC - 0.2) < 0.01, 'les flèches font tourner l\'île');
  await p.keyboard.press('Tab');
  ok(await p.evaluate(() => document.activeElement.classList.contains('saut')), 'clavier : la première tabulation propose « Aller à la liste des jeux »');
  await p.keyboard.press('Enter'); await p.waitForTimeout(900);
  await p.keyboard.press('Tab'); await p.keyboard.press('Tab');
  ok(await p.evaluate(() => document.activeElement.hasAttribute('data-defi')), 'clavier : de là, d\'abord le défi du jour');
  await p.keyboard.press('Tab');
  const cible = await p.evaluate(() => document.activeElement.getAttribute('href'));
  ok(await p.evaluate(() => document.activeElement.classList.contains('jeu')), 'clavier : de là, on arrive sur le premier jeu (' + cible + ')');
  await Promise.all([p.waitForURL(u => !/ile-des-jeux/.test(u.toString()), { timeout: 30000 }), p.keyboard.press('Enter')]);
  ok(p.url().endsWith(cible.replace('..', '')), 'clavier : Entrée ouvre le jeu ' + p.url());
  ok(p.erreurs.length === 0, 'aucune erreur ni avertissement dans la console' + (p.erreurs.length ? ' : ' + p.erreurs.join(' | ') : ''));
  await p.context().close();

  // ================= un dossier de jeu pas encore en ligne : lieu en chantier =================
  titre('un jeu pas encore en ligne (dossier absent simulé)');
  p = await ouvrirPage(b, { reducedMotion: 'reduce' });
  await p.route('**/jeu-patisserie/', r => r.fulfill({ status: 404, body: '' }));
  await p.goto(URL); await pret(p);
  a = await amener(p, 'patisserie', 1180, 820);
  ok(a.ouvert === false, 'le lieu est fermé quand son dossier répond 404');
  await p.mouse.click(a.x, a.y); await p.waitForTimeout(500);
  ok((await etat(p)).lieu === 'patisserie' && !(await p.locator('#etiquette .jouer').isVisible()), 'lieu en chantier : « ' + await p.locator('#etiquette .quoi').textContent() + ' », pas de bouton Jouer');
  a = await lieu(p, 'patisserie'); await p.waitForTimeout(700); await p.mouse.click(a.x, a.y); await p.waitForTimeout(500);
  ok(/ile-des-jeux\/$/.test(p.url()), 'un second clic sur un lieu en chantier n\'ouvre rien');
  ok(await p.locator('#liste-jeux a.jeu').count() === nJeux - 1 && /la pâtisserie/.test(await p.locator('#liste-jeux p.chantier').textContent()), 'la liste ne propose pas ce jeu et dit : « ' + await p.locator('#liste-jeux p.chantier').textContent() + ' »');
  await p.context().close();

  // ================= doigts (tablette), mouvement réduit =================
  titre('doigts, 1024 x 600, mouvement réduit');
  p = await ouvrirPage(b, { viewport: { width: 1024, height: 600 }, hasTouch: true, isMobile: true, reducedMotion: 'reduce' });
  await p.goto(URL); await pret(p);
  const cdp = await p.context().newCDPSession(p);
  const doigt = (type, pts) => cdp.send('Input.dispatchTouchEvent', { type, touchPoints: pts.map(([x, y], id) => ({ x, y, id })) });
  a = await lieu(p, 'horloge');
  await doigt('touchStart', [[700, 330]]); for (let i = 1; i <= 6; i++) await doigt('touchMove', [[700 - i * 30, 330]]); await doigt('touchEnd', []);
  await p.waitForTimeout(400);
  a2 = await lieu(p, 'horloge');
  ok(Math.abs(a2.x - a.x) > 40, `glisser du doigt fait tourner l'île (${a.x.toFixed(0)} → ${a2.x.toFixed(0)} px)`);
  ok((await etat(p)).lieu === null, 'un doigt qui glisse ne choisit pas de lieu');
  const d0 = Math.hypot(a2.x - (await lieu(p, 'marche')).x, a2.y - (await lieu(p, 'marche')).y);
  await doigt('touchStart', [[450, 300], [570, 300]]); for (let i = 1; i <= 6; i++) await doigt('touchMove', [[450 - i * 20, 300], [570 + i * 20, 300]]); await doigt('touchEnd', []);
  await p.waitForTimeout(400);
  const h3 = await lieu(p, 'horloge'), m3 = await lieu(p, 'marche');
  ok(Math.hypot(h3.x - m3.x, h3.y - m3.y) > d0 * 1.3, 'pincer avec deux doigts rapproche');
  ok((await etat(p)).lieu === null, 'pincer ne choisit pas de lieu');
  // tourner avec deux doigts
  const az0 = (await etat(p)).az;
  const tour = (k) => { const t = k * Math.PI / 18; return [[512 - 120 * Math.cos(t), 300 - 120 * Math.sin(t)], [512 + 120 * Math.cos(t), 300 + 120 * Math.sin(t)]]; };
  await doigt('touchStart', tour(0)); for (let i = 1; i <= 6; i++) await doigt('touchMove', tour(i)); await doigt('touchEnd', []);
  await p.waitForTimeout(300);
  e = await etat(p);
  ok(Math.abs(e.az - az0 - Math.PI / 3) < 0.15 && e.lieu === null, `tourner deux doigts d'un sixième de tour fait tourner l'île d'autant (${(e.az - az0).toFixed(2)} rad), sans choisir de lieu`);
  // trois doigts posés puis levés : rien ne casse, rien n'est choisi
  await doigt('touchStart', [[300, 300], [500, 320], [700, 300]]); await doigt('touchMove', [[310, 310], [505, 330], [690, 310]]); await doigt('touchEnd', []);
  await p.waitForTimeout(200);
  ok((await etat(p)).lieu === null, 'trois doigts à la fois : rien n\'est choisi');
  for (let n = 0; n < 20; n++) { a = await lieu(p, 'musee'); if (!a.cache && a.y > 150 && a.y < 500 && a.x > 190 && a.x < 960) break; await doigt('touchStart', [[600, 300]]); for (let i = 1; i <= 4; i++) await doigt('touchMove', [[600 - i * 25, 300]]); await doigt('touchEnd', []); await p.waitForTimeout(700); }
  await deuxFois(p, a.x, a.y, 'touch'); await p.waitForTimeout(400);
  e = await etat(p);
  ok(e.lieu === 'musee' && !e.enVol && /ile-des-jeux\/$/.test(p.url()), 'toucher deux fois très vite : le lieu est choisi, le jeu ne s\'ouvre pas par surprise (mouvement réduit : pas de vol)');
  await p.waitForTimeout(700);
  a = await lieu(p, 'musee');
  await Promise.all([p.waitForURL(/cartes/, { timeout: 30000 }), p.touchscreen.tap(a.x, a.y)]);
  ok(/cartes\/$/.test(p.url()), 'un second toucher, posé, ouvre le jeu : ' + p.url());
  await p.goBack(); await pret(p);
  ok((await etat(p)).lieu === 'musee', 'retour au toucher : on retrouve le lieu');
  ok(p.erreurs.length === 0, 'aucune erreur dans la console' + (p.erreurs.length ? ' : ' + p.erreurs.join(' | ') : ''));
  await p.context().close();

  // ================= la voix =================
  titre('la voix');
  const fausseVoix = () => {
    window.__dit = [];
    window.SpeechSynthesisUtterance = function (t) { this.text = t; };
    Object.defineProperty(window, 'speechSynthesis', { configurable: true, value: { getVoices: () => [{ lang: 'en-US' }, { lang: 'fr-FR', name: 'essai' }], cancel() {}, speak(u) { window.__dit.push(u.lang + ' ' + (u.voice && u.voice.name) + ' ' + u.text); }, addEventListener() {} } });
  };
  p = await ouvrirPage(b, { reducedMotion: 'reduce' }, fausseVoix);
  await p.goto(URL); await pret(p);
  ok(await p.locator('#bouton-son').isVisible(), 'le bouton de la voix est là quand le navigateur sait parler');
  a = await amener(p, 'horloge', 1180, 820); await p.mouse.click(a.x, a.y); await p.waitForTimeout(300);
  let dit = await p.evaluate(() => window.__dit);
  ok(dit.length === 1 && /^fr-FR essai L'horloge du réveillon\. Tourner les aiguilles/.test(dit[0]), 'toucher un lieu : la voix française dit le nom du jeu et ce qu\'on y fait — « ' + dit[0] + ' »');
  await p.click('#bouton-son'); await p.click('#retour'); await p.waitForTimeout(200);
  a = await amener(p, 'marche', 1180, 820); await p.mouse.click(a.x, a.y); await p.waitForTimeout(300);
  dit = await p.evaluate(() => window.__dit);
  ok(dit.length === 1 && (await etat(p)).muet && await p.evaluate(() => localStorage.getItem('ile-des-jeux:muet')) === '1', 'voix coupée : plus un mot, et le choix est gardé (ile-des-jeux:muet)');
  await p.reload(); await pret(p);
  ok((await etat(p)).muet && await p.locator('#bouton-son').getAttribute('aria-pressed') === 'false' && (await p.evaluate(() => window.__dit)).length === 0, 'rechargement : la voix reste coupée, rien n\'est dit tout seul');
  await p.click('#bouton-son'); await p.waitForTimeout(200);
  dit = await p.evaluate(() => window.__dit);
  ok(dit.length === 1 && /Le marché de Noël/.test(dit[0]), 'voix rallumée : elle redit le jeu affiché — « ' + dit[0].slice(12, 60) + '… »');
  await p.click('#quartiers button[data-q="sciences"]'); await p.waitForTimeout(300);
  dit = await p.evaluate(() => window.__dit);
  ok(/Sciences et nature$/.test(dit[dit.length - 1]), 'un quartier : la voix dit son nom');
  ok(p.erreurs.length === 0, 'aucune erreur dans la console' + (p.erreurs.length ? ' : ' + p.erreurs.join(' | ') : ''));
  await p.context().close();

  p = await ouvrirPage(b, { reducedMotion: 'reduce' }, () => { Object.defineProperty(window, 'speechSynthesis', { configurable: true, value: undefined }); window.SpeechSynthesisUtterance = undefined; });
  await p.goto(URL); await pret(p);
  a = await amener(p, 'horloge', 1180, 820); await p.mouse.click(a.x, a.y); await p.waitForTimeout(300);
  ok(!(await p.locator('#bouton-son').isVisible()) && (await etat(p)).lieu === 'horloge' && p.erreurs.length === 0, 'navigateur sans speechSynthesis : pas de bouton de voix, tout le reste marche, aucune erreur' + (p.erreurs.length ? ' : ' + p.erreurs.join(' | ') : ''));
  await p.context().close();

  p = await ouvrirPage(b, { reducedMotion: 'reduce' }, () => {
    window.SpeechSynthesisUtterance = function () { throw new Error('voix en panne'); };
    Object.defineProperty(window, 'speechSynthesis', { configurable: true, value: { getVoices() { throw new Error('panne'); }, cancel() { throw new Error('panne'); }, speak() { throw new Error('panne'); } } });
  });
  await p.goto(URL); await pret(p);
  a = await amener(p, 'horloge', 1180, 820); await p.mouse.click(a.x, a.y); await p.waitForTimeout(300);
  await p.click('#bouton-son'); await p.click('#bouton-son'); await p.click('#retour');
  ok((await etat(p)).lieu === null && p.erreurs.length === 0, 'synthèse vocale qui lève des exceptions : l\'île continue sans rien dire, aucune erreur' + (p.erreurs.length ? ' : ' + p.erreurs.join(' | ') : ''));
  await p.context().close();

  // ================= stockage interdit =================
  titre('stockage interdit');
  p = await ouvrirPage(b, { reducedMotion: 'reduce' }, () => {
    const refus = () => { throw new DOMException('stockage refusé', 'SecurityError'); };
    Object.defineProperty(window, 'localStorage', { configurable: true, get: refus });
    Object.defineProperty(window, 'sessionStorage', { configurable: true, get: refus });
  });
  await p.goto(URL); await pret(p);
  a = await amener(p, 'horloge', 1180, 820); await p.mouse.click(a.x, a.y); await p.waitForTimeout(300);
  if (await p.locator('#bouton-son').isVisible()) { await p.click('#bouton-son'); await p.click('#bouton-son'); }
  e = await etat(p);
  await p.click('#retour'); await p.click('#quartiers button[data-q="lettres"]'); await p.waitForTimeout(200);
  ok(e.lieu === 'horloge' && (await etat(p)).quartier === 'lettres' && p.erreurs.length === 0, 'localStorage et sessionStorage qui lèvent une exception : on choisit, on coupe la voix, on vole, aucune erreur' + (p.erreurs.length ? ' : ' + p.erreurs.join(' | ') : ''));
  await p.context().close();

  // ================= WebGL : perdu, rendu, absent ; modèle introuvable =================
  titre('WebGL et modèle');
  p = await ouvrirPage(b);
  await p.goto(URL); await pret(p);
  await p.evaluate(() => { window.__perte = ileDesJeux.renderer.getContext().getExtension('WEBGL_lose_context'); window.__perte.loseContext(); });
  await p.waitForTimeout(900);
  e = await etat(p);
  ok(!e.enMarche && !(await p.evaluate(() => document.documentElement.classList.contains('sans-3d'))), 'contexte WebGL perdu : le dessin s\'arrête et on attend, sans tout jeter');
  await p.evaluate(() => window.__perte.restoreContext());
  await p.waitForTimeout(2500);
  const i1 = (await etat(p)).images; await p.waitForTimeout(1500);
  e = await etat(p);
  const c2 = await couleurs(p);
  ok(e.enMarche && e.images > i1 && c2.nuances > 150 && c2.vert > 0.03, `contexte WebGL rendu : l'île se redessine (${c2.nuances} nuances, ${(c2.vert * 100).toFixed(0)} % de vert)`);
  a = await amener(p, 'horloge', 1180, 820); await p.mouse.click(a.x, a.y); await p.waitForTimeout(400);
  ok((await etat(p)).lieu === 'horloge', 'après le retour du contexte, on choisit un lieu comme avant');
  await p.evaluate(() => window.__perte.loseContext());
  await p.waitForTimeout(4800);
  ok(await p.evaluate(() => document.documentElement.classList.contains('sans-3d')) && !(await p.locator('#toile').isVisible()) && await p.locator('#liste-jeux a.jeu').count() === nJeux && !(await p.locator('#etiquette').isVisible()),
    'contexte perdu pour de bon : au bout de 4 s la page devient la liste (' + await p.locator('#liste-jeux a.jeu').count() + ' liens)');
  ok(p.erreurs.filter(x => !/Context Lost|context lost|CONTEXT_LOST/i.test(x)).length === 0, 'aucune erreur de la page pendant la perte du contexte' + (p.erreurs.length ? ' (messages du navigateur : ' + p.erreurs.length + ')' : ''));
  await p.context().close();

  p = await ouvrirPage(b, null, () => { const vrai = HTMLCanvasElement.prototype.getContext; HTMLCanvasElement.prototype.getContext = function (t) { return /webgl/.test(t) ? null : vrai.apply(this, arguments); }; });
  await p.goto(URL); await p.waitForSelector('#liste-jeux a.jeu');
  ok(await p.evaluate(() => document.documentElement.classList.contains('sans-3d')) && !(await p.locator('#toile').isVisible()) && !(await p.locator('#chargement').isVisible()), 'WebGL refusé par le navigateur : la page est la liste (' + await p.locator('#liste-jeux a.jeu').count() + ' liens), pas d\'écran d\'attente bloqué');
  await p.keyboard.press('Tab');
  const ordre = [];
  for (let i = 0; i < 4; i++) { if (i) await p.keyboard.press('Tab'); ordre.push(await p.evaluate(() => { const e = document.activeElement; return e.hasAttribute('data-defi') ? 'defi' : e.classList.contains('jeu') ? 'jeu' : e.id; })); }
  ok(ordre.join() === 'vers-plan,vers-village,defi,jeu', 'sans 3D, la tabulation va au plan, au village, au défi du jour, puis au premier jeu (' + ordre.join() + ')');
  ok(p.erreurs.filter(x => !/THREE\.WebGLRenderer|WebGL context/.test(x)).length === 0, 'aucune erreur de la page (hors message de three.js)');
  await p.context().close();

  p = await ouvrirPage(b);
  await p.route('**/ile.glb*', r => r.abort());
  await p.goto(URL); await p.waitForFunction(() => document.documentElement.classList.contains('sans-3d'), null, { timeout: 30000 });
  ok(!(await p.locator('#toile').isVisible()) && !(await p.locator('#chargement').isVisible()) && await p.locator('#liste-jeux a.jeu').count() === nJeux, 'modèle ile.glb introuvable : la page devient la liste (' + await p.locator('#liste-jeux a.jeu').count() + ' liens)');
  await p.context().close();

  // ================= au doigt, tablette debout : la fiche apparaît sous le doigt =================
  titre('doigt, 820 x 1180 : un lieu touché là où « Jouer » va apparaître');
  p = await ouvrirPage(b, { viewport: { width: 820, height: 1180 }, hasTouch: true, isMobile: true, reducedMotion: 'reduce' });
  await p.goto(URL); await pret(p);
  await p.evaluate(() => ileDesJeux.choisir('horloge')); await p.waitForTimeout(200);
  const rj = await p.evaluate(() => { const r = document.querySelector('#etiquette .jouer').getBoundingClientRect(); return { x: r.left, y: r.top, r: r.right, b: r.bottom }; });
  await p.evaluate(() => document.getElementById('retour').click()); await p.waitForTimeout(200);
  let dessous = null;
  for (let n = 0; n < 40 && !dessous; n++) {
    dessous = (await p.evaluate(() => ileDesJeux.lieux())).find(v => !v.cache && v.x > rj.x + 6 && v.x < rj.r - 6 && v.y > rj.y + 6 && v.y < rj.b - 6);
    if (!dessous) { await p.keyboard.press('ArrowRight'); await p.waitForTimeout(150); }
  }
  if (dessous) {
    await p.touchscreen.tap(dessous.x, dessous.y); await p.waitForTimeout(900);
    const reste = /ile-des-jeux\/$/.test(p.url());
    e = reste ? await etat(p) : {};
    ok(reste && e.lieu === dessous.nom && await p.locator('#etiquette').isVisible(), `toucher « ${dessous.nom} » sous le futur bouton « Jouer » : la fiche s'ouvre, le jeu ne part pas tout seul (${p.url().split('/').slice(-2)[0]})`);
    if (reste) {
      await p.waitForTimeout(300);
      await p.locator('#etiquette .jouer').tap(); await p.waitForURL(u => !/ile-des-jeux\/$/.test(u.pathname), { timeout: 15000 }).catch(() => {});
      ok(!/ile-des-jeux\/$/.test(p.url()), 'un instant plus tard, « Jouer » ouvre bien le jeu (' + p.url().split('/').slice(-2)[0] + ')');
    }
  } else ok(false, 'aucun lieu ne passe sous le bouton « Jouer » : essai à revoir');
  await p.context().close();

  // ================= au doigt, téléphone : les lieux sont trop serrés, la vue s'approche d'abord =================
  titre('doigt, 390 x 844 : lieux serrés');
  p = await ouvrirPage(b, { viewport: { width: 390, height: 844 }, hasTouch: true, isMobile: true });
  await p.goto(URL); await pret(p);
  L = (await p.evaluate(() => ileDesJeux.lieux())).filter(v => !v.cache && v.y > 150 && v.y < 700);
  const ecartDe = (v, tous) => Math.min(...tous.filter(w => w.nom !== v.nom).map(w => Math.hypot(w.x - v.x, w.y - v.y)));
  const serre = L.find(v => ecartDe(v, L) < 36);
  if (serre) {
    const d0 = (await etat(p)).dist;
    await p.touchscreen.tap(serre.x, serre.y); await p.waitForTimeout(300);
    e = await etat(p);
    ok(e.lieu === null && e.pres && e.enVol && await p.locator('#retour').isVisible(), `toucher « ${serre.nom} », à ${ecartDe(serre, L).toFixed(0)} px de son voisin : rien n'est choisi au hasard, la vue s'approche, « Toute l'île » est là`);
    await pose(p);
    const pres = await p.evaluate(() => ileDesJeux.lieux()), moi = pres.find(v => v.nom === serre.nom);
    ok((await etat(p)).dist < d0 * 0.8 && ecartDe(moi, pres.filter(v => !v.cache)) >= 44, `de près, le lieu a de la place pour un doigt : ${ecartDe(moi, pres.filter(v => !v.cache)).toFixed(0)} px jusqu'au voisin`);
    await p.touchscreen.tap(moi.x, moi.y); await p.waitForTimeout(300);
    e = await etat(p);
    ok(e.lieu === serre.nom && !e.pres && await p.locator('#etiquette').isVisible(), 'le toucher suivant choisit ce lieu, sa fiche s\'ouvre');
    await p.evaluate(() => document.getElementById('retour').click()); await pose(p);
    e = await etat(p);
    ok(e.lieu === null && !e.pres && Math.abs(e.dist - d0) < 1, '« Toute l\'île » ramène la vue d\'ensemble');
  } else ok(false, 'aucun lieu serré sur un téléphone : essai à revoir');
  ok(p.erreurs.length === 0, 'aucune erreur ni avertissement dans la console' + (p.erreurs.length ? ' : ' + p.erreurs.join(' | ') : ''));
  await p.context().close();

  }
  // ================= chaque lieu, un par un : le toucher ouvre la bonne fiche =================
  for (const [l, h, auDoigt, morceau] of [[1180, 820, false, 2], [820, 1180, true, 3], [390, 844, true, 4]]) {
    if (!partie(morceau)) continue;
    titre(`${l} x ${h}, ${auDoigt ? 'au doigt' : 'à la souris'} : toucher chaque lieu, un par un`);
    p = await ouvrirPage(b, { viewport: { width: l, height: h }, reducedMotion: 'reduce', hasTouch: auDoigt, isMobile: auDoigt });
    await p.goto(URL); await pret(p);
    const jeux = await p.evaluate(() => ILE_DES_JEUX.jeux.filter(j => j.lieu).map(j => ({ lieu: j.lieu, dossier: j.dossier, titre: j.titre, nom: ILE_DES_JEUX.lieux[j.lieu] })));
    const attente = await p.evaluate(() => ILE_DES_JEUX.enAttente || []);
    const rates = []; let approches = 0;
    for (const j of jeux) {
      e = await etat(p);
      if (e.lieu || e.pres) { await p.evaluate(() => document.getElementById('retour').click()); await pose(p); await dessine(p); }
      let v;
      for (let n = 0; n < 60; n++) {                      // tourner l'île jusqu'à ce que le lieu soit touchable, hors des boutons
        v = await lieu(p, j.lieu);
        if (v && !v.cache && v.x > 36 && v.x < l - 36 && v.y > 150 && v.y < h - 150) {
          await dessine(p);                               // et que la vue soit posée : on vise là où le lieu est vraiment
          const w = await lieu(p, j.lieu);
          if (!w.cache && Math.hypot(w.x - v.x, w.y - v.y) < 2) break;
          continue;
        }
        await p.keyboard.press('ArrowRight'); await dessine(p);
      }
      if (!v || v.cache) { rates.push(j.lieu + ' (jamais touchable)'); continue; }
      const touche = (x, y) => auDoigt ? p.touchscreen.tap(x, y) : p.mouse.click(x, y);
      await touche(v.x, v.y); await p.waitForTimeout(200);
      e = await etat(p);
      if (auDoigt && e.pres && !e.lieu) {                 // lieux trop serrés pour un doigt : la vue s'est approchée d'abord
        approches++;
        await pose(p); await dessine(p);
        v = await lieu(p, j.lieu);
        await touche(v.x, v.y); await p.waitForTimeout(200);
        e = await etat(p);
      }
      const fiche = await p.evaluate(() => { const et = document.getElementById('etiquette'); return { vue: !et.hidden, ou: et.querySelector('.ou').textContent, h2: et.querySelector('h2').textContent, lien: et.querySelector('.jouer').getAttribute('href') }; });
      if (e.lieu !== j.lieu || !fiche.vue || fiche.h2 !== j.titre || fiche.ou !== j.nom || fiche.lien !== '../' + j.dossier + '/' || !/ile-des-jeux\/$/.test(p.url()))
        rates.push(`${j.lieu} (choisi : ${e.lieu}, fiche : ${fiche.vue ? fiche.ou + ' / ' + fiche.h2 + ' / ' + fiche.lien : 'aucune'})`);
    }
    ok(rates.length === 0, `les ${jeux.length} lieux touchés un par un ouvrent chacun leur fiche (nom du lieu, titre du jeu, lien)` + (auDoigt ? `, dont ${approches} après une approche de la vue` : '') + (rates.length ? ' — ratés : ' + rates.join(' ; ') : ''));
    // les lieux bâtis pour des jeux à venir sont du décor : les toucher n'ouvre rien
    const noms = (await p.evaluate(() => ileDesJeux.lieux())).map(v => v.nom);
    ok(attente.every(n => noms.indexOf(n) < 0), `les ${attente.length} lieux en attente de leur jeu (${attente.join(', ')}) ne se touchent pas encore`);
    ok(p.erreurs.length === 0, 'aucune erreur ni avertissement dans la console' + (p.erreurs.length ? ' : ' + p.erreurs.join(' | ') : ''));
    await p.context().close();
  }

  // ================= cinq tailles d'écran =================
  for (const [l, h] of partie(5) ? TAILLES : []) {
    titre(`${l} x ${h}`);
    const tactile = l < 900 || h < 500;
    p = await ouvrirPage(b, { viewport: { width: l, height: h }, reducedMotion: 'reduce', hasTouch: tactile, isMobile: tactile });
    await p.goto(URL); await pret(p); await p.waitForTimeout(500);
    L = await p.evaluate(() => ileDesJeux.lieux());
    const dehors = L.filter(v => v.x < 12 || v.x > l - 12 || v.y < 70 || v.y > h - 76).map(v => v.nom);
    ok(dehors.length === 0, 'à l\'arrivée, tous les lieux sont dans l\'écran, hors des boutons' + (dehors.length ? ' — hors champ : ' + dehors.join(', ') : ''));
    const boite = (s) => p.evaluate((s) => [...document.querySelectorAll(s)].filter(e => e.offsetParent && !e.closest('[hidden]')).map(e => { const r = e.getBoundingClientRect(); return { n: (e.id || e.className || e.textContent.trim()).toString().slice(0, 24), x: r.left, y: r.top, r: r.right, b: r.bottom, l: r.width, h: r.height }; }), s);
    const croise = (a, c) => a.x < c.r - 1 && c.x < a.r - 1 && a.y < c.b - 1 && c.y < a.b - 1;
    let soucis = [];
    for (const nom of L.map(v => v.nom)) {
      await p.evaluate((n) => ileDesJeux.choisir(n), nom); await p.waitForTimeout(120);
      const m = await p.evaluate(() => {
        const R = (e) => { const r = e.getBoundingClientRect(); return { x: r.left, y: r.top, r: r.right, b: r.bottom, l: r.width, h: r.height }; };
        const et = document.getElementById('etiquette'), q = (s) => et.querySelector(s);
        const texte = (e) => { const g = document.createRange(); g.selectNodeContents(e); return [...g.getClientRects()].map(r => ({ x: r.left, y: r.top, r: r.right, b: r.bottom })); };
        return { et: R(et), sc: R(document.getElementById('scene')), fermer: R(q('.fermer')), jouer: R(q('.jouer')), retour: R(document.getElementById('retour')), barre: R(document.querySelector('.outils')),
          textes: [].concat(texte(q('.ou')), texte(q('h2')), texte(q('.quoi'))), coupe: ['.ou', 'h2', '.quoi'].some(s => q(s).scrollWidth > q(s).clientWidth + 1 || q(s).getBoundingClientRect().bottom > et.getBoundingClientRect().bottom),
          quartiers: [...document.querySelectorAll('#quartiers button')].filter(b => b.offsetParent).map(R), cam: ileDesJeux.etat().camY, moi: ileDesJeux.lieux().find(v => v.nom === ileDesJeux.etat().lieu) };
      });
      const s = [];
      if (m.et.x < 0 || m.et.r > l || m.et.y < 0 || m.et.b > m.sc.b) s.push('étiquette hors de l\'écran');
      if (m.coupe) s.push('texte coupé');
      if (m.textes.some(t => croise(t, m.fermer))) s.push('la croix recouvre le texte');
      if (m.jouer.h < 44 || m.fermer.l < 44 || m.fermer.h < 44) s.push('bouton trop petit');
      if (croise(m.et, m.retour) || croise(m.et, m.barre)) s.push('l\'étiquette recouvre un bouton');
      if (m.quartiers.some(qr => croise(qr, m.et))) s.push('l\'étiquette recouvre les quartiers');
      if (m.cam < 3) s.push('caméra sous l\'eau');
      if (croise({ x: m.moi.x - 4, y: m.moi.y - 4, r: m.moi.x + 4, b: m.moi.y + 4 }, m.et) || m.moi.x < 0 || m.moi.x > l || m.moi.y < 60 || m.moi.y > h) s.push('le lieu est caché par l\'étiquette ou hors champ');
      if (s.length) soucis.push(nom + ' (' + s.join(', ') + ')');
    }
    ok(soucis.length === 0, `les ${L.length} étiquettes : dans l'écran, texte entier, croix à côté du texte, lieu visible` + (soucis.length ? ' — ' + soucis.join(' ; ') : ''));
    await p.evaluate(() => document.getElementById('retour').click()); await p.waitForTimeout(200);
    const petits = (await boite('#scene button, #scene a')).filter(x => x.l < 44 || x.h < 44).map(x => `${x.n} ${Math.round(x.l)}x${Math.round(x.h)}`);
    const boutons = await boite('.barre h1, .barre .outils > *');
    const chevauche = boutons.some((x, i) => boutons.some((y, j) => j > i && croise(x, y))) || boutons.some(x => x.x < 0 || x.r > l);
    ok(petits.length === 0 && !chevauche, 'boutons de l\'île : tous d\'au moins 44 px, sans chevauchement ni débordement' + (petits.length ? ' — ' + petits.join(', ') : ''));
    for (const qn of ['nombres', 'sciences', 'lettres', 'musique', 'monde']) {
      await p.evaluate((qn) => document.querySelector(`#quartiers button[data-q="${qn}"]`).scrollIntoView({ inline: 'center', block: 'nearest' }), qn);
      await p.click(`#quartiers button[data-q="${qn}"]`); await p.waitForTimeout(150);
      if ((await etat(p)).quartier !== qn) soucis.push('quartier ' + qn);
    }
    ok(soucis.length === 0 || !soucis.some(x => /^quartier/.test(x)), 'les cinq boutons de quartier se touchent et répondent');
    await p.evaluate(() => document.getElementById('retour').click());
    await p.evaluate(() => document.getElementById('liste').scrollIntoView({ behavior: 'instant' })); await p.waitForTimeout(700);
    const liste = await p.evaluate(() => ({ sw: document.documentElement.scrollWidth, cw: document.documentElement.clientWidth,
      petits: [...document.querySelectorAll('#liste a, #liste button')].filter(e => e.offsetParent).map(e => e.getBoundingClientRect()).filter(r => r.width < 44 || r.height < 44).length,
      coupes: [...document.querySelectorAll('#liste a.jeu b, #liste a.jeu span, #liste h3')].filter(e => e.scrollWidth > e.clientWidth + 1).length }));
    ok(liste.sw <= liste.cw && liste.petits === 0 && liste.coupes === 0, `la liste : pas de défilement horizontal (${liste.sw} ≤ ${liste.cw}), liens d'au moins 44 px, aucun texte coupé`);
    ok(p.erreurs.length === 0, 'aucune erreur ni avertissement dans la console' + (p.erreurs.length ? ' : ' + p.erreurs.join(' | ') : ''));
    await p.context().close();
  }
  await b.close();

  // ================= navigateur sans WebGL du tout =================
  titre('navigateur lancé sans WebGL');
  const b2 = await chromium.launch({ args: ['--disable-gpu', '--disable-3d-apis'] });
  p = await b2.newPage({ viewport: { width: 1024, height: 600 } });
  await p.goto(URL); await p.waitForSelector('#liste-jeux a.jeu');
  ok(await p.evaluate(() => document.documentElement.classList.contains('sans-3d')) && !(await p.locator('#toile').isVisible()), 'sans WebGL : la page est la liste (' + await p.locator('#liste-jeux a.jeu').count() + ' liens)');
  await p.waitForFunction(() => [...document.querySelectorAll('#liste-jeux img')].slice(0, 4).every(i => i.complete && i.naturalWidth > 0), null, { timeout: 20000 }).catch(() => {});
  ok(await p.evaluate(() => [...document.querySelectorAll('#liste-jeux img')].slice(0, 4).every(i => i.complete && i.naturalWidth > 0)), 'sans WebGL : les images de la liste se chargent');
  await b2.close();

  console.log(echecs ? `\n${echecs} ÉCHEC(S)` : '\nTout est OK.');
  process.exit(echecs ? 1 : 0);
})().catch(e => { console.log('ÉCHEC du script', e); process.exit(1); });
