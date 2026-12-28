/* Académia : les îles des jeux (academia/js/jeu/archipel.js), à pied et par la carte. node outils-jeux/archipel.js [LxH] [dossier d'images]
   Il vérifie : toutes les îles de jeux/monde.js, chaque jeu a son bâtiment et un chemin jusqu'à sa porte ; au doigt, le héros va devant et entre dans le bon jeu ;
   au retour il est devant le bâtiment ; les ponts et la carte mènent aux autres îles ; par la carte, on entre et l'on y revient ; la 2D garde la carte. */
const { chromium } = require('playwright'), http = require('http'), fs = require('fs'), path = require('path');
const [L, H] = (process.argv[2] || '1024x768').split('x').map(Number), dos = process.argv[3] || '', racine = path.join(__dirname, '..');
const T = { html: 'text/html', js: 'text/javascript', css: 'text/css', json: 'application/json', png: 'image/png', webp: 'image/webp', svg: 'image/svg+xml', jpg: 'image/jpeg' };
const ILES = require('../jeux/monde.js').ilots.length;
const PAR_CARTE = require('../jeux/monde.js').ilots.find(r => r.id === 'sciences').jeux[0];   // un jeu d'une autre île que celle du héros
let bons = 0, rates = 0; const ok = (v, m) => { if (v) bons++; else { rates++; console.log('  ÉCHEC ' + m); } };
(async () => {
  const srv = http.createServer((q, r) => { let f = path.join(racine, decodeURIComponent(q.url.split('?')[0])); if (f.endsWith('/')) f += 'index.html'; if (!f.startsWith(racine) || !fs.existsSync(f)) { r.writeHead(404); return r.end(); } r.writeHead(200, { 'Content-Type': T[f.split('.').pop()] || 'application/octet-stream' }); fs.createReadStream(f).pipe(r); }).listen(0);
  const site = `http://localhost:${srv.address().port}/`, b = await chromium.launch({ args: ['--use-angle=swiftshader', '--enable-unsafe-swiftshader'] });
  const cx = await b.newContext({ viewport: { width: L, height: H }, hasTouch: true, serviceWorkers: 'block' });
  await cx.addInitScript(() => { if (!localStorage.getItem('academia.vue')) localStorage.setItem('academia.vue', '3d'); if (!localStorage.getItem('joueurs-v1')) localStorage.setItem('joueurs-v1', JSON.stringify({ actif: 'jessai0', liste: [{ id: 'jessai0', nom: 'Léo', age: 8, perso: 'chat', couleur: '#3f78cf' }] })); });
  const p = await cx.newPage(), err = []; p.setDefaultTimeout(45000); p.on('pageerror', e => err.push(String(e.stack || e.message || e).slice(0, 400)));
  const photo = async n => { if (dos) await p.screenshot({ path: path.join(dos, `archipel-${L}-${n}.png`) }); };
  const calme = () => p.evaluate(() => { document.getElementById('bulleVillage').hidden = true; if (dialogueOuvert()) fermerDialogue(); });
  const surIle = id => p.waitForFunction(id => { const s = JEU.scene.getScene('monde'), M = typeof VUE === 'object' && VUE.moteur && VUE.moteur.etat().M; return s && s.archipel === id && M && M.pret && M.ne === s.naissance; }, id).then(() => p.waitForTimeout(700));
  const ou = () => p.evaluate(() => { const s = JEU.scene.getScene('monde'); return [s.case.x, s.case.y]; });
  await p.goto(site + 'academia/'); await p.waitForFunction(() => window.__jeuPret && window.__pret);
  await p.evaluate(() => { const q = creerProfil('Léo', 8); placer(q); ajouterCompagnon('plumix', 5); ajouterCompagnon('cavalin', 5); P().lieu = 'archipel_nombres'; sauver(); entrerMonde(); }); await surIle('nombres'); await photo('debut');
  // the maps: every game once, a way to every door, both bridges and the landing stage
  const cartes = await p.evaluate(() => ILES.map(i => { const c = construireCarteArchipel(i.id), vu = new Set([c.depart.x + ',' + c.depart.y]), f = [[c.depart.x, c.depart.y]]; while (f.length) { const [x, y] = f.shift(); for (const [a, b] of [[0, 1], [1, 0], [0, -1], [-1, 0]]) { const k = (x + a) + ',' + (y + b); if (x + a >= 0 && y + b >= 0 && x + a < LARG && y + b < HAUT && !c.bloque[y + b][x + a] && !vu.has(k)) { vu.add(k); f.push([x + a, y + b]); } } } return { id: i.id, n: c.batiments.length, jeux: i.jeux.length, fermes: c.portes.filter(d => !vu.has(d.x + ',' + d.y)).map(d => d.region), chevauche: c.batiments.some((q, k) => c.batiments.some((r, l) => l > k && Math.abs(q.x0 - r.x0) < 6 && Math.abs(q.y0 - r.y0) < 5)) }; }));
  ok(cartes.length === ILES, 'îles : ' + cartes.length); cartes.forEach(c => { ok(c.n === c.jeux && !c.chevauche, c.id + ' : bâtiments'); ok(!c.fermes.length, c.id + ' : sans chemin : ' + c.fermes); });
  // on foot, the finger on a building
  await calme(); const doigt = d => p.evaluate(d => { const M = VUE.moteur.etat().M, b = JEU.scene.getScene('monde').carte.batiments.find(q => q.jeu === d), v = M.cam.position.clone().set(b.x, 1, b.z).project(M.cam); return [(v.x + 1) / 2 * innerWidth, (1 - v.y) / 2 * innerHeight]; }, d);
  const pres = await p.evaluate(() => ileDe('nombres').jeux[0]), but = await doigt(pres); await p.touchscreen.tap(...but); await p.waitForTimeout(400); await photo('marche');
  await p.waitForURL(u => u.pathname.includes('/' + pres + '/')).then(() => ok(true), () => ok(false, 'à pied : n’entre pas dans ' + pres));
  // back: in front of it
  await p.waitForLoadState(); await p.evaluate(() => { const a = document.createElement('a'); a.href = '../jeux/'; document.body.append(a); a.click(); }); await p.waitForURL(u => u.pathname.includes('/academia/')); await surIle('nombres'); await calme();
  ok(await p.evaluate(d => { const s = JEU.scene.getScene('monde'); return s.carte.batiments.find(b => b.jeu === d).devant.some(c => c.x === s.case.x && c.y === s.case.y); }, pres), 'retour : pas devant le bâtiment ' + await ou()); await photo('retour');
  // walking past a door opens nothing
  await p.evaluate(() => { const s = JEU.scene.getScene('monde'); s.dir = 'droite'; s.maison.porte(ileDe('nombres').jeux[0]); }); await p.waitForTimeout(300); ok(/academia/.test(p.url()), 'une porte frôlée s’ouvre');
  // the bridge
  await p.evaluate(() => JEU.scene.getScene('monde').allerVers(LARG - 1, ARCHIPEL.pont)); await surIle('lettres').then(() => ok(true), () => ok(false, 'le pont ne mène pas à l’île voisine')); ok((await ou())[0] < 4, 'arrivée au mauvais pont'); await calme(); await photo('pont');
  // the map: an island, a walk, a game, and back on the map
  await p.tap('#btnCarte'); await p.waitForSelector('#passages .passage-ile'); await p.waitForTimeout(900); await photo('carte'); ok(await p.locator('.passage-ile').count() === ILES, 'carte : toutes les îles');
  await p.tap('.passage-ile[data-ile="nature"]'); await p.waitForTimeout(900); await photo('carte-ile'); ok(await p.locator('.passage').count() === await p.evaluate(() => ileDe('nature').jeux.length), 'carte : jeux de l’île');
  ok(await p.evaluate(() => [...document.querySelectorAll('#passages button:not([hidden])')].every(b => { const r = b.getBoundingClientRect(); return r.width >= 44 && r.height >= 44 && r.left >= -1 && r.right <= innerWidth + 1; })), 'carte : bouton trop petit ou coupé');
  await p.tap('#btnPromener'); await surIle('nature').then(() => ok(true), () => ok(false, 'S’y promener')); await calme(); await photo('nature');
  await p.tap('#btnCarte'); await p.tap('.passage-ile[data-ile="sciences"]'); await p.tap('.passage[data-jeu="' + PAR_CARTE + '"]'); await p.waitForTimeout(300); await p.tap('#btnPasser'); await p.waitForURL(u => u.pathname.includes('/' + PAR_CARTE + '/')).then(() => ok(true), () => ok(false, 'carte : n’entre pas'));
  await p.waitForLoadState(); await p.evaluate(() => { const a = document.createElement('a'); a.href = '../jeux/'; document.body.append(a); a.click(); }); await p.waitForURL(u => u.pathname.includes('/academia/')); await p.waitForFunction(() => ecranCourant === 'passages' && PASSAGES.ile === 'sciences').then(() => ok(true), () => ok(false, 'retour : pas sur la carte'));
  // the ferryman, the village
  await p.tap('#btnFermerPassages'); await surIle('nature'); await calme(); await p.evaluate(() => { const s = JEU.scene.getScene('monde'); s.parler(s.pnj[0]); }); ok(await p.evaluate(() => dialogueOuvert()), 'le passeur se tait'); await p.evaluate(() => { fermerDialogue(); franchirPorte('village'); }); await p.waitForFunction(() => { const s = JEU.scene.getScene('monde'); return s.lieu === 'village' && s.sys.isActive(); });
  // in 2D: the map stays, no island to walk on
  await p.evaluate(() => { P().lieu = 'archipel_nature'; entrerMonde(); }); await surIle('nature'); await p.evaluate(() => VUE.changer()); await p.waitForFunction(() => JEU.scene.getScene('monde').lieu === 'village').then(() => ok(true), () => ok(false, '2D : resté sur l’île vide'));
  ok(!err.length, 'erreurs : ' + err.join(' | ')); console.log(`Archipel ${L}x${H} : ${bons} contrôles, ${rates} échec(s).`); await b.close(); srv.close(); process.exit(rates ? 1 : 0);
})().catch(e => { console.log('  ÉCHEC ' + e.message.slice(0, 400)); process.exit(1); });
