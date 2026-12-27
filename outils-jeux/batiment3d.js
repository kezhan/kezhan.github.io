/* Académia en 3D : un robot parcourt un grand bâtiment (academia/js/jeu/grand_batiment.js), au doigt, du paillasson au trésor.
   node outils-jeux/batiment3d.js [LxH] [région] [dossier d'images]
   Il vérifie : rien ne se passe avant la bonne réponse, chaque passage s'ouvre ensuite et se franchit, une erreur ne ferme rien,
   la croix ressort, tout est gardé après un rechargement, le trésor donne sa ceinture, le gong recommence, la 2D garde sa pièce. */
const { chromium } = require('playwright'), http = require('http'), fs = require('fs'), path = require('path');
const [L, H] = (process.argv[2] || '1024x768').split('x').map(Number), region = process.argv[3] || 'dojo', dos = process.argv[4] || '';
const racine = path.join(__dirname, '..'), T = { html: 'text/html', js: 'text/javascript', css: 'text/css', json: 'application/json', png: 'image/png', webp: 'image/webp', svg: 'image/svg+xml', glb: 'model/gltf-binary', woff2: 'font/woff2' };
let bons = 0, ratés = 0; const ok = (v, m) => { if (v) bons++; else { ratés++; console.log('  ÉCHEC ' + m); } };
(async () => {
  const srv = http.createServer((q, r) => { let f = path.join(racine, decodeURIComponent(q.url.split('?')[0])); if (f.endsWith('/')) f += 'index.html'; if (!f.startsWith(racine) || !fs.existsSync(f)) { r.writeHead(404); return r.end(); } r.writeHead(200, { 'Content-Type': T[f.split('.').pop()] || 'application/octet-stream' }); fs.createReadStream(f).pipe(r); }).listen(0);
  const url = `http://localhost:${srv.address().port}/academia/`, b = await chromium.launch({ args: ['--use-angle=swiftshader', '--enable-unsafe-swiftshader'] });
  const cx = await b.newContext({ viewport: { width: L, height: H }, hasTouch: true, serviceWorkers: 'block' });
  await cx.addInitScript(() => { if (!localStorage.getItem('academia.vue')) localStorage.setItem('academia.vue', '3d'); if (!localStorage.getItem('joueurs-v1')) localStorage.setItem('joueurs-v1', JSON.stringify({ actif: 'jessai0', liste: [{ id: 'jessai0', nom: 'Léo', age: 8, perso: 'chat', couleur: '#e2543b', tenue: {} }] })); });
  const p = await cx.newPage(), err = []; p.setDefaultTimeout(30000);
  p.on('pageerror', e => { if (e.stack || e.message) err.push(String(e.stack || e.message).slice(0, 400)); }); p.on('console', m => { if (m.type() === 'error' && !/ERR_|Failed to load/.test(m.text())) err.push(m.text().slice(0, 300)); });
  const pret = () => p.waitForFunction(() => { const s = JEU.scene.getScene('monde'); if (!VUE.moteur || !s) return false; const M = VUE.moteur.etat().M; return M && M.pret && M.ne === s.naissance && M.grand; });
  const ouvrir = async neuf => { await p.goto(url); await p.waitForFunction(() => window.__jeuPret); await p.evaluate(([neuf, r]) => { if (neuf) { const q = creerProfil('Léo', 8); placer(q); ajouterCompagnon('plumix', 5); ajouterCompagnon('cavalin', 5); P().lieu = 'maison_' + r; } else choisirProfil(Object.keys(E.profils)[0]); entrerMonde(); }, [neuf, region]); await pret(); await p.waitForTimeout(800); };
  const photo = async n => { if (dos) await p.screenshot({ path: path.join(dos, `${region}-${L}-${n}.png`) }); };
  const calme = async () => { await p.evaluate(() => { document.getElementById('bulleVillage').hidden = true; if (dialogueOuvert()) fermerDialogue(); }); };
  // le doigt : le point de l'écran où se voit une case (ou le milieu d'un passage) ; s'il est hors champ, le robot s'en approche
  const point = (x, y, dy = 0) => p.evaluate(([x, y, dy]) => { const M = VUE.moteur.etat().M, v = M.cam.position.clone().set(x + .5, hauteurCase(x, y + .5) + dy, y + .5).project(M.cam); return [(v.x + 1) / 2 * innerWidth, (1 - v.y) / 2 * innerHeight, document.elementFromPoint((v.x + 1) / 2 * innerWidth, (1 - v.y) / 2 * innerHeight)?.id]; }, [x, y, dy]);
  const ou = () => p.evaluate(() => { const s = JEU.scene.getScene('monde'); return [s.case.x, s.case.y]; });
  const arret = async () => { await p.waitForTimeout(300); let a = ''; for (let i = 0; i < 60; i++) { await p.waitForTimeout(250); const s = await p.evaluate(() => { const s = JEU.scene.getScene('monde'); return ecranCourant !== 'monde' ? 'fini' : s.enMarche ? '' : 'fini'; }); if (s === a && s) return; a = s; } };
  const aller = async (x, y) => { for (let i = 0; i < 6; i++) { await calme(); const c = await ou(); if (c[0] === x && c[1] === y) return true; let [a, b2, id] = await point(x, y, .05); if (id !== 'toile3d') { const d = Math.sign(y - c[1]) * 3; [a, b2, id] = await point(c[0] + Math.sign(x - c[0]) * 3, c[1] + d, .05); if (id !== 'toile3d') await p.evaluate(([x, y]) => JEU.scene.getScene('monde').allerVers(x, y), [x, y]); else await p.touchscreen.tap(a, b2); } else await p.touchscreen.tap(a, b2); await arret(); if (await p.evaluate(() => ecranCourant !== 'monde')) return false; } const c = await ou(); return c[0] === x && c[1] === y; };
  const repondre = async juste => {
    await p.waitForSelector('#panneauPassage:not(.cache) .question, #panneauPassage:not(.cache) .exercice'); await p.waitForTimeout(900);
    const vu = await p.evaluate(() => { const l = [...document.querySelectorAll('#panneauPassage .reponse')].map(b => b.getBoundingClientRect()); return { forme: !l.length || !!document.querySelector('#panneauPassage .exercice'), dehors: l.some(r => r.left < -1 || r.right > innerWidth + 1 || r.width < 44 || r.height < 40), deborde: document.getElementById('panneauPassage').scrollWidth > innerWidth + 1 }; });
    ok(!vu.dehors && !vu.deborde, 'réponses hors de l’écran');
    if (vu.forme) return 'forme';
    await p.waitForFunction(() => [...document.querySelectorAll('#panneauPassage .reponse')].every(b => !b.disabled));
    await p.evaluate(j => { const b = [...document.querySelectorAll('#panneauPassage .reponse')].find(b => (b.dataset.v === String(__q.reponse)) === j); b.click(); }, juste); if (!juste) await p.click('#panneauPassage .q-correction button, #panneauPassage button:has-text("compris")'); return 'ok';
  };
  const part = id => p.evaluate(([i, r]) => partPassage(passage(i), r), [id, region]);
  const touche = async id => { await p.waitForTimeout(500); await calme(); const [x, y, w, dy] = await p.evaluate(i => { const q = passage(i); return [q.x, q.y, q.w, { porte: 1.2, grille: 1.2, pont: -.1, escalier: 0, gong: 1.6 }[i] ?? .45]; }, id); let [a, b2, z] = await point(x + (w - 1) / 2, id === 'pont' ? y + 2 : y, dy); if (z !== 'toile3d') { ok(false, id + ' : hors de portée du doigt (' + z + ')'); return p.evaluate(i => JEU.scene.getScene('monde').maison.touche((passage(i).x + .5) * CASE, (passage(i).y + .5) * CASE), id); } await p.touchscreen.tap(a, b2); };
  // un passage : fermé d'abord, une erreur (sur demande), puis de bonnes réponses jusqu'à ce qu'il s'ouvre
  const passer = async (id, erreur) => {
    ok(await part(id) < 1, id + ' : déjà ouvert'); await touche(id); await p.waitForFunction(() => ecranCourant === 'passage').catch(() => ok(false, id + ' : pas de question')); await p.waitForTimeout(600);
    let n = 0, fautes = 0; while (await part(id) < 1 && n++ < 40) {
      const avant = await part(id), num = await p.evaluate(() => window.__qn); if (n > 1 && await p.evaluate(() => ecranCourant === 'monde')) break; let r = await repondre(!(erreur && !fautes));
      if (n === 1) await photo('q-' + id);
      if (r === 'forme') { await p.evaluate(() => { PASSAGE.sortir(); }); await p.waitForFunction(() => ecranCourant === 'monde'); await p.waitForTimeout(400); await touche(id); await p.waitForFunction(() => ecranCourant === 'passage'); continue; }
      if (erreur && !fautes) { fautes++; await p.waitForFunction(q => window.__qn > q, num); ok(await part(id) === avant, id + ' : une erreur a changé le passage'); continue; }
      await p.waitForFunction(([i, r, a, q]) => partPassage(passage(i), r) > a || window.__qn > q, [id, region, avant, num]); ok(await part(id) > avant, id + ' : bonne réponse sans effet');
      await p.waitForFunction(q => ecranCourant === 'monde' || window.__qn > q, num);
    }
    await p.waitForFunction(() => ecranCourant === 'monde'); ok(await part(id) >= 1, id + ' : pas ouvert'); await p.waitForTimeout(1600); await photo('ouvert-' + id);
  };
  try {
    await ouvrir(true); await photo('entree');
    ok(await p.evaluate(() => ['porte', 'pont', 'escalier', 'grille'].every(i => { const q = passage(i); return JEU.scene.getScene('monde').carte.bloque[q.y][q.x]; })), 'un passage est ouvert au départ');
    ok(await p.evaluate(() => { const s = JEU.scene.getScene('monde'); return s.chercher(21, 20) === null || !s.chercher(21, 20).some(c => c[1] < 24); }), 'on passe la porte fermée');
    const ét0 = await p.evaluate(() => P().etincelles);
    // la croix ressort sans rien ouvrir
    await touche('porte'); await p.waitForFunction(() => ecranCourant === 'passage'); await p.waitForTimeout(700); await p.click('#btnFermerPassage'); await p.waitForFunction(() => ecranCourant === 'monde'); ok(await part('porte') === 0, 'la croix a ouvert la porte');
    await passer('porte', true); ok(await aller(21, 20), 'le palier : ' + await ou());
    ok(Math.abs(await p.evaluate(() => { const M = VUE.moteur.etat().M; return M.doubles.get(M.scene.heros).g.position.y; }) - 2) < .05, 'le héros n’est pas à la hauteur du palier');
    ok(await aller(16, 21), 'le balcon de gauche'); await passer('coffre_g'); ok(await aller(27, 21), 'le balcon de droite'); await passer('coffre_d');
    ok(await aller(21, 19), 'le bord du bassin'); await passer('pont'); ok(await aller(21, 13), 'l’autre rive');
    await passer('escalier'); ok(await aller(21, 8), 'la salle haute');
    await touche('grille'); await arret(); ok(await p.evaluate(() => ecranCourant === 'monde') && await part('grille') === 0, 'la grille s’ouvre sans les leviers');
    ok(await aller(17, 9), 'le levier de gauche'); await passer('levier_g'); ok(await part('grille') === .5, 'la grille à moitié');
    // tout est gardé après un rechargement
    await ouvrir(false); ok(await part('pont') === 1 && await part('levier_g') === 1, 'perdu au rechargement'); ok((await ou())[1] < 12, 'le héros n’est pas revenu où il était : ' + await ou());
    ok(await aller(26, 9), 'le levier de droite'); await passer('levier_d'); ok(await part('grille') === 1, 'la grille ne se lève pas');
    ok(await aller(21, 4), 'la salle du trésor'); await passer('tresor'); ok(await p.evaluate(r => ceintures(r), region) === 1, 'pas de ceinture');
    ok(await p.evaluate(() => P().etincelles) - ét0 === 14, 'étincelles gagnées : ' + (await p.evaluate(() => P().etincelles) - ét0));
    await aller(25, 4); await touche('gong'); await arret(); await p.waitForFunction(() => dialogueOuvert()); await photo('gong'); await p.waitForTimeout(500);
    for (let i = 0; i < 20 && !(await p.$('#dlgChoix button')); i++) { await p.click('#dialogue'); await p.waitForTimeout(400); } await p.waitForTimeout(500); await p.evaluate(() => document.querySelector('#dlgChoix button').click()); await p.waitForTimeout(1500); await pret(); await p.waitForTimeout(500);
    ok(await part('porte') === 0 && await p.evaluate(r => ceintures(r), region) === 1, 'nouveau tour : la porte se referme, la ceinture reste'); ok((await ou())[1] >= 29, 'nouveau tour : au paillasson');
    ok(await p.evaluate(r => besoinPassage(passage('pont'), r), region) === 3, 'le deuxième tour n’est pas plus long');
    // une chose de la maison, la porte du chef
    await calme(); const c = await p.evaluate(() => { const c = JEU.scene.getScene('monde').carte.choses[1]; return [c.x, c.y]; }); let [a, b2] = await point(c[0] + .5, c[1], .5); await p.touchscreen.tap(a, b2); await p.waitForFunction(() => ecranCourant === 'chose').catch(() => ok(false, 'la chose ne s’ouvre pas')); await p.evaluate(() => fermerChose()); await p.waitForTimeout(500);
    await aller(25, 26); [a, b2] = await point(26.5, 24, 1); await p.touchscreen.tap(a, b2); await p.waitForFunction(() => dialogueOuvert()).catch(() => ok(false, 'la porte du chef ne répond pas')); await calme();
    // en 2D, la maison garde sa pièce ; de retour en 3D, le bâtiment ; puis dehors
    await p.waitForTimeout(400); await p.click('#btnVue'); await p.waitForTimeout(1500); ok(await p.evaluate(() => { const s = JEU.scene.getScene('monde'); return !s.carte.grand && s.sys.isActive() && s.interieur; }), 'la pièce en 2D'); await photo('2d');
    await p.click('#btnVue'); await pret(); await p.waitForTimeout(600); await calme(); [a, b2] = await point(21.5, 31, .05); await p.touchscreen.tap(a, b2); await p.waitForFunction(() => P().lieu === 'village').catch(() => ok(false, 'on ne ressort pas'));
    await p.waitForFunction(() => { const M = VUE.moteur.etat().M; return M && !M.grand && M.pret; }); ok(true, '');
  } catch (e) { ok(false, 'arrêt : ' + e.message.split('\n')[0]); await photo('arret'); }
  err.forEach(e => ok(false, 'erreur : ' + e));
  console.log(`${region} ${L}x${H} : ${bons} vérifications, ${ratés} échec(s)`); await b.close(); srv.close(); process.exit(ratés ? 1 : 0);
})();
