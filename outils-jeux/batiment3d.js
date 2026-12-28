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
  const aller = async (x, y) => { let la = ''; for (let i = 0; i < 6; i++) { await calme(); const c = await ou(); if (c[0] === x && c[1] === y) return true; if (la === String(c)) { /* he did not move: the finger fell on a hedge or a wall */ await p.evaluate(([x, y]) => JEU.scene.getScene('monde').allerVers(x, y), [x, y]); await arret(); continue; } la = String(c); let [a, b2, id] = await point(x, y, .05); if (id !== 'toile3d') { const d = Math.sign(y - c[1]) * 3; [a, b2, id] = await point(c[0] + Math.sign(x - c[0]) * 3, c[1] + d, .05); if (id !== 'toile3d') await p.evaluate(([x, y]) => JEU.scene.getScene('monde').allerVers(x, y), [x, y]); else await p.touchscreen.tap(a, b2); } else await p.touchscreen.tap(a, b2); await arret(); if (await p.evaluate(() => ecranCourant !== 'monde')) return false; } const c = await ou(); return c[0] === x && c[1] === y; };
  const repondre = async juste => {
    await p.waitForSelector('#panneauPassage:not(.cache) .question, #panneauPassage:not(.cache) .exercice'); await p.waitForTimeout(900);
    const vu = await p.evaluate(() => { const l = [...document.querySelectorAll('#panneauPassage .reponse')].map(b => b.getBoundingClientRect()); return { forme: !l.length || !!document.querySelector('#panneauPassage .exercice'), dehors: l.some(r => r.left < -1 || r.right > innerWidth + 1 || r.width < 44 || r.height < 40), deborde: document.getElementById('panneauPassage').scrollWidth > innerWidth + 1 }; });
    ok(!vu.dehors && !vu.deborde, 'réponses hors de l’écran');
    if (vu.forme) return 'forme';
    await p.waitForFunction(() => [...document.querySelectorAll('#panneauPassage .reponse')].every(b => !b.disabled));
    await p.evaluate(j => { const b = [...document.querySelectorAll('#panneauPassage .reponse')].find(b => (b.dataset.v === String(__q.reponse)) === j); b.click(); }, juste); if (!juste) await p.click('#panneauPassage .q-correction button, #panneauPassage button:has-text("compris")'); return 'ok';
  };
  const part = id => p.evaluate(([i, r]) => partPassage(passage(i), r), [id, region]);
  // le doigt vise ce qu'on voit : la caméra doit avoir fini de glisser
  const immobile = async () => { let v = null; for (let i = 0; i < 40; i++) { const w = await p.evaluate(() => { const q = VUE.moteur.etat().M.cam.position; return [q.x, q.y, q.z]; }); if (v && Math.hypot(...w.map((n, k) => n - v[k])) < .01) return; v = w; await p.waitForTimeout(300); } };
  const touche = async id => { await p.waitForTimeout(500); await calme(); await immobile(); const [x, y, w, dy, h] = await p.evaluate(i => { const q = passage(i); return [q.x, q.y, q.w, q.doigt ?? .45, q.h]; }, id); let [a, b2, z] = await point(x + (w - 1) / 2, y + Math.floor((h - 1) / 2 + .5), dy); if (z !== 'toile3d') { ok(false, id + ' : hors de portée du doigt (' + z + ')'); return p.evaluate(i => JEU.scene.getScene('monde').maison.touche((passage(i).x + .5) * CASE, (passage(i).y + .5) * CASE), id); } await p.touchscreen.tap(a, b2); };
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
    const L1 = await p.evaluate(r => passagesDe(r).map(q => ({ id: q.id, d: q.devant, apres: q.apres, gong: q.gong, ferme: q.ferme, bonus: q.bonus, besoin: q.besoin, w: q.w || 1 })), region), premier = L1[0].id, long = L1.find(q => q.besoin > 1).id;
    ok(await p.evaluate(r => { const s = JEU.scene.getScene('monde'), t = passage('tresor').devant, c = s.chercher(...t); return passagesDe(r).filter(q => q.ferme).every(q => s.carte.bloque[q.y][q.x]) && (!c || !c.some(z => z[0] === t[0] && z[1] === t[1])); }, region), 'le trésor se rejoint sans rien ouvrir');
    ok(await p.evaluate(r => { const s = JEU.scene.getScene('monde'), S = s.carte; return passagesDe(r).every(q => !S.bloque[q.devant[1]][q.devant[0]]); }, region), 'une place devant un passage est prise');
    // rien à faire avant d'entrer : le chef reçoit tout de suite, dans chaque maison, et toutes les portes du village sont ouvertes
    const recu = await p.evaluate(() => REGIONS.map(r => { let dit = null, choix = null; const d = window.dialogue; window.dialogue = (n, k, l, c) => { dit = l.join(' '); choix = c; }; try { porteDuChef(r.id); } finally { window.dialogue = d; } return [r.id, regionEtat(r.id).etape, !!(choix && choix[0] && choix[0].action), /Encore|fermée|🔒/.test(dit)]; }));
    ok(recu.length === 6 && recu.every(r => r[1] === 0 && r[2] && !r[3]), 'un chef fait attendre : ' + JSON.stringify(recu));
    const ét0 = await p.evaluate(() => P().etincelles);
    await touche(premier); await p.waitForFunction(() => ecranCourant === 'passage'); await p.waitForTimeout(700); await p.click('#btnFermerPassage'); await p.waitForFunction(() => ecranCourant === 'monde'); ok(await part(premier) === 0, 'la croix a ouvert le passage');
    let n = 0; for (const q of L1) {
      if (q.gong) continue; if (n) { await aller(...q.d); const c = await ou(); /* before a wide passage, the hero stops on the nearer of its two tiles */ ok(c[1] === q.d[1] && (c[0] === q.d[0] || (q.w > 1 && c[0] === q.d[0] + 1)), 'devant ' + q.id + ' : ' + c); if (await p.evaluate(() => ecranCourant === 'passage')) { await p.waitForTimeout(500); await p.click('#btnFermerPassage'); await p.waitForFunction(() => ecranCourant === 'monde'); } }
      if (q.apres) { ok(await part(q.id) === 1, q.id + ' ne s’ouvre pas après ' + q.apres); continue; }
      const suite = L1.find(g => g.apres && g.apres.includes(q.id));
      if (suite && !await part(suite.id)) { await p.evaluate(i => { const g = passage(i); JEU.scene.getScene('monde').maison.touche((g.x + .5) * CASE, (g.y + .5) * CASE); }, suite.id); await p.waitForFunction(() => ecranCourant === 'passage', null, { timeout: 15000 }).catch(() => {}); ok(await p.evaluate(() => ecranCourant === 'passage') && await part(suite.id) === 0, suite.id + ' ne pose pas sa question tout de suite'); await p.waitForTimeout(600); await p.click('#btnFermerPassage'); await p.waitForFunction(() => ecranCourant === 'monde'); await aller(...q.d); }
      await passer(q.id, !n);
      const ec = await p.evaluate(() => { const M = VUE.moteur.etat().M, h = M.scene.heros, g = M.doubles.get(h).g.position; return Math.abs(g.y - hauteurCase(g.x, g.z)); }); ok(ec < .05, 'le héros flotte ou s’enfonce devant ' + q.id);
      if (n++ === 5) { const a = await ou(); await ouvrir(false); ok(await part(q.id) === 1 && await part(premier) === 1, 'perdu au rechargement'); const b = await ou(); ok(Math.abs(a[0] - b[0]) + Math.abs(a[1] - b[1]) < 3, 'le héros n’est pas revenu où il était : ' + b); }
    }
    ok(await p.evaluate(r => ceintures(r), region) === 1, 'pas de prix');
    ok(await p.evaluate(() => P().etincelles) - ét0 === await p.evaluate(r => passagesDe(r).filter(q => !q.gong && !q.apres).reduce((n, q) => n + (q.prix || 1), 0), region), 'étincelles gagnées : ' + (await p.evaluate(() => P().etincelles) - ét0));
    await aller(25, 4); await touche('gong'); await arret(); await p.waitForFunction(() => dialogueOuvert()); await photo('gong'); await p.waitForTimeout(500);
    for (let i = 0; i < 20 && !(await p.$('#dlgChoix button')); i++) { await p.click('#dialogue'); await p.waitForTimeout(400); } await p.waitForTimeout(500); await p.evaluate(() => document.querySelector('#dlgChoix button').click()); await p.waitForTimeout(1500); await pret(); await p.waitForTimeout(500);
    ok(await part(premier) === 0 && await p.evaluate(r => ceintures(r), region) === 1, 'nouveau tour : la porte se referme, la ceinture reste'); ok((await ou())[1] >= await p.evaluate(() => HAUT) - 4, 'nouveau tour : au paillasson');
    ok(await p.evaluate(([i, r]) => besoinPassage(passage(i), r), [long, region]) === 3, 'le deuxième tour n’est pas plus long');
    // une chose de la maison, la porte du chef (le dehors rouvert, pour revenir dedans)
    await p.evaluate(([i, r]) => { grandDe(r).p[i] = 9; poserPassages(JEU.scene.getScene('monde').carte); }, [premier, region]); { const c = await p.evaluate(() => JEU.scene.getScene('monde').carte.choses[1].devant); await aller(c.x, c.y); }
    await calme(); /* the camera first stops sliding */ { let v = null; for (let i = 0; i < 40; i++) { const w = await p.evaluate(() => { const q = VUE.moteur.etat().M.cam.position; return [q.x, q.z]; }); if (v && Math.hypot(w[0] - v[0], w[1] - v[1]) < .01) break; v = w; await p.waitForTimeout(400); } } const c = await p.evaluate(() => { const c = JEU.scene.getScene('monde').carte.choses[1]; return [c.x, c.y]; }); let [a, b2] = await point(c[0] + .5, c[1], .5); await p.touchscreen.tap(a, b2); await p.waitForFunction(() => ecranCourant === 'chose').catch(() => ok(false, 'la chose ne s’ouvre pas')); await p.evaluate(() => fermerChose()); await p.waitForTimeout(500);
    await aller(25, 26); [a, b2] = await point(26.5, 24, 1); await p.touchscreen.tap(a, b2); await p.waitForFunction(() => dialogueOuvert()).catch(() => ok(false, 'la porte du chef ne répond pas')); await calme();
    // en 2D, la maison garde sa pièce ; de retour en 3D, le bâtiment ; puis dehors
    await p.waitForTimeout(400); await p.click('#btnVue'); await p.waitForTimeout(1500); ok(await p.evaluate(() => { const s = JEU.scene.getScene('monde'); return !s.carte.grand && s.sys.isActive() && s.interieur; }), 'la pièce en 2D'); await photo('2d');
    await p.click('#btnVue'); await pret(); await p.waitForTimeout(600); await calme(); [a, b2] = (await aller(21, await p.evaluate(() => HAUT - 3)), await point(21.5, await p.evaluate(() => HAUT - 1), .05)); await p.touchscreen.tap(a, b2); await p.waitForFunction(() => P().lieu === 'village').catch(() => ok(false, 'on ne ressort pas'));
    await p.waitForFunction(() => { const M = VUE.moteur.etat().M; return M && !M.grand && M.pret; }); ok(true, '');
  } catch (e) { ok(false, 'arrêt : ' + e.message.split('\n')[0]); await photo('arret'); }
  err.forEach(e => ok(false, 'erreur : ' + e));
  console.log(`${region} ${L}x${H} : ${bons} vérifications, ${ratés} échec(s)`); await b.close(); srv.close(); process.exit(ratés ? 1 : 0);
})();
