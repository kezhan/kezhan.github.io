/* Académia en 3D sur un ordinateur, sans écran tactile : node outils-jeux/souris3d.js [LxH] [dossier d'images]
   On marche à la souris (un clic ; le bouton tenu, le héros suit) et avec les flèches du clavier, au village et dans une grande maison ; on ouvre un passage d'un clic ;
   la molette et le bouton droit bougent la vue. Les flèches dessinées à l'écran ne se montrent qu'au doigt. */
const http = require('http'), fs = require('fs'), path = require('path'), { chromium } = require('playwright');
const [L, H] = (process.argv[2] || '1440x900').split('x').map(Number), dossier = process.argv[3], racine = path.join(__dirname, '..');
const TYPES = {html: 'text/html', js: 'text/javascript', css: 'text/css', json: 'application/json', svg: 'image/svg+xml', webp: 'image/webp', png: 'image/png'};
const srv = http.createServer((q, r) => { let f = path.join(racine, decodeURIComponent(q.url.split('?')[0])); if (f.endsWith('/')) f += 'index.html'; fs.readFile(f, (e, d) => { r.writeHead(e ? 404 : 200, {'content-type': TYPES[f.split('.').pop()] || 'application/octet-stream'}); r.end(d); }); });
let faits = 0, echecs = 0; const ok = (v, t) => { faits++; if (!v) { echecs++; console.log('  ÉCHEC ' + t); } };
srv.listen(0, async () => {
  const b = await chromium.launch({args: ['--use-angle=swiftshader', '--enable-unsafe-swiftshader']}), c = await b.newContext({viewport: {width: L, height: H}, serviceWorkers: 'block'});
  try {
    await c.addInitScript(() => { localStorage.setItem('academia.vue', '3d'); localStorage.setItem('joueurs-v1', JSON.stringify({actif: 'jessai0', liste: [{id: 'jessai0', nom: 'Léo', age: 8, perso: 'chat', couleur: '#e2543b', tenue: {}}]})); });
    const p = await c.newPage(); p.on('pageerror', e => ok(false, 'erreur : ' + e.message)); const image = n => dossier && p.screenshot({path: path.join(dossier, `souris-${L}-${n}.png`)});
    await p.goto(`http://127.0.0.1:${srv.address().port}/academia/`); await p.waitForFunction(() => window.__jeuPret);
    for (const lieu of ['village', 'maison_duche']) {
      await p.evaluate(l => { if (l === 'village') { const q = creerProfil('Léo', 8); placer(q); ajouterCompagnon('plumix', 5); } else { P().lieu = l; } entrerMonde(); }, lieu);
      await p.waitForFunction(g => { const s = JEU.scene.getScene('monde'); if (!VUE.moteur || !s) return false; const M = VUE.moteur.etat().M; return M && M.pret && !!M.grand === g; }, lieu !== 'village', {timeout: 90000});
      const calme = async () => { await p.waitForTimeout(700); await p.evaluate(() => { document.getElementById('bulleVillage').hidden = true; if (dialogueOuvert()) fermerDialogue(); }); }; await calme();
      const ou = () => p.evaluate(() => { const s = JEU.scene.getScene('monde'); return [s.case.x, s.case.y]; }), arret = () => p.waitForFunction(() => !JEU.scene.getScene('monde').enMarche, null, {timeout: 30000});
      // a free tile some steps away, and where it is on the screen
      const cible = async (dx, dy) => p.evaluate(async ([dx, dy]) => { const s = JEU.scene.getScene('monde'); for (const k of [1, 0]) for (let r = 0; r < 5; r++) for (const a of [0, -r, r]) for (const o of [0, -r, r]) { const x = s.case.x + dx * k + a, y = s.case.y + dy * k + o; if ((x !== s.case.x || y !== s.case.y) && s.libre(x, y) && s.chercher(x, y)) { const q = VUE.moteur.ecranDe((x + .5) * CASE, (y + .1) * CASE); if (q[0] > 60 && q[0] < innerWidth - 60 && q[1] > 60 && q[1] < innerHeight - 60) return {x, y, q}; } } }, [dx, dy]);
      ok(await p.evaluate(() => { const e = document.getElementById('pave3d'); return !e || e.hidden; }), lieu + ' : les flèches de l’écran se montrent sans doigt'); await image(lieu);
      let a = await ou(), t = await cible(...(lieu === 'village' ? [0, 3] : [0, -2])); await p.mouse.click(...t.q); await p.waitForTimeout(900); await arret(); let d = await ou(); ok(d[0] !== a[0] || d[1] !== a[1], `${lieu} : le clic ne fait pas marcher (${a} vers ${t.x},${t.y})`); await calme();
      a = await ou(); t = await cible(1, 1); await p.mouse.move(...t.q); await p.mouse.down(); await p.waitForTimeout(1500); await p.mouse.up(); await arret(); d = await ou(); ok(d[0] !== a[0] || d[1] !== a[1], `${lieu} : le bouton tenu, le héros ne suit pas (${a} vers ${t.x},${t.y})`); await calme();
      // the keyboard, just after a button of the page was pressed
      let bouge = 0; for (const k of ['ArrowUp', 'ArrowDown', 'ArrowLeft', 'ArrowRight']) { a = await ou(); await p.keyboard.down(k); await p.waitForTimeout(1100); await p.keyboard.up(k); await arret(); d = await ou(); if (d[0] !== a[0] || d[1] !== a[1]) bouge++; if (await p.evaluate(() => ecranCourant === 'passage')) { await p.waitForTimeout(500); await p.click('#btnFermerPassage'); await p.waitForFunction(() => ecranCourant === 'monde'); } await calme(); } ok(bouge >= 2, `${lieu} : les flèches du clavier (${bouge} sur 4)`); ok(await p.evaluate(() => scrollY === 0), 'la page défile');
      const z = await p.evaluate(() => VUE.moteur.etat().M.zoom); await p.mouse.move(L / 2, H / 2); await p.mouse.wheel(0, 200); await p.waitForTimeout(300); ok(await p.evaluate(() => VUE.moteur.etat().M.zoom) !== z, lieu + ' : la molette');
      await p.mouse.down({button: 'right'}); await p.mouse.move(L / 2 + 90, H / 2, {steps: 4}); await p.mouse.up({button: 'right'}); ok(Math.abs(await p.evaluate(() => VUE.moteur.etat().M.lacet)) > .1, lieu + ' : le bouton droit ne tourne pas la vue');
      await p.evaluate(() => { const M = VUE.moteur.etat().M; M.lacet = 0; M.zoom = 1; });
      if (lieu !== 'village') {
        await p.evaluate(() => { const s = JEU.scene.getScene('monde'); s.case = {x: 21, y: 44}; s.heros.setPosition(21.5 * CASE, 44 * CASE + s.heros.dy); }); await p.waitForTimeout(2500); await calme();
        const q = await p.evaluate(() => VUE.moteur.ecranDe(22 * CASE, 36.6 * CASE)); await p.mouse.click(...q); ok(await p.waitForFunction(() => ecranCourant === 'passage', null, {timeout: 15000}).then(() => 1, () => 0), 'un clic sur le pont n’ouvre pas la question'); await p.waitForTimeout(1200); await image('question');
      } else { // a finger on the same computer: the arrows come back
        await p.evaluate(() => dispatchEvent(new PointerEvent('pointerdown', {pointerType: 'touch', bubbles: true}))); await p.waitForTimeout(500); ok(await p.evaluate(() => !document.getElementById('pave3d').hidden), 'au doigt, les flèches manquent');
        // a very quick tap on one of them is still a step
        a = await ou(); await p.evaluate(() => { const s = JEU.scene.getScene('monde'), [x, y] = [[.5, .85], [.5, .15], [.85, .5], [.15, .5]].find(([x, y]) => s.libre(s.case.x + Math.round((x - .5) * 2), s.case.y + Math.round((y - .5) * 2))), e = document.getElementById('pave3d'), r = e.getBoundingClientRect(), o = {pointerId: 7, pointerType: 'touch', bubbles: true, clientX: r.left + r.width * x, clientY: r.top + r.height * y}; e.dispatchEvent(new PointerEvent('pointerdown', o)); e.dispatchEvent(new PointerEvent('pointerup', o)); }); await p.waitForTimeout(700); await arret(); d = await ou(); ok(d[0] !== a[0] || d[1] !== a[1], 'un toucher bref sur une flèche ne fait rien'); await p.mouse.move(300, 300); await p.mouse.move(340, 320); await p.waitForTimeout(500); ok(await p.evaluate(() => document.getElementById('pave3d').hidden), 'à la souris, les flèches restent'); }
    }
  } catch (e) { ok(false, 'arrêt : ' + (e.stack || '').split('\n').slice(0, 4).join(' | ')); }
  console.log(`souris ${L}x${H} : ${faits} vérifications, ${echecs} échec(s)`); await b.close(); srv.close(); process.exit(echecs ? 1 : 0);
});
