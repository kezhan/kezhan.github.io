/* Académia en 2D : le compagnon et les Ombres marchent pour de vrai. node outils-jeux/marche2d.js [LxH] [compagnon] [accessoire|-] [dossier d'images]
   Sur les quatre côtés : la bonne vue (profil, face, dos), l'image qui avance avec le chemin fait (pas de glissade), le retour au dessin du repos ;
   l'accessoire porté suit ; une Ombre d'une maison garde sa couleur ; le pas du héros va à la vitesse du sol ; sans la feuille, le dessin sautille comme avant. */
const http = require('http'), fs = require('fs'), path = require('path'), { chromium } = require('playwright');
const [L, H] = (process.argv[2] || '1024x768').split('x').map(Number), CLE = process.argv[3] || 'plumix1', ACC = process.argv[4] && process.argv[4] !== '-' ? process.argv[4] : '', dossier = process.argv[5], racine = path.join(__dirname, '..');
const TYPES = { html: 'text/html', js: 'text/javascript', css: 'text/css', json: 'application/json', svg: 'image/svg+xml', webp: 'image/webp', png: 'image/png' }; let sansFeuille = false;
const srv = http.createServer((q, r) => { let f = path.join(racine, decodeURIComponent(q.url.split('?')[0])); if (f.endsWith('/')) f += 'index.html'; if (sansFeuille && /\/marches\//.test(f)) { r.writeHead(404); return r.end(); } fs.readFile(f, (e, d) => { r.writeHead(e ? 404 : 200, { 'content-type': TYPES[f.split('.').pop()] || 'application/octet-stream' }); r.end(d); }); });
let faits = 0, echecs = 0; const ok = (v, t) => { faits++; if (!v) { echecs++; console.log('  ÉCHEC ' + t); } };
srv.listen(0, async () => {
  const b = await chromium.launch({ args: ['--use-angle=swiftshader', '--enable-unsafe-swiftshader'] });
  const ouvrir = async () => {
    const c = await b.newContext({ viewport: { width: L, height: H }, hasTouch: true, serviceWorkers: 'block' }); await c.addInitScript(() => { localStorage.setItem('academia.vue', '2d'); localStorage.setItem('academia.qualite', 'hd'); localStorage.setItem('joueurs-v1', JSON.stringify({ actif: 'jessai0', liste: [{ id: 'jessai0', nom: 'Léo', age: 8, perso: 'chat', couleur: '#e2543b', tenue: {} }] })); });
    const p = await c.newPage(); p.on('pageerror', e => ok(false, 'erreur : ' + e.message)); await p.goto(`http://127.0.0.1:${srv.address().port}/academia/`); await p.waitForFunction(() => window.__jeuPret);
    await p.evaluate(([cle, acc]) => { const f = cle.replace(/\d$/, ''), n = +cle.slice(-1) || 1, q = creerProfil('Léo', 8); placer(q); ajouterCompagnon(f, 5); const c = actif(); for (let v = 1; v < 60 && cleDe(c) !== cle; v++) { c.niveau = v; if ('stade' in c) c.stade = n; } if (acc) q.accessoires = { possedes: [acc], porte: { [f]: acc } }; entrerMonde(); }, [CLE, ACC]);
    await p.waitForFunction(() => { const s = JEU.scene.getScene('monde'); return s && s.compagnon && s.compagnon.texture.key !== '__DEFAULT'; }, null, { timeout: 60000 }); return p;
  };
  // on marche `n` cases d'un côté, et l'on note chaque image du compagnon
  const marcher = (p, dx, dy) => p.evaluate(([dx, dy]) => new Promise(fini => {
    if (dialogueOuvert()) fermerDialogue(); document.getElementById('bulleVillage').hidden = true; const s = JEU.scene.getScene('monde'), k = s.compagnon, vus = []; let c = null; s.chemin = [];
    for (let d = 0; d < 20 && !c; d++) for (let y = -d; y <= d && !c; y++) for (let x = -d; x <= d && !c; x++) { const X = s.case.x + x, Y = s.case.y + y; if ([-1, 0, 1, 2, 3, 4, 5].every(i => s.libre(X + dx * i, Y + dy * i))) c = [X, Y]; }
    if (!c) return fini(null); s.case = { x: c[0], y: c[1] }; s.heros.setPosition((c[0] + .5) * CASE, c[1] * CASE + s.heros.dy); k.setPosition((c[0] - dx + .5) * CASE, (c[1] - dy) * CASE + k.dy); s.traces = [{ x: c[0] - dx, y: c[1] - dy }];
    const noter = () => { vus.push([k.texture.key, k.frame.name, k.x, k.y, k.flipX, k.angle, k.allure ? k.allure.phase : 0, k.scaleX / k.scaleY]); if (!s.enMarche) { s.events.off('postupdate', noter); fini({ vus, fin: [k.texture.key, k.frame.name], heros: s.heros.anims.timeScale * (s.heros.anims.currentAnim || {}).frameRate }); } };
    s.chemin = [1, 2, 3, 4, 5].map(i => [c[0] + dx * i, c[1] + dy * i]); s.pas(); s.events.on('postupdate', noter);
  }), [dx, dy]);
  try {
    const p = await ouvrir(), cle = await p.evaluate(() => JEU.scene.getScene('monde').compagnon.hd); ok(cle === CLE, 'compagnon ' + cle);
    await p.waitForFunction(([k, a]) => { const t = JEU.scene.getScene('monde').textures; return t.exists('marche_' + k) && (!a || t.exists('accm_' + k)); }, [cle, ACC], { timeout: 20000 }).catch(() => ok(false, 'la feuille de marche n’arrive pas')); await p.waitForTimeout(300);
    const meta = await p.evaluate(k => JEU.scene.getScene('monde').textures.get('marche_' + k).customData.meta, cle);
    for (const [nom, dx, dy, vue] of [['droite', 1, 0, 'cote'], ['gauche', -1, 0, 'cote'], ['bas', 0, 1, 'bas'], ['haut', 0, -1, 'haut']]) {
      const r = await marcher(p, dx, dy); if (!r) { ok(false, nom + ' : pas de place'); continue; }
      const m = r.vus.filter(v => /^marche_/.test(v[0])); ok(m.length > r.vus.length * .7, `${nom} : ${m.length} images de marche sur ${r.vus.length}`); ok(m.every(v => v[1].startsWith(vue)), nom + ' : mauvaise vue ' + [...new Set(m.map(v => v[1]))]); if (vue === 'cote') ok(m.every(v => v[4] === (nom === 'gauche')), nom + ' : regarde à l’envers');
      ok(m.every(v => Math.abs(v[5]) < .01 && Math.abs(v[7] - 1) < .01), nom + ' : le dessin se tord'); ok(new Set(m.map(v => v[1])).size >= 5, nom + ' : trop peu d’images'); ok(/^hd_/.test(r.fin[0]) && r.fin[1] === 'face_petit', nom + ' : au repos, ' + r.fin);
      if (meta.foulee) { const a = m[0], z = m[m.length - 1], chemin = Math.abs(z[2] - a[2]) + Math.abs(z[3] - a[3]), haut = await p.evaluate(() => JEU.scene.getScene('monde').compagnon.haut), g = Math.abs((z[6] - a[6]) * meta.foulee * haut - chemin); ok(g < 1, `${nom} : le pied glisse de ${g.toFixed(1)} sur ${chemin.toFixed(0)}`); }
      if (dossier) for (const n of [1, 5]) {      // la pose tenue, pour la regarder de près
        const o = await p.evaluate(([nom, n]) => { const s = JEU.scene.getScene('monde'), k = s.compagnon, c = s.cameras.main; marcherCreature(k, nom, 170); if (k.allure) k.allure.phase = n / 8 + .01; return [(k.x - c.worldView.x) * c.zoom, (k.y - k.displayHeight / 2 - c.worldView.y) * c.zoom].map(v => v / (c.width / innerWidth)); }, [nom, n]);
        await p.waitForTimeout(200); await p.screenshot({ path: path.join(dossier, `marche-${CLE}-${L}-${nom}${n}.png`), clip: { x: Math.max(0, Math.min(L - 180, o[0] - 90)), y: Math.max(0, Math.min(H - 180, o[1] - 90)), width: 180, height: 180 } }); await p.evaluate(() => reposCreature(JEU.scene.getScene('monde').compagnon));
      }
      ok(r.heros > 8, nom + ' : le héros à ' + r.heros + ' images par seconde');
      if (ACC) ok(await p.evaluate(() => JEU.scene.getScene('monde').children.list.some(o => /^acc_/.test(o.texture && o.texture.key) && o.visible)), nom + ' : l’accessoire est perdu');
    }
    // une Ombre teinte par sa maison
    const o = await p.evaluate(() => new Promise(f => { const s = JEU.scene.getScene('monde'), l = s.ombres.liste.filter(o => /~(germania|jardin|duche|albion)/.test(o.s.hd)); if (!l.length) return f(null); const x = l[0]; let n = 0; const e = () => { marcherCreature(x.s, 'droite', 420); if (x.s.allure || n++ > 40) { const r = [x.s.hd, x.s.texture.key, x.s.frame.name, x.s.displayHeight / x.s.haut]; reposCreature(x.s); f(r.concat(x.s.texture.key)); } else setTimeout(e, 250); }; e(); }));
    ok(o && /^marche_\w+~\w+/.test(o[1]) && o[3] > .9 && o[3] < 1.4 && o[4] === 'hd_' + o[0], 'Ombre teinte : ' + o); await p.context().close();
    sansFeuille = true; const q = await ouvrir(); await q.waitForTimeout(2500); const r = await marcher(q, 1, 0); ok(r && r.vus.every(v => /^hd_/.test(v[0])) && r.vus.some(v => Math.abs(v[5]) > .5), 'sans la feuille, le dessin devrait sautiller');
  } catch (e) { ok(false, 'arrêt : ' + (e.stack || '').split('\n').slice(0, 4).join(' | ')); }
  console.log(`marche 2D ${CLE}${ACC ? ' ' + ACC : ''} ${L}x${H} : ${faits} vérifications, ${echecs} échec(s)`); await b.close(); srv.close(); process.exit(echecs ? 1 : 0);
});
