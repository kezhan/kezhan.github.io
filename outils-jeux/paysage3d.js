// Photographie et compte les mondes en 3D du safari et des dinosaures : la même scène, à la même taille, avant et après un changement.
//   node outils-jeux/paysage3d.js jeu-3d-safari|jeu-3d-dinos [--images=dossier] [--taille=1024x768,390x844] [--scenes=savane,jungle] [--racine=dossier d'une ancienne version] [--q=0] [--sans-compte] [--calme] [--attente=1200] [--nu : sans les boutons ni les textes, pour un aperçu]
// Pour chaque scène : triangles, appels de dessin (la moyenne et le plus, ombres comprises), images par seconde pendant 2,5 secondes, au niveau de détail q.
// Le navigateur d'essai dessine sans carte graphique : ses images par seconde ne servent qu'à comparer deux versions sur la même machine, sans autre travail en cours.
'use strict';
const http = require('http'), fs = require('fs'), path = require('path'), { chromium } = require('playwright');
const jeu = process.argv[2], op = (n, d) => { const a = process.argv.find(x => x.startsWith('--' + n + '=')); return a ? a.slice(n.length + 3) : d; }, a = n => process.argv.includes('--' + n);
const RACINE = path.resolve(op('racine', path.join(__dirname, '..'))), dossier = op('images', ''), q = op('q', '0'), attente = +op('attente', 1200);
const SCENES = {
  'jeu-3d-safari': { savane: { a: 'age=7&m=1&vite=1', k: 0 }, jungle: { a: 'age=7&m=1&vite=1', k: 1 }, banquise: { a: 'age=7&m=1&vite=1', k: 2 }, desert: { a: 'age=7&m=1&vite=1', k: 3 }, lion: { a: 'age=7&m=1&vite=1', k: 0, z: 'lion' }, elephant: { a: 'age=7&m=1&vite=1', k: 0, z: 'elephant' }, zebre: { a: 'age=7&m=1&vite=1', k: 0, z: 'zebre' }, girafe: { a: 'age=7&m=1&vite=1', k: 0, z: 'girafe' }, jaguar: { a: 'age=7&m=1&vite=1', k: 1, z: 'jaguar' }, caiman: { a: 'age=7&m=1&vite=1', k: 1, z: 'caiman' }, ours: { a: 'age=7&m=1&vite=1', k: 2, z: 'ours' }, dromadaire: { a: 'age=7&m=1&vite=1', k: 3, z: 'dromadaire' }, route: { a: 'age=7&m=1', k: 0, route: 1 } },
  'jeu-3d-dinos': { trois: { a: 'age=4&m=2&vite=1' }, geants: { a: 'age=4&m=4&vite=1' }, taille: { a: 'age=7&m=3&vite=1' }, accueil: { a: 'vite=1' }, trias: { a: 'age=9&m=6&vite=1' }, profil: { a: 'age=9&m=2&vite=1' }, jura: { a: 'age=9&m=7&vite=1' }, cretace: { a: 'age=9&m=8&vite=1' }, fouille: { a: 'age=7&m=1&vite=1' }, vie: { a: 'age=4&m=1&vite=1', monte: 1 }, trex: { a: 'age=4&m=5&vite=1', monte: 1 }, diplodocus: { a: 'age=4&m=3&vite=1', monte: 1 }, stegosaure: { a: 'age=4&m=7&vite=1', monte: 1 }, pteranodon: { a: 'age=4&m=8&vite=1', monte: 1 } }
}[jeu];
if (!SCENES) { console.log('Quel jeu ? jeu-3d-safari ou jeu-3d-dinos'); process.exit(1); }
const TYPES = { html: 'text/html', js: 'text/javascript', css: 'text/css', json: 'application/json', svg: 'image/svg+xml', webp: 'image/webp', png: 'image/png', jpg: 'image/jpeg', woff2: 'font/woff2' };
const srv = http.createServer((d, r) => { let f = path.join(RACINE, decodeURIComponent(d.url.split('?')[0])); if (f.endsWith('/')) f += 'index.html'; fs.readFile(f, (e, b) => { r.writeHead(e ? 404 : 200, { 'content-type': TYPES[f.split('.').pop()] || 'application/octet-stream' }); r.end(e ? '' : b); }); });
let ko = 0; const dits = new Set(), echec = t => { ko++; if (!dits.has(t)) { dits.add(t); console.log('  ÉCHEC ' + t); } };      // une panne à chaque image ne se dit qu'une fois
srv.listen(0, async () => {
  const b = await chromium.launch({ args: ['--use-gl=angle', '--use-angle=swiftshader', '--enable-unsafe-swiftshader'] });
  if (dossier) fs.mkdirSync(dossier, { recursive: true });
  for (const t of op('taille', '1024x768').split(',')) {
    const [width, height] = t.split('x').map(Number), c = await b.newContext({ viewport: { width, height }, hasTouch: true, serviceWorkers: 'block', reducedMotion: a('calme') ? 'reduce' : 'no-preference' });
    let garde = null;                                    // le safari : une seule page pour toutes les scènes (la jeep y va d'un coup), c'est bien plus court
    for (const n of op('scenes', Object.keys(SCENES).join()).split(',')) {
      const S = SCENES[n], deja = garde && !S.route, p = deja ? garde : await c.newPage(); if (!deja) p.on('pageerror', e => echec(n + ' : ' + e.message)); if (!deja) p.on('console', m => { if (/THREE|WebGL|shader/i.test(m.text()) && m.type() === 'error') echec(n + ' : ' + m.text().slice(0, 600)); });
      try {
        if (!deja) await p.goto(`http://127.0.0.1:${srv.address().port}/${jeu}/?${S.a}&q=${q}`);
        if (jeu === 'jeu-3d-safari') {
          await p.waitForFunction(() => window.__safari && __safari.M.complet && __safari.etat.ecran === 'jeu', null, { timeout: 60000 });
          await p.evaluate(S => { const m = __safari.Monde; if (S.route) { m.allerA(1, false); return; } m.zoomSur(null); if (S.k !== __safari.M.lieuIci) m.allerA(S.k, true); }, S);
          if (S.z) { await p.waitForFunction(k => __safari.M.lieuIci === k && !__safari.M.enRoute, S.k); await p.evaluate(z => __safari.Monde.zoomSur(z), S.z); }
        } else {
          await p.waitForFunction(() => window.__jeu && __jeu.pret && document.body.dataset.ecran !== 'charge', null, { timeout: 60000 });
          if (S.monte) {                               // on remonte le squelette comme un enfant, puis on le réveille
            for (let i = 0; i < 40; i++) {
              const l = await p.evaluate(() => window.__jeu.pieces ? __jeu.pieces() : null);
              if (l && !l.length) break;
              if (l) { const g = l[0]; await p.mouse.move(g.de.x, g.de.y); await p.mouse.down(); await p.waitForTimeout(260); await p.mouse.move(g.vers.x, g.vers.y, { steps: 2 }); await p.waitForTimeout(200); await p.mouse.up(); }
              await p.waitForTimeout(350);
            }
            await p.waitForSelector('#suite:not([hidden])'); await p.evaluate(() => document.getElementById('suite').click());
          }
          if (S.monte) await p.waitForFunction(() => !document.getElementById('fiche').hidden, null, { timeout: 40000 });
        }
        await p.waitForTimeout(attente);
        if (a('nu')) await p.addStyleTag({ content: 'body *:not(canvas):not(:has(canvas)) { visibility: hidden !important; }' });
        if (dossier) await p.screenshot({ path: path.join(dossier, `${n}-${t}.png`) });
        if (!a('sans-compte')) {
          const r = await p.evaluate(async () => { const R = window.__safari ? __safari.M.rendu : __jeu.rendu, vrai = R.render.bind(R), T = [], D = []; R.render = (s, c) => { vrai(s, c); T.push(R.info.render.triangles); D.push(R.info.render.calls); }; const t0 = performance.now(); await new Promise(r => setTimeout(r, 2500)); const d = performance.now() - t0; R.render = vrai; const m = l => Math.round(l.reduce((x, y) => x + y, 0) / l.length); return { tri: m(T), triMax: Math.max(...T), dessins: m(D), dessinsMax: Math.max(...D), ips: +(T.length * 1000 / d).toFixed(1) }; });
          console.log(`${n.padEnd(11)} ${t.padEnd(9)} ${r.tri} triangles (${r.triMax} au plus), ${r.dessins} dessins (${r.dessinsMax}), ${r.ips} images/s`);
        }
      } catch (e) { ko++; console.log('  ÉCHEC ' + n + ' ' + t + ' : ' + e.message.split('\n')[0]); }
      if (jeu === 'jeu-3d-safari' && !S.route) garde = p; else await p.close();
    }
    await c.close();
  }
  await b.close(); srv.close(); process.exit(ko ? 1 : 0);
});
