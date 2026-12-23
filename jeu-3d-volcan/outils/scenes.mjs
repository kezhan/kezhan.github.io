// Photographie les décors du jeu (pour comparer avant/après) :
//   python3 -m http.server 8765   (à la racine du site)
//   node jeu-3d-volcan/outils/scenes.mjs <dossier> [LxH] [adresse]
import { createRequire } from 'module';
import fs from 'fs';
const { chromium } = createRequire(import.meta.url)('playwright');
const OUT = process.argv[2] || 'captures-volcan', [L, H] = (process.argv[3] || '1180x820').split('x').map(Number);
const URL0 = process.argv[4] || 'http://localhost:8765/jeu-3d-volcan/';
fs.mkdirSync(OUT, { recursive: true });
const ILE = { vue: 'ile', coupe: false, niveau: 1, eruption: 'repos', coulees: 0, deltas: 0, animaux: false };
const SCENES = [
  ['ile', ILE, 2500],
  ['coupe', { ...ILE, coupe: true }, 2500],
  ['effusive', { ...ILE, eruption: 'effusive', coulees: 3, cam: 'coulee' }, 3500],
  ['explosive', { ...ILE, eruption: 'explosive' }, 3500],
  ['delta', { ...ILE, coulees: 3, froid: 1, deltas: 3, cam: 'delta' }, 2500],
  ['animaux', { ...ILE, animaux: true, eruption: 'gronde' }, 3000],
  ['roches', { vue: 'roches' }, 1500],
  ['terre', { vue: 'terre', ouvert: false }, 1500],
  ['terre-ouverte', { vue: 'terre', ouvert: true }, 1500],
  ['plaques', { vue: 'plaques', plaques: 'repos' }, 1500],
  ['plaques-ecart', { vue: 'plaques', plaques: 'ecart' }, 4000],
  ['plaques-rapproche', { vue: 'plaques', plaques: 'rapproche' }, 4000]
];
const b = await chromium.launch({ args: ['--use-gl=angle', '--use-angle=swiftshader', '--enable-unsafe-swiftshader', '--ignore-gpu-blocklist'] });
const p = await (await b.newContext({ viewport: { width: L, height: H } })).newPage();
p.on('pageerror', e => console.log('ERREUR', e.message));
await p.goto(URL0 + '?age=7&q=haut');
await p.waitForFunction(() => window.__jeu, null, { timeout: 120000 });
await p.addStyleTag({ content: 'header, main { display: none !important; }' });
for (const [nom, s, attente] of SCENES) {
  await p.evaluate(async s => { const M = __jeu.M; M.auto(0); if (s.plaques) { await M.regle({ vue: 'plaques' }); M.plaques(s.plaques); } else await M.regle(s); }, s);
  await p.waitForTimeout(attente);
  await p.screenshot({ path: `${OUT}/${nom}-${L}x${H}.jpg`, quality: 80 });
  console.log(nom);
}
await b.close();
