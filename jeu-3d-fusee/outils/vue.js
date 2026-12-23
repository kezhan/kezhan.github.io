// Mission fusée — une capture du début d'une mission, pour juger d'un cadrage sans tout rejouer.
//   node jeu-3d-fusee/outils/vue.js <fichier.jpg> <âge> <mission> [largeur] [hauteur] [attente en ms] [étape à attendre]
const { chromium } = require('playwright');
const [, , F, AGE = '4', M = '1', W = '1180', H = '820', MS = '3500', ETAPE = ''] = process.argv;
(async () => {
  const nav = await chromium.launch({ args: ['--use-gl=angle', '--use-angle=swiftshader', '--enable-unsafe-swiftshader', '--ignore-gpu-blocklist'] });
  const p = await (await nav.newContext({ viewport: { width: +W, height: +H }, hasTouch: true, deviceScaleFactor: +(process.env.FUSEE_DPR || 1) })).newPage();
  p.on('pageerror', e => console.log('erreur de page : ' + e.message));
  await p.goto((process.env.FUSEE_URL || 'http://localhost:8765/jeu-3d-fusee/') + `?age=${AGE}&m=${M}&q=${process.env.FUSEE_Q || 0}&vite=3`);
  await p.waitForFunction(e => window.__jeu && __jeu.ecran === 'jeu' && (!e || __jeu.etat.etape === e), ETAPE, { timeout: 120000 });
  await p.waitForTimeout(+MS);
  await p.screenshot({ path: F, type: 'jpeg', quality: 82 });
  await nav.close();
})().catch(e => { console.error(e); process.exit(2); });
