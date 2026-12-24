// Les images de outils/avant-apres/.  node outils/captures.js avant|apres     (RACINE=… pour une autre version)
const { serveur, navigateur, page, pret, vite, jouer } = require('./commun.js'), fs = require('fs'), path = require('path');
const VUES = [[4, 1, 0, 'coeur'], [4, 4, 1, 'cerveau'], [7, 2, 0, 'vaisseaux'], [7, 5, 2, 'dos'], [7, 7, 0, 'sens'], [7, 8, 0, 'defenses']];
(async () => {
  const quand = process.argv[2] || 'apres', ou = path.join(__dirname, 'avant-apres'); fs.mkdirSync(ou, { recursive: true });
  const s = await serveur(), nav = await navigateur();
  await Promise.all([0, 1, 2].map(async k => { for (const [age, m, etape, nom] of VUES.filter((_, i) => i % 3 === k)) {
    const p = await page(nav, 1180, 820, []); await p.goto(s.base + `?age=${age}&m=${m}&q=0`); await pret(p); await vite(p, 3);
    const fini = jouer(p, { faux: false, surEtape: async st => { if (st.etape === etape) { await p.waitForTimeout(2500); await p.screenshot({ path: path.join(ou, `${quand}-${nom}.jpg`), type: 'jpeg', quality: 82 }); throw new Error('vu'); } } });
    await fini.catch(e => { if (e.message !== 'vu') console.log(nom, e.message); }); await p.context().close();
  } }));
  await nav.close(); s.ferme();
})();
