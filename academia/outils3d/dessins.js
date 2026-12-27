/* Refait les dessins 2D des créatures (assets/hd et assets/leger, creatures/) d'après leurs modèles 3D.
   node academia/outils3d/dessins.js SORTIE [cle…]   (dépôt servi sur http://localhost:8123/ ou URL=…)
   Avec ACC=1 : les accessoires portés, dans chaque pose (accessoires/portes/), au lieu des créatures.
   Avec MARCHE=1 : la marche (marches/), et avec ACC=1 en plus, les accessoires qui marchent (accessoires/marches/).
   puis python3 academia/outils3d/dessins.py SORTIE : il range les poses en atlas, dans les deux tailles. */
const {chromium} = require("playwright"), fs = require("fs"), path = require("path");
(async () => {
  const [sortie, ...cles] = process.argv.slice(2), b = await chromium.launch({args: ["--use-angle=swiftshader", "--enable-unsafe-swiftshader"]}); fs.mkdirSync(sortie, {recursive: true});
  const l = cles.length ? cles : fs.readdirSync(path.join(__dirname, "../assets/3d")).filter(f => /^creature_/.test(f)).map(f => f.slice(9, -4));
  await Promise.all([0, 1, 2].map(async k => {
    const p = await b.newPage(); p.on("pageerror", e => console.log("ERREUR", e.message)); await p.goto((process.env.URL || "http://localhost:8123/") + "academia/outils3d/dessins.html"); await p.waitForFunction(() => window.pret);
    for (let i = k; i < l.length; i += 3) { const r = await p.evaluate(([c, a, m]) => window[m ? "dessinerMarche" : "dessiner"](c, a), [l[i], !!process.env.ACC, !!process.env.MARCHE]); if (!r) { console.log(l[i], "pas de modèle"); continue; } fs.writeFileSync(path.join(sortie, l[i] + ".json"), JSON.stringify(r)); console.log(l[i], r.w + "x" + r.h, r.marche ? "foulée " + r.foulee.toFixed(2) + ", " + r.duree + " ms, dépasse " + r.depasse + ", dessous " + r.dessous : ""); }
  }));
  await b.close();
})().catch(e => { console.log("ÉCHEC", e.message); process.exit(1); });
