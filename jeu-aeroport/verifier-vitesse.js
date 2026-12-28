// node jeu-aeroport/verifier-vitesse.js : les nombres de « C'est rapide comment ? » sont-ils justes, refaits à part ?
'use strict';
(async () => {
  const v = await import('./vitesses.js'), fs = require('fs'), txt = fs.readFileSync(__dirname + '/vitesse.js', 'utf8'); let n = 0, k = 0;
  const ok = (x, t) => { n++; if (!x) { k++; console.log('NON : ' + t); } }, pres = (a, b, e) => Math.abs(a - b) <= e;
  v.VITESSES.forEach((x, i) => { ok(x[2] > 0 && x[1] && x[3][0] === '#' && x[3].length === 7, x[0]); if (i) ok(x[2] > v.VITESSES[i - 1][2], x[0] + ' : pas dans l’ordre'); });
  ok(v.parSeconde(900) === 250, '900 km/h = 250 m/s');
  ok(pres(343 * 3.6, v.kmh('son'), 1), 'le son');
  ok(pres(299792.458 * 3600, v.kmh('lumiere'), 2), 'la lumière');
  ok(pres(40075 / 24, v.kmh('sol'), 5), 'le sol à l’équateur : ' + 40075 / 24);
  ok(pres(2 * Math.PI * 149597870 / (365.25 * 24), v.kmh('terre'), 400), 'la Terre autour du Soleil');
  ok(pres(2 * Math.PI * (6371 + 408) / 1.545, v.kmh('iss'), 300), 'la station spatiale');
  ok(v.CHEMIN / 5 === 180 && 180 / 24 === 7.5, '180 heures, 7 jours et demi');
  const h = (km, a) => { const t = Math.round(km / a * 60); return Math.floor(t / 60) + ' h ' + String(t % 60).padStart(2, '0'); };
  ok(txt.includes("tgv: '" + h(900, 320) + "'"), 'TGV : ' + h(900, 320));
  ok(txt.includes("voiture: '" + h(900, 130) + "'"), 'voiture : ' + h(900, 130));
  ok(pres(v.solA(50), 1073, 1), 'Luxembourg : ' + v.solA(50));
  ok(v.solA(56) > 900 && v.solA(58) < 900 && pres(v.egalite(900), 57.4, .1), 'le sol va comme l’avion à ' + v.egalite(900));
  ok(v.solA(43) > 1000 && v.solA(51) > 1000, 'plus de 1 000 km/h de Marseille à Lille');
  ok(v.solA(0) / 900 > 1.8 && v.solA(0) / 900 < 2, 'presque deux fois');
  ok(pres(v.parSeconde(v.TRAIN) * v.SAUT, 42, .5), 'le train pendant le saut');
  ok(v.heureSoleil(0) === 12 && pres(v.heureSoleil(Math.PI / 2), 18, 1e-9) && pres(v.heureSoleil(-Math.PI / 2), 6, 1e-9), 'l’heure du Soleil');
  ok(v.kmh('lumiere') / 900 > 1e6, 'plus d’un million de fois');
  for (let l = 0; l <= 80; l++) ok(typeof v.lieu(l) === 'string', 'lieu ' + l);
  ok(v.lieu(49.6) === 'Vers Luxembourg', 'Luxembourg');
  ok(txt.includes('À faire avec un grand'), 'à faire avec un grand');
  console.log(n + ' contrôles, ' + k + ' erreur(s)'); process.exit(k ? 1 : 0);
})();
