// node univers/outils/signes.js [--photos=dossier] [-v] : les dessins des idées (univers/signes.js) à l'épreuve, à 46 pixels, en couleurs et en gris (quelques secondes).
// les idées et les petites notes qui attendent encore leur dessin sont nommées ; une seule main (trois traits, une palette) ; rien d'important hors du rond ; et deux à deux, aucun ne ressemble trop à un autre.
// L'épreuve de l'épreuve : un dessin copié, retourné ou à peine déplacé doit être refusé ; (le signe de famille, pour une idée sans dessin : outils/chemin.js, « fils »). La planche : planche-couleurs.png, planche-gris.png, planche-grande.png.
'use strict';
const fs = require('fs'), path = require('path'), { chromium } = require('playwright'), A = process.argv.slice(2), D = (A.find(x => /^--photos=/.test(x)) || '').slice(9), V = A.includes('-v'), SI = require('../signes.js'), { X } = require('./charger.js')(), T = X.etoiles;
let n = 0, ko = 0; const ok = (v, t) => { n++; if (!v) { ko++; console.log('✗ ' + t); } }, ids = Object.keys(T).filter(i => T[i].sorte === 'savoir' || T[i].sorte === 'note'), css = fs.readFileSync(path.join(__dirname, '../chemin.css'), 'utf8').replace(/@font-face[^}]*}/, '');

/* ---------- une seule main ---------- */
const TRAITS = ['0.5', '.5', '1.2', '2', '3', '3.5', '4', '4.5', '5', '5.5', '6', '7', '9', '10'], PALETTE = Object.values(SI.couleurs).concat('#ff0000', '#00ff00', '#0000ff'); let poids = 0;   // les trois lumières de « couleurs » sont pures : c'est le sujet
const dessines = ids.filter(i => SI.de(i)); ok(dessines.length > 140, 'dessins : ' + dessines.length); if (dessines.length < ids.length) console.log('Attendent leur dessin (elles portent le signe de leur famille, ce n’est pas une erreur) : ' + ids.filter(i => !SI.de(i)).join(' '));
SI.liste.forEach(k => ok(T[k.includes(':') ? k : 's:' + k], 'un dessin sans idée : ' + k)); ok(SI.de('s:une-idee-de-demain') === '' && SI.de('s:constructor') === '', 'une idée sans dessin ne rend rien');
dessines.forEach(i => { const d = SI.de(i); poids += d.length; ok(!/NaN|undefined|Infinity/.test(d), i + ' : un nombre manque'); ok(!/<text|<image|<style| id=|url\(/.test(d), i + ' : ni lettre écrite, ni image, ni numéro'); ok(d.length < 3600, i + ' : trop lourd, ' + d.length);
  (d.match(/(fill|stroke)="[^"]*"/g) || []).forEach(x => ok(PALETTE.includes(x.split('"')[1]), i + ' : couleur hors de la palette, ' + x)); (d.match(/stroke-width="[^"]*"/g) || []).forEach(x => ok(TRAITS.includes(x.split('"')[1]), i + ' : trait inconnu, ' + x)); });

(async () => {
  const nav = await chromium.launch(), p = await nav.newPage({ viewport: { width: 1000, height: 700 }, reducedMotion: 'reduce' }), rond = (s, nom, t) => '<span class="astre idee" style="--n:' + t + 'px;--c:#5fe0a0"><span class="corps"><span class="dedans">' + s + '</span></span>' + (nom ? '<span class="nom">' + nom + '</span>' : '') + '</span>';
  const page = (l, t, large, noms, gris) => p.setContent('<style>' + css + 'html,body{height:auto;overflow:visible;display:block}body{background:#0f1233;width:' + large + 'px}#pl{display:flex;flex-wrap:wrap;gap:8px;padding:8px;' + (gris ? 'filter:grayscale(1)' : '') + '}#pl .astre{width:' + (noms ? t + 40 : t) + 'px}#pl .nom{font-size:13px}</style><div id="pl">' + l.map(x => rond(x[1], noms ? x[0] : '', t)).join('') + '</div>');
  // les images telles qu'on les voit : 46 pixels, dans leur rond
  async function voir(l) {
    await page(l, 46, 820, false, false); const url = (await p.locator('#pl').screenshot()).toString('base64');
    return p.evaluate(async ([url, n]) => { const im = new Image(); im.src = 'data:image/png;base64,' + url; await im.decode(); const c = document.createElement('canvas'); c.width = im.width; c.height = im.height; const x = c.getContext('2d'); x.drawImage(im, 0, 0); const o = document.querySelector('#pl').getBoundingClientRect(); return [...document.querySelectorAll('#pl .corps')].map(e => { const r = e.getBoundingClientRect(), d = x.getImageData(Math.round(r.left - o.left), Math.round(r.top - o.top), 46, 46).data, t = []; for (let i = 0; i < d.length; i += 4) t.push(d[i], d[i + 1], d[i + 2]); return t; }); }, [url, l.length]);
  }
  // une image réduite à 23 sur 23, un peu floue comme l'œil d'un enfant pressé ; en couleurs (3 canaux), et en gris, où seule la forme compte
  const DANS = []; for (let y = 0; y < 23; y++) for (let x = 0; x < 23; x++) if (Math.hypot(x - 11, y - 11) < 9.3) DANS.push([x, y]);
  function reduire(t) { const o = [[], [], [], []]; for (let y = 0; y < 23; y++) for (let x = 0; x < 23; x++) { for (let k = 0; k < 3; k++) { let s = 0, m = 0; for (let j = -1; j < 3; j++) for (let i = -1; i < 3; i++) { const X = 2 * x + i, Y = 2 * y + j; if (X >= 0 && Y >= 0 && X < 46 && Y < 46) { s += t[3 * (Y * 46 + X) + k]; m++; } } o[k].push(s / m); } const q = y * 23 + x; o[3].push(0.3 * o[0][q] + 0.59 * o[1][q] + 0.11 * o[2][q]); } return o; }
  // écart en couleurs : de 0 (la même) à 100 ; pareil en gris : de -1 à 1 (la même forme). On cherche le meilleur recouvrement, à deux cases près
  function comparer(a, b) {
    let ec = 1e9, gr = -1; for (let dy = -2; dy <= 2; dy++) for (let dx = -2; dx <= 2; dx++) { let s = 0, m = 0, sa = 0, sb = 0, aa = 0, bb = 0, ab = 0; for (const [x, y] of DANS) { const X = x + dx, Y = y + dy; if (Math.hypot(X - 11, Y - 11) >= 9.3) continue; const i = y * 23 + x, j = Y * 23 + X; m++; for (let k = 0; k < 3; k++) s += (a[k][i] - b[k][j]) ** 2; const u = a[3][i], v = b[3][j]; sa += u; sb += v; aa += u * u; bb += v * v; ab += u * v; }
      ec = Math.min(ec, Math.sqrt(s / m / 3) / 2.55); gr = Math.max(gr, (ab - sa * sb / m) / Math.sqrt((aa - sa * sa / m) * (bb - sb * sb / m) || 1)); } return [ec, gr];
  }
  // trop semblables : presque les mêmes couleurs au même endroit, ou la même forme en gris sans que les couleurs les séparent
  const ECART = 14, FORME = 0.8, trop = c => c[0] < ECART || c[1] > FORME && c[0] < 22, ensemble = (a, b) => !!X.entre(a, b) || X.voisines(a, false).some(v => X.entre(v.id, b)) || T[a].notion && T[a].notion === T[b].notion;
  try {
    const l = dessines.map(i => [i, SI.de(i)]), im = (await voir(l)).map(reduire), paires = [];
    for (let i = 0; i < l.length; i++) for (let j = i + 1; j < l.length; j++) paires.push([l[i][0], l[j][0], ...comparer(im[i], im[j])]);
    paires.forEach(q => { n++; if (trop([q[2], q[3]])) { n--; ok(0, q[0] + ' et ' + q[1] + ' se ressemblent trop' + (ensemble(q[0], q[1]) ? ', et on les voit ensemble' : '') + ' (écart ' + q[2].toFixed(1) + ', forme ' + q[3].toFixed(2) + ')'); } });
    const proches = paires.slice().sort((a, b) => a[2] - b[2]), formes = paires.slice().sort((a, b) => b[3] - a[3]), dit = q => q[0] + ' / ' + q[1] + ' ' + q[2].toFixed(1) + ' ; ' + q[3].toFixed(2); console.log('Les plus proches en couleurs : ' + proches.slice(0, V ? 25 : 3).map(dit).join(V ? '\n  ' : ' | ')); console.log('Les plus proches en gris : ' + formes.slice(0, V ? 25 : 3).map(dit).join(V ? '\n  ' : ' | '));
    // rien d'important hors du rond : un dessin ne laisse pas voir qu'on l'a coupé, et il remplit sa place
    im.forEach((o, i) => { const g = DANS.map(([x, y]) => o[3][y * 23 + x]), m = g.reduce((a, b) => a + b, 0) / g.length, e = Math.sqrt(g.reduce((a, b) => a + (b - m) ** 2, 0) / g.length); ok(e > 14, l[i][0] + ' : trop pâle en gris (' + e.toFixed(0) + ')'); });
    // l'épreuve de l'épreuve : une copie, une copie déplacée d'un pixel, une copie à peine plus petite sont refusées, pour chaque dessin
    for (const [nom, f] of [['copiée', s => s], ['déplacée', s => s.replace('0 0 48 48', '-1.2 -1 48 48')], ['réduite', s => s.replace('0 0 48 48', '-1.5 -1.5 51 51')]]) { const c = (await voir(l.map(x => [x[0], f(x[1])]))).map(reduire), rate = l.filter((x, i) => !trop(comparer(im[i], c[i]))).map(x => x[0]); ok(rate.length <= (nom === 'copiée' ? 0 : l.length * 0.1), 'l’épreuve laisse passer une image ' + nom + ' : ' + rate.join(' ')); }
    if (D) { fs.mkdirSync(D, { recursive: true }); const nomme = l.map(x => [x[0].replace(/^s:/, ''), x[1]]); for (const [f, t, large, noms, gris] of [['planche-couleurs', 46, 820, false, false], ['planche-gris', 46, 820, false, true], ['planche-grande', 92, 1400, true, false]]) { await page(nomme, t, large, noms, gris); await p.locator('#pl').screenshot({ path: path.join(D, f + '.png') }); } }
  } catch (e) { ok(0, e.message.split('\n')[0]); }
  await nav.close(); console.log(dessines.length + ' dessins, ' + Math.round(poids / dessines.length) + ' caractères en moyenne ; ' + n + ' contrôles, ' + ko + ' échec(s).'); process.exit(ko ? 1 : 0);
})();
