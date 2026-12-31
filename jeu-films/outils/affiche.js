// node jeu-films/outils/affiche.js [film…] : refait l'affiche des films dessinés (affiches/<film>.webp, 960 de large), une image du film sans aucun texte autour. À relancer quand un dessin change.
'use strict';
const path = require('path'), fs = require('fs'), C = require('../../outils-jeux/tous.js'), choix = process.argv.slice(2).filter(x => x[0] !== '-');
const VUES = { moitie: ['quart', 2.9, 0.72, -95], retenue: ['boite', 2.02, 0.86, -75, -110], jour: ['tour', 1.72, 0.84, -105], ete: ['fin', 2, 0.98, -115], moins: ['avance', 1.6, 0.86, -40], corde: ['vite', 0.6, 0.94, -110], bateau: ['fin', 1, 0.86, 10], lune: ['soirs', 1.5, 1, -20], arc: ['fin', 1.5, 1, -110], boeuf: ['couche', 1.4, 0.98, -30], hanzi: ['mont', 0.6, 1, -80], enclos: ['fin', 1.5, 0.98, -50] };      // la scène, l'instant, la taille et le décalage : le sujet reste en haut, le titre se pose en bas
(async () => {
  const s = await C.serveur(), b = await require('playwright').chromium.launch({ args: ['--use-gl=angle', '--use-angle=swiftshader', '--enable-unsafe-swiftshader'] });
  await Promise.all(Object.keys(VUES).filter(k => !choix.length || choix.includes(k)).map(async film => {
    const p = await b.newPage({ viewport: { width: 960, height: 760 } }); await p.goto('http://127.0.0.1:' + s.address().port + '/jeu-films/#' + film); await p.waitForFunction(() => window.Cinema && Cinema.film()); await p.waitForTimeout(1200);
    const url = await p.evaluate(async ([k, id, u, taille, haut, cote]) => {
      const x = Films[k], S = x.scenes.find(s => s.id === id), c = document.createElement('canvas'), L = 960, H = 640, v = [0, 0].concat(x.peint), z = Math.max(L / v[2], H / v[3]) * taille, dx = L / 2 - z * v[2] / 2 + (cote || 0), dy = H / 2 - z * v[3] / 2 + haut; c.width = L; c.height = H; const d = c.getContext('2d'); d.d = 1;
      ['texte', 'etiquette'].forEach(n => { const f = Pinceau[n]; Pinceau[n] = (c, t, ...r) => /[a-zà-ÿ]{2}/i.test(t) ? undefined : f(c, t, ...r); });      // aucun mot : la même affiche sert dans toutes les langues
      const m = {}; const o = { p: (a, b) => [dx + z * a, dy + z * b], k: z, u, t: 1.9, m, l: L, h: H, haut: 0, bas: H, fige: false, Gestes }; S.dessin(d, o); await new Promise(r => setTimeout(r, 900)); d.clearRect(0, 0, L, H); S.dessin(d, o); let q = 0.86, r; do { r = c.toDataURL('image/webp', q); q -= 0.08; } while (r.length > 190e3 && q > 0.3); return r;
    }, [film, ...VUES[film]]);
    fs.writeFileSync(path.join(__dirname, '../affiches/' + film + '.webp'), Buffer.from(url.split(',')[1], 'base64')); console.log(film + ' ' + Math.round(fs.statSync(path.join(__dirname, '../affiches/' + film + '.webp')).size / 1024) + ' ko'); await p.close();
  })); await b.close(); s.close();
})();
