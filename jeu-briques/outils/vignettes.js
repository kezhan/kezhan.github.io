#!/usr/bin/env node
// node jeu-briques/outils/vignettes.js [chien maison… essai-pile…] : refait les images de l'accueil (images/<modèle>.webp, 480 × 360) avec la vraie 3D du jeu.
'use strict';
const fs = require('fs'), path = require('path'), C = require('../../outils-jeux/tous.js'), D = path.join(__dirname, '../images'); global.window = global; require('../pieces.js'); require('../modeles.js');
const PHOTO = async () => { const v = Briquetier.vue(); v.photo(960, 720, '#f1d7ac'); const u = v.photo(960, 720, '#f1d7ac'), i = new Image(); i.src = u; await i.decode(); const c = document.createElement('canvas'); c.width = 480; c.height = 360; const x = c.getContext('2d'); x.imageSmoothingQuality = 'high'; x.drawImage(i, 0, 0, 480, 360); return c.toDataURL('image/webp', 0.86).split(',')[1]; };
(async () => {
  const voulus = process.argv.slice(2), s = await C.serveur(), nav = await require('playwright').chromium.launch({ args: ['--use-gl=angle', '--use-angle=swiftshader', '--enable-unsafe-swiftshader'] }), p = await nav.newPage({ viewport: { width: 1000, height: 760 } }); fs.mkdirSync(D, { recursive: true });
  await p.goto(`http://127.0.0.1:${s.address().port}/jeu-briques/?presse`); await p.waitForFunction(() => window.Briquetier);
  for (const m of Modeles.liste.filter(m => !voulus.length || voulus.includes(m.id))) {
    await p.evaluate(id => Briquetier.modele(id), m.id); await p.waitForFunction(() => Briquetier.vue() && document.querySelector('#outils [data-a="go"]'));
    const b = await p.evaluate(PHOTO);
    fs.writeFileSync(path.join(D, m.id + '.webp'), b, 'base64'); console.log(m.id, Math.round(b.length * 0.75 / 1024) + ' Ko');
  }
  // les essais : une scène choisie pour chacun
  const SCENES = { pile: () => { const v = Briquetier.vue(), b = LoisPile.meilleure(4); v.fanion('pari', null); v.poser(b.map((x, i) => ({ t: 'livre', x: (x - 1) * 6, z: 0, y: i * 2, r: 0, c: ['vert', 'jaune', 'bleu', 'rouge'][i] })), [{ t: 'b11', x: -7, y: -3, z: 0, r: 0 }, { t: 'b11', x: 6, y: 7, z: 3, r: 0 }]); v.cote(0.35, 0.22); }, boulier: () => { const v = Briquetier.vue(); v.poser(Essais.comptes.boulier([4, 3])); v.cote(0.3, 0.4); }, rang: () => { const v = Briquetier.vue(); v.poser(Essais.comptes.paquets(10, 'b24')); v.cote(0.35, 0.75); }, pyramide: () => { const v = Briquetier.vue(); v.poser(Essais.comptes.pyramide(4)); v.cote(0.5, 0.45); }, maison: () => { const v = Briquetier.vue(), L = LoisMaison; v.toit(null); v.placer('dedans'); v.humeur('joie'); v.poser(L.murs(3, true).concat(L.pignons(3, 1))); v.toit(1, 3); v.cote(0.42, 0.34); v.serrer(0.95); }, balance: () => { const v = Briquetier.vue(), A = Aide.P, k = [], n = Essais.balance.pile; v.redresser(); v.cales(false); v.poser([A('b14', -0.5, 0, 0, 1, 'orange'), A('b14', -0.5, 0, 3, 1, 'orange')].concat(n({ c: -1, n: 2, k: 2 }), n({ c: 1, n: 1, k: 4 }))); v.cote(0.3, 0.4); v.serrer(1.25); }, corde: () => { Briquetier.vue().cote(0.45, 0.55); }, dos: () => { const v = Briquetier.vue(), P = Aide.P; v.poser([P('b24', 0, 0, 0, 0, 'rouge'), P('b22', 3, 1, 3, 0, 'jaune'), P('b24', 0, -1, 3, 1, 'bleu'), P('b22', -1, 1, 6, 0, 'vert')]); v.cote(0.6, 0.5); } };
  for (const i of Object.keys(SCENES).filter(i => !voulus.length || voulus.includes('essai-' + i))) {
    await p.evaluate(i => Briquetier.essai(i, true), i); await p.waitForFunction(() => Briquetier.vue() && document.querySelector('#outils button') && (Briquetier.ecran() !== 'maison' || Briquetier.etat().habitant)); await p.evaluate('(' + SCENES[i] + ')()'); const b = await p.evaluate(PHOTO); fs.writeFileSync(path.join(D, 'essai-' + i + '.webp'), b, 'base64'); console.log('essai-' + i, Math.round(b.length * 0.75 / 1024) + ' Ko');
  }
  // le robot n'a pas de 3D : une photo de son tapis, à la même taille
  if (!voulus.length || voulus.includes('essai-robot')) {
    await p.setViewportSize({ width: 760, height: 900 }); await p.evaluate(() => Briquetier.essai('robot', true)); await p.waitForFunction(() => document.querySelector('.lui') && !Briquetier.etat().occupe); await p.waitForTimeout(600); await p.addStyleTag({ content: '#scene{position:fixed!important;inset:0 auto auto 0!important;width:480px!important;height:360px!important;min-height:0!important;border-radius:0!important;z-index:99;background:#f1d7ac!important}.case.pied{box-shadow:inset 0 0 0 1px rgba(120,70,30,.22)!important}' });
    const png = (await p.screenshot({ clip: { x: 0, y: 0, width: 480, height: 360 } })).toString('base64'), b = await p.evaluate(async u => { const i = new Image(); i.src = 'data:image/png;base64,' + u; await i.decode(); const c = document.createElement('canvas'); c.width = 480; c.height = 360; c.getContext('2d').drawImage(i, 0, 0); return c.toDataURL('image/webp', 0.86).split(',')[1]; }, png); fs.writeFileSync(path.join(D, 'essai-robot.webp'), b, 'base64'); console.log('essai-robot', Math.round(b.length * 0.75 / 1024) + ' Ko');
  }
  await nav.close(); s.close();
})();
