/* Relit « L’œil qui enquête » sans navigateur : refait l’optique autrement, prouve que chaque manipulation a une solution et que chaque question a une seule bonne réponse, relit les textes, les sources et les images. Appelé par jeu-internet/verifier.js ; seul : node jeu-internet/image/verifier.js */
'use strict';
const fs = require('fs'), path = require('path'), vm = require('vm'), ICI = __dirname, RACINE = path.join(ICI, '../..'), lis = f => fs.readFileSync(path.join(ICI, f), 'utf8');
module.exports = function () {
  const fautes = [], sur = (v, t) => { if (!v && !fautes.includes(t)) fautes.push(t); return v; }; let textes = 0;
  const fen = { document: { createElement: () => ({ getContext: () => null }) } }; fen.window = fen; fen.Math = Math; fen.console = console; vm.createContext(fen);
  ['../../jeu-village/dessins.js', 'optique.js', 'dessins.js', 'cartes.js', 'musee.js'].forEach(f => vm.runInContext(lis(f), fen, { filename: f }));
  const O = fen.Optique, G = fen.Epreuves, C = fen.Cartes, D = fen.Dessins, ids = C.liste.map(x => x.id), pres = (a, b, e) => Math.abs(a - b) <= (e || 1e-6);

  /* ── l’optique, refaite par un rayon qui traverse une image à 300 du trou ── */
  function rayon(t, d) { const pente = t / d; return pente * 300; } for (let t = 20; t <= 200; t += 20) for (let d = 100; d <= 600; d += 50) sur(pres(O.paraitre(t, d), rayon(t, d)), 'taille sur l’image fausse : ' + t + ' à ' + d);
  C.MESURES.forEach(m => { const d = O.pareil(m[0], m[1], m[2]); sur(d === Math.round(d) && d >= 90 && d <= m[1] - 40, 'mesures sans bonne place : ' + m); sur(pres(m[2] / d, m[0] / m[1]), 'triangles différents : ' + m); sur(d !== m[1] - m[0] && d * 2 !== m[1] - m[0], 'deux paris égaux : ' + m); });
  for (let g = 40; g <= 140; g += 5) { const h = 100, l = O.ombre(h, g); sur(pres(Math.atan2(h, l) * 180 / Math.PI, g, 1e-6), 'ombre fausse à ' + g); }
  sur(pres(O.heure(90), 12) && O.heure(45) === 9 && O.heure(135) === 15, 'l’heure du soleil est fausse');
  let sieges = 0, pris = 0; G.SIEGES.forEach(s => { sieges++; if (s.qui) pris++; }); sur(sieges === 28 && pris === 6, 'la salle a ' + pris + ' places prises sur ' + sieges + ' : les textes disent 6 sur 28');

  /* ── un cadre existe-t-il pour chaque histoire ? on essaie tout, de 6 en 6, avec un peu de marge ── */
  const cadres = []; for (let l = 108; l <= 360; l += 6) for (let x = 0; x <= 360 - l; x += 6) for (let y = 0; y <= 240 - l * 2 / 3; y += 6) cadres.push({ x, y, l });
  [['pluie', /arrose… et/, 3], ['pluie', /Il pleut sur le chat/, 60], ['course', /finissent/, 3], ['course', /Le loup poursuit/, 20], ['course', /tout seul/, 20], ['salle', /sur 28/, 1], ['salle', /Salle pleine/, 20]].forEach(q => { const e = C.un(q[0]).init(null), n = cadres.filter(f => q[1].test(e.dit(f))).length; sur(n >= q[2], q[0] + ' : ' + n + ' cadres seulement pour ' + q[1]); });
  ['pluie', 'course', 'salle'].forEach(k => { const e = C.un(k).init(null), m = G.MONDES[k].debut; sur(m.x + m.l <= 360 && m.y + m.l * 2 / 3 <= 240, k + ' : le cadre du début dépasse'); sur(/Il pleut|Le loup poursuit|Salle pleine/.test(e.dit(m)), k + ' : le cadre du début ne trompe pas : ' + e.dit(m)); });

  /* ── deux cents tirages de chaque carte ── */
  const abime = s => /undefined|NaN|\[object/.test(s), lu = (s, ou) => { s = String(s); textes++; sur(!s.includes("'"), ou + ' : apostrophe droite : ' + s); sur(!/\.\.\.| {2}|^ | $/.test(s), ou + ' : espace ou points : ' + s); sur((s.match(/«/g) || []).length === (s.match(/»/g) || []).length, ou + ' : guillemets : ' + s); sur(!/[\u{1F000}-\u{1FAFF}\u2600-\u27BF]/u.test(s), ou + ' : émoji : ' + s); sur(!/\b(4|7) ans\b|il faut d’abord|à débloquer/.test(s.replace(/plus de 70 ans/, '')), ou + ' : âge ou porte fermée : ' + s); return s; };
  C.liste.forEach(x => {
    const v = (f, e) => typeof f === 'function' ? f(e) : f; sur(x.etapes.length >= 2 && x.etapes.length <= 6, x.id + ' : étapes'); sur(!abime(x.ico()), x.id + ' : icône'); lu(x.titre, x.id); lu(x.retenir, x.id); x.plus.forEach(p => { lu(p[0], x.id); lu(p[1], x.id); sur(/\?$/.test(p[0]), x.id + ' : la face d’une carte pose une question'); sur(p[1].length < 260, x.id + ' : réponse longue'); }); if (x.vrai !== 'photos') lu(x.vrai, x.id);
    sur(x.etapes.some(q => q.pari) || x.q === 'musee', x.id + ' : on ne parie pas'); sur(x.liens.length > 0, x.id + ' : aucun lien');
    x.liens.forEach(l => { if (l[0][0] === '#') return sur(ids.includes(l[0].slice(1)), x.id + ' : lien ' + l[0]); let f = path.join(ICI, '..', l[0].split('#')[0]); if (l[0].split('#')[0].endsWith('/')) f = path.join(f, 'index.html'); sur(fs.existsSync(f), x.id + ' : lien mort ' + l[0]); lu(l[1], x.id); });
    for (let g = 1; g <= 200; g++) {
      O.source = O.alea(g); const e = x.init(g % 3 ? 5 + g % 6 : null); e.pari = g % 2;
      x.etapes.forEach((q, k) => { const ou = x.id + ' étape ' + k; if (q.debut) q.debut(e); if (x.id === 'mamain') e.k = 0; sur(!abime(x.scene(e)), ou + ' : dessin abîmé'); const d = v(q.dit, e); if (g < 7) { lu(d, ou); sur(d.length <= 175, ou + ' : consigne longue (' + d.length + ')'); if (q.oui) lu(v(q.oui, e), ou); if (q.non) lu(v(q.non, e), ou); }
        const l = q.choix ? v(q.choix, e) : q.pari ? v(q.pari, e) : null; if (l) { sur(l.length >= 2 && l.length <= 4 && new Set(l).size === l.length, ou + ' : réponses pareilles : ' + l); if (g < 7) l.forEach(t => { lu(t, ou); sur(t.length <= 46, ou + ' : réponse longue : ' + t); }); } sur(!q.choix || q.non, ou + ' : pas de conseil après une erreur'); });
      if (x.id === 'ombres') { sur(!O.memeOmbre(e.v, e.f), 'ombres : l’intruse est d’accord'); sur(e.i >= 0 && e.i < 4, 'ombres : intruse'); }
      if (x.id === 'saison') sur(O.saison(e.v) !== O.saison(e.f) && O.saison(6) !== O.saison(e.v), 'saison : la légende dit vrai, ou c’est gagné d’avance');
      if (x.id === 'calcul') { const l = v(x.etapes[0].pari, e); sur(l.includes('À ' + e.juste + ' cm'), 'calcul : la réponse n’est pas proposée'); }
    }
  });
  O.source = Math.random;
  Object.keys(C.CAS).forEach(k => { const q = C.CAS[k]; sur(C.VERDICTS[q.verdict], k + ' : verdict'); sur(q.dates.length === 3, k + ' : copies'); ['leg', 'bilan'].forEach(c => lu(q[c], k)); q.dates.forEach(d => d.forEach(t => t && lu(t, k))); Object.values(q.ind).forEach(i => i && i.forEach(t => lu(t, k))); sur((q.verdict === 'vrai') === !q.cle, k + ' : une image vraie n’a pas de ruse'); });
  sur(Object.values(C.CAS).some(q => q.verdict === 'vrai'), 'aucune image juste : on apprendrait à douter de tout'); sur(G.QUESTIONS.every(q => C.liste.filter(x => x.q === q.id).length >= 2), 'un doigt a moins de deux cartes');

  /* ── les vraies images et les sources ── */
  const S = fs.readFileSync(path.join(RACINE, 'outils-jeux/sources.md'), 'utf8'), part = (S.split(/^## /m).find(s => s.startsWith('L’œil qui enquête')) || ''); sur(part, 'pas de sources');
  const dates = new Set(); C.liste.filter(x => x.q === 'musee').forEach(x => JSON.stringify([x.etapes.map(q => [q.dit, q.oui, q.non, q.choix].map(f => typeof f === 'function' ? '' : f)), x.plus]).replace(/\b1[4-9]\d\d\b|\b20\d\d\b/g, m => dates.add(m))); dates.forEach(d => sur(part.includes(d), 'sources.md ne parle pas de ' + d));
  const dossier = path.join(ICI, 'vraies'), la = fs.existsSync(dossier) ? fs.readdirSync(dossier) : []; Object.entries(C.IMAGES).forEach(([k, i]) => { sur(la.includes(k + '.webp'), 'image absente : ' + k); sur(/^https:\/\/commons\.wikimedia\.org\/wiki\/File:/.test(i.page) && /domaine public/i.test(i.credit), k + ' : crédit'); sur(part.includes(i.page), k + ' : page absente de sources.md'); lu(i.titre, k); lu(i.credit, k); lu(i.court, k); }); la.forEach(f => sur(C.IMAGES[f.replace('.webp', '')], 'image sans crédit : ' + f));
  ['optique.js', 'dessins.js', 'cartes.js', 'musee.js', 'jeu.js', 'style.css', '../image.html'].forEach(f => { const s = lis(f); (s.match(/https?:\/\/[^\s"'`)]+/g) || []).forEach(u => sur(/^https:\/\/commons\.wikimedia\.org\/wiki\/File:/.test(u), f + ' : adresse extérieure ' + u)); sur(!/<input|<textarea|contenteditable|prompt\(|fetch\(|XMLHttpRequest|sendBeacon/i.test(s), f + ' : saisie ou envoi'); });
  return { fautes, textes, cartes: C.liste.length, images: Object.keys(C.IMAGES).length };
};
if (require.main === module) { const r = module.exports(); r.fautes.forEach(f => console.log('  - ' + f)); console.log(r.cartes + ' cartes, ' + r.textes + ' textes, ' + r.images + ' vraies images : ' + (r.fautes.length ? r.fautes.length + ' problème(s).' : 'tout est bon.')); process.exit(r.fautes.length ? 1 : 0); }
