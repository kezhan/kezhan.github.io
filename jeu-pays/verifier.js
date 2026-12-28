// node jeu-pays/verifier.js : sans navigateur, en quelques secondes. Relit chaque phrase aux trois niveaux, refait les comptes (places, points, dates), dessine chaque scène, et vérifie que chaque année a sa source.
'use strict';
const fs = require('fs'), path = require('path'); global.window = global; ['drapeaux', 'terres', 'ondes', 'dessins', 'icones', 'monde', 'gestes', 'scenes', 'scenes2', 'scenes3', 'paires', 'paires2', 'paires3', 'familles'].forEach(f => require('./' + f + '.js'));
const V = global.Voyages, D = global.Dessins, F = global.Drapeaux, T = global.Terres, G = global.Gestes, O = global.Ondes; let n = 0, ko = 0; const lu = f => fs.readFileSync(path.join(__dirname, f), 'utf8'), src = lu('SOURCES.md'), la = f => fs.existsSync(path.join(__dirname, f));
const ok = (v, t) => { n++; if (!v && ko++ < 200) console.log('✗ ' + t); }, sain = t => typeof t === 'string' && !/NaN|undefined|null|Infinity|\[object/.test(t);

/* ---------- les vrais nombres (SOURCES.md) : habitants, km² ---------- */
const VRAI = { nl: [18130208, 33893], lu: [690959, 2586], id: [284.4e6, 1904569], mc: [38857, 2.08], no: [5627400, 323802], is: [394324, 103000], au: [27.6e6, 7.69e6], nz: [5357300, 268838], td: [20.3e6, 1284000], ro: [19.07e6, 238391], sn: [18.5e6, 196722], ml: [24.5e6, 1240192], ie: [5525600, 70273], ci: [32.2e6, 322460], dk: [6044001, 42952], ch: [9127100, 41285], co: [53.4e6, 1141748], ec: [18135478, 256370] };
Object.keys(VRAI).forEach(k => ok(k in T.pays && F[k], k + ' : une carte et un drapeau'));
const PROP = { nl: 1.5, lu: 5 / 3, id: 1.5, mc: 1.25, pl: 1.6, no: 22 / 16, is: 25 / 18, au: 2, nz: 2, td: 1.5, ro: 1.5, sn: 1.5, ml: 1.5, ie: 2, ci: 1.5, dk: 37 / 28, ch: 1, co: 1.5, ec: 1.5 }; Object.keys(PROP).forEach(k => { const b = F[k][0].split(' ').map(Number); ok(Math.abs(b[2] / b[3] - PROP[k]) < 0.015, k + ' : proportions officielles ' + b[2] / b[3]); });

/* ---------- les voyages ---------- */
ok(V.liste.length === 9 && new Set(V.liste.map(x => x.id)).size === 9, 'neuf voyages'); const PARLE = /^(dit|oui|non|mot|indice|encore|trouve|suite|q|qSerre|ouiSerre|indiceSerre|pose|question|titre|dits)$/, annees = new Set(); let phrases = 0;
function phrase(t, ou, bouton) { phrases++; ok(sain(t), ou + ' : ' + t); ok(!/ {2}|[a-zé]'[a-zéèà]/i.test(t), ou + ' : espace double ou apostrophe droite « ' + t + ' »'); ok(t.length <= (bouton || 330), ou + ' : trop long (' + t.length + ') « ' + t + ' »'); if (!bouton) ok(/[.!?…:»]$/.test(t), ou + ' : pas de point « ' + t + ' »'); ok(!/\b\d+ ans\b.{0,12}(pour|dès)|tranche|niveau|module|quiz/i.test(t), ou + ' : mot de fabrication « ' + t + ' »'); (t.match(/\b(1[0-9]|20)\d\d\b/g) || []).forEach(a => annees.add(a)); }
function relire(o, ou, niv) { if (!o || typeof o !== 'object') return; for (const c in o) { let v = o[c]; if (typeof v === 'function') { if (PARLE.test(c)) ['hasard', 'famille', 'copie', undefined, 0, 1, 2].forEach(p => { let r = v({ paris: p, niv }); if (Array.isArray(r)) r = r[Math.min(niv, r.length - 1)]; phrase(r, ou + '.' + c); }); continue; } if (Array.isArray(v) && v.length && v.every(z => typeof z === 'string') && PARLE.test(c)) v = v[Math.min(niv, v.length - 1)]; if (typeof v === 'string' && PARLE.test(c)) { if (v) phrase(v, ou + '.' + c, /mot|trouve|pose|titre/.test(c) && 72); } else if (typeof v === 'object') relire(v, ou + '.' + c, niv); } }
const S = [{ w: 600, h: 420, large: true, niv: 1 }, { w: 350, h: 560, large: false, niv: 0 }, { w: 470, h: 290, large: true, niv: 2 }], essai = (f, t) => { try { const s = f(); ok(sain(s), t + ' : dessin'); } catch (e) { ok(false, t + ' : ' + e.message); } };
V.toutes().forEach(x => {
  ok(x === V.carte ? x.pas.length === x.familles.length + 1 && !!x.titre : x.pas.length === 6 && x.titre && F[x.a] && F[x.b], x.id + ' : tous les pas'); x.pas.forEach((p, i) => [0, 1, 2].forEach(niv => {
    const l = p.etapes.filter(q => (q.min || 0) <= niv && niv <= (q.max === undefined ? 9 : q.max)), ou0 = x.id + ' pas ' + (i + 1) + ' niveau ' + niv; ok(l.length > 0, ou0 + ' : quelque chose à faire');
    l.forEach((q, j) => { const ou = ou0 + '.' + (j + 1) + ' ' + q.type; ok(!!G[q.type] && ['init', 'dessin', 'coup'].every(f => typeof G[q.type][f] === 'function'), ou + ' : un geste connu'); relire(q, ou, niv); ok(!!q.suite, ou + ' : la question qui mène plus loin'); ok(!!q.dit, ou + ' : une consigne');
      if (q.type === 'choix') ok(q.reponses ? q.reponses.length > 1 : true, ou + ' : au moins deux réponses');
      if (q.type === 'remplir') { const k = VRAI[q.g][1] / VRAI[q.m][1]; ok(Math.floor(k) === q.vrai && q.choix.includes(q.vrai), ou + ' : ' + q.vrai + ' fois, le calcul donne ' + k.toFixed(2)); }
      if (q.type === 'gens') { ok(q.pg === Math.round(VRAI[q.g][0] / 1e5) && q.pm === Math.round(VRAI[q.m][0] / 1e5), ou + ' : points ' + q.pg + ' et ' + q.pm + ', calcul ' + VRAI[q.g][0] / 1e5 + ' et ' + VRAI[q.m][0] / 1e5); const dg = VRAI[q.g][0] / VRAI[q.g][1], dm = VRAI[q.m][0] / VRAI[q.m][1]; if (q.serre) ok((dg > dm ? 'g' : 'm') === q.serre, ou + ' : le plus serré'); }
      if (q.type === 'famille') { ok(q.montre.includes(q.intrus) && q.montre.every(k => F[k] && q.noms[k]), ou + ' : drapeaux et noms'); }
      if (q.type === 'hymne') { const f = q.air || q.son || q.fichier || ''; ok(q.onde && q.onde.length > 20, ou + ' : la forme du son'); }
      (JSON.stringify(q).match(/"(ico|piece)":"(\w+)"/g) || []).forEach(z => ok(!!D.I[z.split('"')[3]], ou + ' : icône ' + z)); S.forEach(s => { if (q.type === 'choix') essai(() => q.scene({}, s), ou); if (q.type === 'curseur') [0, 0.5, 1].forEach(v => essai(() => q.scene(s, v, { v }) + q.poignee(s, v), ou)); if (q.type === 'batir') [[null, 0], [q.bon, 0.6], [q.bon, 1]].forEach(z => essai(() => q.scene(s, { ou: z[0], u: z[1] }) + q.lieux(s), ou)); if (q.images) q.images.forEach(im => essai(() => im.scene(s), ou + ' ' + im.date)); });
      if (q.images) q.images.forEach(im => (String(im.date).match(/\b1\d\d\d|\b20\d\d/g) || []).forEach(a => annees.add(a)));
    });
  }));
});
ok(phrases > 700, 'toutes les phrases relues ' + phrases); [...annees].forEach(a => ok(src.includes(a), 'une source pour ' + a));

/* ---------- la carte des familles : un pays n'a qu'une famille, il est sur la carte, il a son drapeau et son nom ---------- */
const vusF = new Set(); V.carte.familles.forEach((f, i) => { ok(f.l.includes(f.k) && V.carte.pas[i + 1].nom === f.nom, f.id + ' : son fondateur et son pas'); ok(!!V.un(V.carte.pas[i + 1].va), f.id + ' : mène à un voyage'); f.l.forEach(k => { ok(!vusF.has(k), k + ' : une seule famille'); vusF.add(k); ok(F[k] && V.pays[k] && D.I['f_' + k], k + ' : drapeau, nom, icône'); }); });
[[360, 200], [900, 500]].forEach(z => essai(() => V.monde(z[0], z[1]), 'la carte du monde')); ok(new Set(V.carte.familles.map(f => f.f)).size === 7, 'sept couleurs différentes');

/* ---------- ce qui doit être dit, ce qui ne doit pas l'être ---------- */
const tout = ['paires.js', 'paires2.js', 'paires3.js', 'familles.js'].map(lu).join(' '); ['la capitale reste Jakarta', 'Les historiens n’y croient pas', 'dit-on le plus souvent', 'des dizaines de milliers d’années', 'certains doutent'].forEach(q => ok(tout.includes(q), 'la nuance est dite : ' + q)); [/tribu/i, /primitif/i, /découvert(e|es|s)? par les (Européens|Anglais)/i, /sauvages/i, /pays pauvre/i, /invisibles? depuis la France/].forEach(q => ok(!q.test(tout), 'jamais dit : ' + q));

/* ---------- les fichiers ---------- */
['nl', 'lu', 'id', 'mc', 'no', 'is', 'au', 'nz', 'ro', 'ie', 'dk', 'co', 'ec'].forEach(k => ok(la('sons/' + k + '.mp3') && O[k] && fs.statSync(path.join(__dirname, 'sons/' + k + '.mp3')).size < 700e3, 'l’hymne ' + k)); ['td', 'sn', 'ml', 'ci', 'ch'].forEach(k => ok(!la('sons/' + k + '.mp3'), k + ' : musique protégée ou sans partition sûre, absente'));
fs.readdirSync(path.join(__dirname, 'photos')).forEach(f => ok(tout.includes("'" + f + "'") && src.includes(f === 'amsterdam.jpg' ? 'Tobias Niepel' : '`' + f + '`'), 'photo utilisée et créditée ' + f)); (tout.match(/image: '[^']+'/g) || []).forEach(z => ok(la('photos/' + z.split("'")[1]), 'photo ' + z)); (tout.match(/credit: '[^']+'/g) || []).forEach(z => ok(/CC BY|domaine public/i.test(z), 'licence ' + z));
const page = lu('index.html'); fs.readdirSync(__dirname).filter(f => /\.(js|css)$/.test(f) && f !== 'verifier.js').forEach(f => { ok(page.includes(f + '?v='), 'la page charge ' + f); ok(!/https?:\/\//.test(lu(f).replace(/http:\/\/www\.w3\.org\/\S+/g, '')), f + ' : rien ne vient d’ailleurs'); });
console.log(n + ' contrôles, ' + ko + ' échec(s).'); process.exit(ko ? 1 : 0);
