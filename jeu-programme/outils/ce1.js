#!/usr/bin/env node
/* node jeu-programme/outils/ce1.js [--part=1/3] [--lignes=fracun,frac] [--tailles=360x640] [--captures=DOSSIER]
 * On choisit le CE1 et on joue chaque ligne avec de vrais clics, cinq questions, dans cinq tailles d'écran ; rien ne déborde, et chaque bouton des nouvelles parties fait 44 px.
 * Puis on se trompe exprès : la première erreur ouvre une explication, la deuxième montre la réponse. Trois pages à la fois. */
'use strict';
const http = require('http'), fs = require('fs'), path = require('path'), R = path.join(__dirname, '../..'), opt = n => (process.argv.find(a => a.startsWith('--' + n + '=')) || '').slice(n.length + 3);
const D = opt('captures'), [PART, SUR] = (opt('part') || '1/1').split('/').map(Number), SEULES = opt('lignes') ? opt('lignes').split(',') : null, TAILLES = (opt('tailles') || '390x844,844x390,1024x768,360x640,667x375').split(',').map(t => t.split('x').map(Number));
const CE = opt('classe') || 'fr-ce1-maths', NIVEAU = CE === 'fr-gs-maths' ? 'Grande section' : CE.split('-')[1].toUpperCase(), MAT = { francais: 'Français', sciences: 'Sciences', histgeo: 'Histoire-géographie' }[CE.split('-')[2]], FR = !!MAT; // ce2.js, gs.js, francais.js et sciences.js s'en servent aussi
// --aussi=LxH,… : chaque question est aussi mesurée à ces tailles, dans la page de même sens (debout ou couchée)
const AUSSI = (l, h) => opt('aussi').split(',').map(t => t.split('x').map(Number)).filter(t => t[0] > t[1] === l > h);
const UNE = { 'fr-cp-sciences': 'glaceS', 'fr-ce1-sciences': 'circuitS', 'fr-ce2-sciences': 'muesS', 'fr-cm1-sciences': 'cleS', 'fr-cm2-sciences': 'luneS', 'fr-cp-histgeo': 'ventsH', 'fr-ce1-histgeo': 'periodesH', 'fr-ce2-histgeo': 'fleuvesH', 'fr-cm1-histgeo': 'explorerH', 'fr-cm2-histgeo': 'europeH' }[CE] || (CE === 'fr-gs-maths' ? 'motifs' : CE === 'fr-ce1-francais' ? 'homoaF' : CE === 'fr-ce2-francais' ? 'roleF' : CE === 'fr-cm1-francais' ? 'laboF' : CE === 'fr-cm2-francais' ? 'labo5F' : FR ? 'sujetF' : 'relation');
let n = 0, ko = 0; const dits = {}, ok = (v, t) => { n++; if (!v) { ko++; const c = t.replace(/ \d /, ' '); if (!dits[c]) console.log('✗ ' + t); dits[c] = 1; } };
const srv = http.createServer((q, r) => { let f = path.join(R, decodeURIComponent(q.url.split('?')[0])); if (/\/$/.test(f)) f += 'index.html'; fs.readFile(f, (e, b) => { if (e) { r.writeHead(404); return r.end(); } r.writeHead(200, { 'content-type': { '.html': 'text/html', '.js': 'text/javascript', '.css': 'text/css', '.svg': 'image/svg+xml' }[path.extname(f)] || 'application/octet-stream' }); r.end(b); }); });
const chiffres = async (c, x) => { for (const d of String(x)) await c('[data-t="' + d + '"]'); };
// la question à écrire à la main (une par feuille) : ici, on préfère le clavier ; outils/a-la-main.js écrit pour de bon
const auClavier = async p => { if (await p.isVisible('.main .auclavier')) await p.click('.main .auclavier'); };
// un geste juste, par type de question
const JUSTE = {
  panier: async (c, q) => { for (let i = 0; i < q.bon; i++) await c(q.train ? '[data-k="+"]' : '.reserve [data-k="' + i + '"]'); await c('#ok'); },
  choix: (c, q) => c('.reponse [data-k="' + q.bon + '"]'), touche: (c, q) => c('.vue [data-k="' + q.bon + '"]'), nombre: async (c, q) => { await chiffres(c, q.bon); await c('#ok'); },
  ordre: async (c, q) => { for (const i of q.bon) await c('.reserve [data-k="' + i + '"]'); await c('#ok'); },
  construire: async (c, q) => { if (q.mille) { for (const j of [0, 1, 2, 3]) for (let i = 0; i < Math.floor(q.bon / [1000, 100, 10, 1][j]) % 10; i++) await c('[data-k="' + j + '+"]'); return c('#ok'); } const m = [Math.floor(q.bon / 100), Math.floor(q.bon / 10) % 10, q.bon % 10]; for (const j of [0, 1, 2]) for (let i = 0; i < m[j]; i++) await c('[data-k="' + 'cdu'[j] + '+"]'); await c('#ok'); },
  fraction: async (c, q) => { if (q.coupe) for (let i = 1; i < q.bon[1]; i++) await c('[data-k="d+"]'); for (let i = 0; i < q.bon[0]; i++) if (i % 2) await c('.reponse .part:not(.mise)'); else await c('[data-k="n+"]'); await c('#ok'); },
  cases: async (c, q) => { const b = q.lignes.flat().filter(x => x && typeof x === 'object'); for (let i = b.length - 1; i >= 0; i--) if (!b[i].r) { await c('.case[data-k="' + i + '"]'); await chiffres(c, b[i].b); } await c('#ok'); },
  rangees: async (c, q) => { for (const j of [0, 1]) for (let i = 1; i < q.bon[j]; i++) await c('[data-k="' + 'lc'[j] + '+"]'); await c('#ok'); },
  mesure: async (c, q) => { for (let i = 0; i < Math.abs(q.decale); i++) await c('[data-k="' + (q.decale > 0 ? '-' : '+') + '"]'); await chiffres(c, q.bon); await c('#ok'); },
  aiguilles: async (c, q) => { const m = x => x[0] % 12 * 60 + x[1]; let d = (m(q.bon) - m(q.depart || [12, 0]) + 720) % 720; for (; d >= 60; d -= 60) await c('[data-k="60"]'); for (; d > 0; d -= pas(q, d)) await c('[data-k="' + pas(q, d) + '"]'); await c('#ok'); },
  points: async (c, q) => { for (const i of q.sol) await c('.reponse [data-k="' + i + '"]'); await c('#ok'); }, tracer: async (c, q) => { for (const s of q.modele) for (const i of s) await c('.reponse [data-k="' + i + '"]'); await c('#ok'); },
  multi: async (c, q) => { for (const g of Object.keys(q.bon)) { let n = 0; for (let i = 0; i < q.options.length && n < q.bon[g]; i++) if (q.options[i].g === g) { await c('.faces [data-k="' + i + '"]'); n++; } } await c('#ok'); },
  robot: async (c, q) => { for (const o of q.sol) await c('.ordres [data-k="' + o + '"]'); await c('#ok'); }, barres: async (c, q) => { for (let i = 0; i < q.bon.length; i++) for (let j = 0; j < q.bon[i] / (q.pas || 1); j++) await c('[data-k="+' + i + '"]'); await c('#ok'); }, cubes: async (c, q) => { for (let i = 0; i < 9; i++) for (let j = 0; j < q.modele[i]; j++) await c('.sol [data-k="' + i + '"]'); await c('#ok'); },
  report: async (c, q) => { for (let i = 0; i < q.bon; i++) await c('[data-k="n+"]'); await c('#ok'); }, tri: async (c, q) => { for (const o of q.items) await c('.boites [data-k="' + o.b + '"]'); await c('#ok'); },
  jetons: async (c, q, p) => { for (const v of await p.evaluate(q => Exos.moins(q.bon, q.pieces), q)) await c('.caisse [data-k="+' + v + '"]'); await c('#ok'); },
  // les gestes du CE2 : allonger le segment, reporter chaque côté puis répondre, faire le tour, finir la figure
  segment: async (c, q) => { for (let i = 0; i < Math.floor(q.bon / 10); i++) await c('[data-k="10"]'); for (let i = 0; i < q.bon % 10; i++) await c('[data-k="1"]'); await c('#ok'); }, miroir: async (c, q) => { for (const s of q.modele) for (const i of s) await c('.reponse [data-k="' + i + '"]'); await c('#ok'); },
  compas: async (c, q) => { for (const f of [0, 1]) for (let i = 0; i < q.figures[f].length; i++) await c('.cible[data-k="' + f + '"]'); await c('.choix [data-k="' + q.bon + '"]'); }, tour: async (c, q) => { for (let i = 0; i < q.points.length; i++) await c('[data-k="+"]'); await chiffres(c, q.bon); await c('#ok'); },
  sauts: async (c, q) => { for (const v of q.sol) await c('[data-k="' + v + '"]'); await c('#ok'); }, partage: async (c, q) => { for (let i = 0; i < q.bon; i++) await c('[data-k="x+"]'); await c('#ok'); }
};
// les gestes du français (gestes-fr.js)
const pose = (c, q, p, bien) => (async () => {
  for (let garde = 0; garde < 20; garde++) {
    const e = await p.evaluate(() => ({ i: [...document.querySelectorAll('.places > :not(.muet)')].findIndex(x => x.classList.contains('place')), t: [...document.querySelectorAll('.reserve button')].map(b => [b.dataset.k, b.textContent]) })); if (e.i < 0) break;
    await c('.reserve [data-k="' + (e.t.find(t => (q.tuiles[+t[0].slice(1)] === q.bon[e.i]) === bien) || e.t[0])[0] + '"]');
  } await c('#ok');
})();
Object.assign(JUSTE, {
  tambour: async (c, q) => { for (let i = 0; i < q.bon; i++) await c('.tambour'); await c('#ok'); }, fondre: async (c, q) => { await c('.wagons'); await c('.choix [data-k="' + q.bon + '"]'); }, poser: (c, q, p) => pose(c, q, p, true),
  accorder: async (c, q) => { for (let i = 0; i < q.mots.length; i++) for (let j = q.depart[i]; j !== q.bon[i]; j = (j + 1) % q.mots[i].length) await c('.accords [data-k="' + i + '"]'); await c('#ok'); },
  relier: async (c, q) => { for (let i = 0; i < q.bon.length; i++) { await c('[data-k="' + (i % 2 ? 'g' + i : 'd' + q.bon[i]) + '"]'); await c('[data-k="' + (i % 2 ? 'd' + q.bon[i] : 'g' + i) + '"]'); } await c('#ok'); }, ranger: async (c, q) => { for (const o of q.items) await c('.boites [data-k="' + o.b + '"]'); await c('#ok'); },
  // le mot passe, se cache, puis on choisit ; le texte se lit, se cache, puis on répond
  eclair: async (c, q, p) => { await montrer(c, p, q); await c('.choix [data-k="' + q.bon + '"]'); }, lecture: async (c, q, p) => { ok(!await p.isVisible('.choix'), 'lecture : la question attend la fin de la lecture'); await c('[data-k="f"]'); ok(!await p.isVisible('.texte') && (await p.textContent('#dit')).replace(/\u00a0/g, ' ') === q.question, 'lecture : le texte se cache, la question est écrite'); await c('.choix [data-k="' + q.bon + '"]'); }
});
// les gestes du CE2 (gestes-fr-ce2.js) : ce qui est déjà posé juste après une erreur reste posé
const reste = (p, x) => p.locator(x).count();
Object.assign(JUSTE, {
  colorier: async (c, q) => { for (let j = 0; j < q.crayons.length; j++) { await c('[data-k="c' + j + '"]'); for (let i = 0; i < q.mots.length; i++) if (q.bon[i] === j) await c('[data-k="m' + i + '"]'); } await c('#ok'); },
  ecrire: async (c, q) => { for (const l of q.bons[0]) await c('.lettres28 [data-k="' + l + '"]'); await c('#ok'); },
  glisser: async (c, q, p) => { const b = q.bons[q.bons.length - 1]; for (let j = 0; j < b.length; j++) if (b[j]) { await c('[data-k="p' + j + '"]'); const k = await p.evaluate(t => [...document.querySelectorAll('.etiquettes button')].find(x => x.textContent === t).dataset.k, b[j]); await c('[data-k="' + k + '"]'); } await c('#ok'); },
  transformer: async (c, q, p) => { for (const i of q.bon) await c('.machine [data-k="' + i + '"]'); await c('#ok'); ok((await p.locator('.machine').innerText()).includes(q.mots[q.bon[0]][1].replace(/ ([?!])/, '\u00a0$1')), 'transformer : la phrase se transforme'); },
  faire: async (c, q) => { for (let i = 0; i < q.bon.length; i++) if (q.bon[i] >= 0) { await c('[data-k="o' + i + '"]'); await c('[data-k="p' + q.bon[i] + '"]'); } await c('#ok'); }
});
// les gestes du CM1 (gestes-cm1.js) : on construit la réponse comme l'enfant, bouton par bouton
const REP = async (c, sel, n) => { for (let i = 0; i < n; i++) await c(sel); };
const virg = async (c, cent) => { const e = Math.floor(cent / 100), d = cent % 100; await chiffres(c, e); if (d) { await c('[data-t="v"]'); await chiffres(c, d % 10 ? String(d).padStart(2, '0') : d / 10); } };
// la même chose en millièmes, pour le CM2
const mille = async (c, n) => { const d = String(n % 1000 + 1000).slice(1).replace(/0+$/, ''); await chiffres(c, Math.floor(n / 1000)); if (d) { await c('[data-t="v"]'); await chiffres(c, d); } };
// l'opération, colonne par colonne, de droite à gauche ; à la soustraction on casse une unité à gauche quand il n'y en a pas assez
const poser = async (c, q, p, faux) => {
  if (q.aligner && await p.locator('.aligner').count()) { { } for (let i = 0; i < 9; i++) { const x = await p.evaluate(() => { const v = [...document.querySelectorAll('.glissant')].map(l => { const t = [...l.children].map(i => i.textContent), v = t.indexOf(','); return v >= 0 ? v : t.reduce((s, y, j) => /\d/.test(y) ? j + 1 : s, 0); }); return v[0] - v[1]; }); if (!x) break; if (faux) { await c('#ok'); return; } await c('.reponse [data-k="' + (x > 0 ? 1 : -1) + '"]'); } await c('#ok'); await p.waitForSelector('.colonnes'); }
  const N = await p.locator('.total .case').count(), v = await p.locator('.posee .total td.virg').textContent().catch(() => ''), dec = v === ',' ? await p.evaluate(() => { const t = [...document.querySelectorAll('.posee .total td')].slice(1); return t.length - 1 - t.findIndex(x => x.classList.contains('virg')); }) : 0, lu = t => Math.round(+t.replace(',', '.') * 1000), res = String(Math.round((q.op === '−' ? lu(q.nombres[0]) - lu(q.nombres[1]) : q.nombres.reduce((s, t) => s + lu(t), 0)) / 10 ** (3 - dec))).padStart(dec + 1, '0');
  if (q.op === '−' && !faux) for (let i = N - 1; i > 0; i--) { const voir = () => p.evaluate(i => [...document.querySelectorAll('.posee tr')].slice(1, 3).map(l => +[...l.children].slice(1).filter(x => !x.classList.contains('virg'))[i].textContent || 0), i); let [h, b] = await voir(); if (h < b) { let j = i - 1; while (!await p.locator('[data-k="c' + j + '"]').count()) j--; for (; j < i; j++) await c('[data-k="c' + j + '"]'); [h, b] = await voir(); ok(h >= b && h < 20, 'colonnes : l’échange donne assez, ' + h + ' et ' + b); } }
  if (faux) { await c('.case[data-k="' + (N - 1) + '"]'); await c('[data-t="' + (+res.slice(-1) + 1) % 10 + '"]'); } else { await c('.case[data-k="' + (N - 1) + '"]'); for (const x of res.split('').reverse()) await c('[data-t="' + x + '"]'); } await c('#ok');
};
Object.assign(JUSTE, {
  virgule: async (c, q) => { await virg(c, q.bon); await c('#ok'); }, colonnes: (c, q, p) => poser(c, q, p),
  placer: async (c, q) => { const n = q.bon - (q.depart || 0), s = n < 0 ? -1 : 1, g = q.n > 12 ? Math.floor(Math.abs(n) / q.grand) : 0; await REP(c, '.reponse [data-k="' + s * q.grand + '"]', g); await REP(c, '.reponse [data-k="' + s + '"]', Math.abs(n) - g * q.grand); await c('#ok'); },
  coulisse: async (c, q) => { await REP(c, '.reponse [data-k="' + (q.bon > q.depart ? 1 : -1) + '"]', Math.abs(q.bon - q.depart)); await c('#ok'); },
  rubans: async (c, q) => { if (q.coupe) await REP(c, '[data-k="d+"]', q.bon[1] - 1); for (let i = 0; i < q.bon[0]; i++) if (i % 3) await c('.reponse .part:not(.mise)'); else await c('[data-k="n+"]'); await c('#ok'); },
  carre: async (c, q) => { await REP(c, '[data-k="d+"]', Math.floor(q.bon / 10)); await REP(c, '[data-k="c+"]', q.bon % 10); await c('#ok'); },
  potence: async (c, q, p) => { for (const x of String(q.bon[0])) { await c('[data-t="' + x + '"]'); await c('#ok'); } }, paver: async (c, q) => { for (const i of q.sol) await c('.reponse [data-k="' + i + '"]'); await c('#ok'); },
  ouvrir: async (c, q) => { await REP(c, '.reponse [data-k="' + (q.bon > q.depart ? '+' : '-') + '"]', Math.abs(q.bon - q.depart) / 15); await c('#ok'); },
  mesurer: async (c, q) => { await REP(c, '.reponse [data-k="' + (q.decale > 0 ? '-' : '+') + '"]', Math.abs(q.decale)); await virg(c, q.bon * 10); await c('#ok'); },
  pliage: async (c, q, p) => { if (!q.places) await c('.choix [data-k="' + q.bon + '"]'); else { const b = q.bons[q.bons.length - 1]; await c('.reponse [data-k="' + (b[1] * q.l + b[0]) + '"]'); await c('#ok'); } await p.waitForSelector('.scene3.plie'); const v = await p.evaluate(async () => { document.querySelectorAll('.monde3, .face3').forEach(e => { e.style.transition = 'none'; }); const B = new DOMMatrix(), c = parseFloat(getComputedStyle(document.querySelector('.face3')).width), P = []; (function va(e, M) { const s = getComputedStyle(e), o = s.transformOrigin.split(' ').map(parseFloat), T = M.multiply(new DOMMatrix().translate(e.classList.contains('est') ? c : e.classList.contains('ouest') ? -c : 0, e.classList.contains('sud') ? c : e.classList.contains('nord') ? -c : 0)).translate(o[0], o[1]).multiply(new DOMMatrix(s.transform === 'none' ? '' : s.transform)).translate(-o[0], -o[1]), q = T.transformPoint(new DOMPoint(c / 2, c / 2, 0)); P.push([q.x, q.y, q.z].map(x => Math.round(x / c * 2)).join()); [...e.children].filter(x => x.classList.contains('face3')).forEach(x => va(x, T)); })(document.querySelector('.face3.base'), B); return new Set(P).size + '/' + P.length; }); ok(v === (q.places || q.bon === 0 ? '6/6' : v) && (q.places || q.bon === 0 || v !== '6/6'), 'pliage : à l’écran, ' + v + ' faces à des places différentes'); },
  schema: async (c, q, p) => { for (let i = 0; i < q.bons.length; i++) { await c('[data-k="s' + i + '"]'); await c('.reserve [data-k="e' + q.etiquettes.indexOf(q.bons[i]) + '"]'); } await c('#ok'); await p.waitForSelector('.calcul .touches'); await chiffres(c, q.bon); await c('#ok'); },
  temps: async (c, q, p) => { let d = q.fin - q.debut; for (const s of [60, 10, 5, 1]) for (; d >= s; d -= s) await c('[data-k="' + s + '"]'); await p.waitForSelector('.suite5'); await JUSTE.cases(c, { lignes: [[{ b: Math.floor((q.fin - q.debut) / 60) }, { b: (q.fin - q.debut) % 60 }]] }); },
  boucle: async (c, q) => { if (q.libre) for (const o of q.corps) await c('.ordres [data-k="' + o + '"]'); if (!q.foisFixe) await REP(c, '[data-k="n+"]', q.fois - 1); await c('#ok'); },
  pivoter: async (c, q) => { const d = ((q.droite + (q.sorte === 'perp' ? 90 : 0) - q.depart) % 180 + 180) % 180; await REP(c, '.reponse [data-k="' + (d < 90 ? 5 : -5) + '"]', (d < 90 ? d : 180 - d) / 5); await c('#ok'); },
  reflet: (c, q) => JUSTE.miroir(c, q), sac: async (c, q) => { await REP(c, '[data-k="0+"]', q.sol[0]); await REP(c, '[data-k="1+"]', q.sol[1]); await c('[data-k="t"]'); await c('#ok'); }
});
// les gestes du CM2 (gestes-cm2.js) : souvent deux temps, on fait dans le dessin puis on écrit le nombre trouvé
const ecrit2 = async (c, q, p, n) => { await p.waitForSelector('.ecrit2 .touches'); ok(await p.locator('#ok').count() === 1, q.type + ' : un seul bouton pour valider'); await mille(c, n); await c('#ok'); };
const divisions = async (c, q, p) => { for (let i = 0; i < 9 && !await p.locator('#continuer').count(); i++) { const m = /Dans (\d+), combien de fois (\d+)/.exec(await p.textContent('.etape')); if (!m) break; const vir = await p.locator('.potence .dividende').evaluate(e => { const t = [...e.children].map(x => [x.textContent, x.classList.contains('pris') && !/,/.test(x.textContent)]), v = t.findIndex(x => x[0] === ','); return (v < 0 ? t.length : v) === t.filter((x, j) => x[1]).length || v >= 0 && t.filter(x => x[1]).length === v; }); await c('[data-t="' + Math.floor(m[1] / m[2]) + '"]'); const fin = (await p.textContent('#ok')) === 'Vérifier'; if (vir && !fin && !/,/.test(await p.textContent('.quotient'))) await c('[data-t="v"]'); await c('#ok'); if (fin) break; } };
Object.assign(JUSTE, {
  decimal: async (c, q) => { await mille(c, q.bon); await c('#ok'); }, divise: divisions,
  zoom: async (c, q, p) => { let b = q.base, s = q.pas; for (; s > q.fin; s /= 10) { const j = Math.floor((q.bon - b) / s); await REP(c, '.cote [data-k="1"]', j); b += j * s; ok(await p.textContent('#ok') === 'Zoomer', 'zoom : on zoome encore'); await c('#ok'); } await REP(c, '.cote [data-k="1"]', Math.round((q.bon - b) / s)); await c('#ok'); },
  produit: async (c, q, p) => { const dec = t => (t.split(',')[1] || '').length, A = +q.a.replace(',', ''), B = q.b.replace(',', ''), D = dec(q.a) + dec(q.b), L = [...B].reverse().map((x, j) => A * x * 10 ** j); if (L.length > 1) L.push(A * B); for (const x of L) { await chiffres(c, x); await c('.touches #ok'); } if (D) { await p.waitForSelector('.cote [data-k="1"]'); await REP(c, '.cote [data-k="1"]', D); await c('#ok'); } },
  pourcent: async (c, q, p) => { await REP(c, '[data-k="10"]', Math.floor(q.pct / 10)); await REP(c, '[data-k="5"]', q.pct % 10 / 5); await c('#ok'); await ecrit2(c, q, p, q.bon); },
  table: async (c, q, p) => { for (const o of q.sol) await c('.ordres [data-k="' + o + '"]'); await ecrit2(c, q, p, q.bon); },
  remplir: async (c, q, p) => { await c('.ordres button:nth-child(1)'); await c('[data-k="x"]'); await REP(c, '.ordres button:nth-child(3)', q.H - 1); await REP(c, '.ordres button:nth-child(2)', q.P - 1); await REP(c, '.ordres button:nth-child(1)', q.L); await ecrit2(c, q, p, q.bon); },
  batir: async (c, q) => { for (const j of q.H ? [0, 1] : [0, 1, 2]) await REP(c, '[data-k="' + j + '+"]', q.sol[j] - 1); await c('#ok'); },
  rapporteur: async (c, q) => { const d = q.tourne - q.depart; await REP(c, '.outils [data-k="' + (d > 0 ? 5 : -5) + '"]', Math.abs(d) / 5); await chiffres(c, q.bon); await c('#ok'); },
  tracerangle: async (c, q) => { const d = q.bon - q.depart, s = d > 0 ? '' : '-'; await REP(c, '[data-k="' + s + '30"]', Math.floor(Math.abs(d) / 30)); await REP(c, '[data-k="' + s + '5"]', Math.abs(d) % 30 / 5); await c('#ok'); },
  arcs: async (c, q) => { await REP(c, '[data-k="0+"]', q.b - 1); await REP(c, '[data-k="1+"]', q.a - 1); await c('#ok'); }, hauteur: async (c, q) => { const d = q.sommet[0] - q.depart; await REP(c, '.reponse [data-k="' + (d > 0 ? 10 : -10) + '"]', Math.abs(d) / 10); await c('#ok'); },
  chantier: async (c, q) => { for (const e of q.etapes) { await c('.genre [data-k="' + e[0] + '"]'); await c('.tout [data-k="' + e[1] + '"]'); await c('.tout [data-k="' + e[2] + '"]'); } await c('#ok'); },
  arbre: async (c, q) => { let t = [[]]; q.listes.forEach(l => { t = t.flatMap(x => l.map((y, i) => [...x, i])); }); for (const x of t) for (let j = 0; j < x.length; j++) await c('[data-k="' + j + '-' + x[j] + '"]'); await c('#ok'); },
  niveler: async (c, q) => { const h = q.piles.slice(); for (;;) { const i = h.findIndex(x => x > q.bon), j = h.findIndex(x => x < q.bon); if (i < 0) break; await c('.niveaux [data-k="' + i + '"]'); await c('.niveaux [data-k="' + j + '"]'); h[i]--; h[j]++; } await c('#ok'); },
  courbe: async (c, q) => { for (let i = 0; i < q.valeurs.length; i++) { if (i) await c('.cote [data-k="d"]'); await REP(c, '.cote [data-k="+"]', q.valeurs[i] / q.pas); } await c('#ok'); },
  condition: async (c, q) => { for (const i of [0, 1]) if (q.sol[i]) await c('.cote [data-k="' + i + q.sol[i] + '"]'); await c('#ok'); }, arpenter: async (c, q, p) => { await REP(c, '.cote [data-k="1"]', q.n); await c('#ok'); await ecrit2(c, q, p, q.bon); },
  partager2: async (c, q, p) => { await REP(c, '[data-k="d+"]', q.d - 1); await REP(c, '[data-k="n+"]', q.n); await c('#ok'); await ecrit2(c, q, p, q.bon); }, roue: async (c, q, p) => { await REP(c, '.cote [data-k="1"]', 8); await c('#ok'); await ecrit2(c, q, p, q.bon); }
});
// les gestes des sciences et de l'histoire-géographie (gestes-sci.js). La prévision n'est jamais jugée : on la fait exprès fausse une fois sur deux, sans rien perdre
const prevu = async (c, q, p) => { if (!await p.isVisible('.idees')) return; await c('[data-k="i' + q.dit.length % q.idees.length + '"]'); await p.waitForSelector('.conclure .choix'); ok((await p.textContent('.constate')).includes(q.resultat) && await p.locator('.paillasse.vu').count() === 1 && await p.evaluate(() => Cahier.etat().essais) === 0, 'prévoir : on voit le résultat, et la prévision ne compte pas'); };
const regle = async (c, q, v, d) => { let r = v - d; for (const g of [q.grand, q.pas]) if (g) for (; Math.abs(r) >= g; r -= Math.sign(r) * g) await c('.reglage [data-k="' + Math.sign(r) * g + '"]'); };
Object.assign(JUSTE, {
  prevoir: async (c, q, p) => { await prevu(c, q, p); await c('.conclure [data-k="' + q.bon + '"]'); },
  varier: async (c, q) => { for (let i = 0; i < q.facteurs.length; i++) if ((q.depart[i] !== q.temoin[i]) !== (i === q.teste)) await c('[data-k="' + i + '"]'); await c('#ok'); },
  legender: async (c, q) => { for (const j of q.bon) await c('.rond[data-k="' + j + '"]'); await c('#ok'); }, frise: async (c, q) => { for (const o of q.items) await c('.frise [data-k="' + o.b + '"]'); await c('#ok'); },
  regler: async (c, q) => { await regle(c, q, q.bons[0], q.depart); await c('#ok'); }, brancher: async (c, q, p) => { for (const f of q.sol) for (const i of f) await c('.borne[data-k="' + i + '"]'); await c('#ok'); ok(await p.locator('.marche .fil').count() === q.sol.length, 'brancher : le courant passe'); }
});
const montrer = async (c, p, q) => { ok(!await p.isVisible('.choix') && !await p.textContent('.ciel'), 'éclair : rien à lire avant de toucher'); await c('.volet'); await p.waitForSelector('.reponse:not(.avant)'); ok(!await p.textContent('.ciel'), 'éclair : le mot se cache'); };
const pas = (q, d) => { const p = q.minutes || 15; return p === 1 && d >= 5 ? 5 : p; };
// un geste faux
// le français du CM1
Object.assign(JUSTE, {
  reduire: async (c, q, p) => { for (const i of q.bon) await c('.accordeon [data-k="' + i + '"]'); ok((await p.locator('.courte').innerText()).length > 5, 'réduire : la phrase courte se lit'); await c('#ok'); },
  labo: async (c, q, p) => { for (const e of ['enlever', 'deplacer', 'remplacer']) { await c('[data-k="' + e + '"]'); ok((await p.locator('.essaye').innerText()).replace(/\u00a0/g, ' ').includes(q.essais[e].replace(/\u00a0/g, ' ')), 'labo : l’essai se lit'); } await c('[data-k="f' + q.bon + '"]'); await c('#ok'); },
  machine: async (c, q, p) => { await c('[data-k="p' + q.bon[0] + '"]'); await c('[data-k="t' + q.bon[1] + '"]'); const l = await p.locator('.cadran').innerText(), f = q.formes[q.temps[q.bon[1]]][q.bon[0]]; ok(l.includes(f) === !!q.voit, 'machine : le verbe ' + (q.voit ? 'se montre' : 'reste caché') + ' : ' + l); await c('#ok'); },
  recette: async (c, q) => { for (let i = 0; i < q.bon.length; i++) await c('[data-k="' + i + '_' + q.bon[i] + '"]'); await c('#ok'); }
});
const FAUX = {
  panier: async (c, q, i) => { if (i) return c('#ok'); await c(q.train ? '[data-k="+"]' : '.reserve [data-k="0"]'); if (q.bon === 1) await c(q.train ? '[data-k="+"]' : '.reserve [data-k="1"]'); await c('#ok'); },
  choix: (c, q, i) => c('.choix [data-k]:not([data-k="' + q.bon + '"]):not([disabled])'), touche: (c, q, i, p) => p.locator('.vue .cible:not([data-k="' + q.bon + '"])').last().click({ timeout: 1500 }), nombre: async (c, q) => { await chiffres(c, q.bon + 1); await c('#ok'); },
  ordre: async (c, q, i, p) => { for (;;) { const x = p.locator('.reserve [data-k]'); if (!await x.count()) break; const l = await x.evaluateAll(e => e.map(b => +b.dataset.k)), pose = await p.locator('.places [data-k]').count(); await c('.reserve [data-k="' + (l.find(z => z !== q.bon[pose]) ?? l[0]) + '"]'); } await c('#ok'); },
  segment: async c => { await c('[data-k="1"]'); await c('#ok'); }, miroir: async c => { await c('.reponse [data-k="0"]'); await c('.reponse [data-k="6"]'); await c('#ok'); }, compas: async (c, q, i) => { if (!i) for (const f of [0, 1]) for (let j = 0; j < q.figures[f].length; j++) await c('.cible[data-k="' + f + '"]'); await c('.choix [data-k]:not([data-k="' + q.bon + '"]):not([disabled])'); }, tour: async (c, q) => { await chiffres(c, q.bon + 1); await c('#ok'); },
  construire: async (c, q) => { await c(q.mille ? '[data-k="3+"]' : '[data-k="u+"]'); await c('#ok'); }, fraction: async (c, q) => { if (q.coupe) await c('[data-k="d+"]'); await c('#ok').catch(() => { }); },
  cases: async (c, q) => { const b = q.lignes.flat().filter(x => x && typeof x === 'object'); for (let i = 0; i < b.length; i++) if (!b[i].r) { await c('.case[data-k="' + i + '"]'); await c('[data-t="e"]'); await c('[data-t="' + (+String(b[i].b)[0] + 1) % 10 + '"]'); } await c('#ok'); },
  points: async (c, q, e, p) => { const s = await p.evaluate(() => { const q = Cahier.question(), P = [...Array(q.l * q.h).keys()].filter(i => !q.sol.includes(i)); for (let d = 0; d + q.n <= P.length; d++) { const s = P.slice(d, d + q.n); if (!q.juste || !q.juste(s)) return s; } }); /* plusieurs points peuvent être justes : on en prend de vraiment faux */ for (const i of s) await c('.reponse [data-k="' + i + '"]'); await c('#ok'); }, tracer: async c => { await c('.reponse [data-k="0"]'); await c('.reponse [data-k="1"]'); await c('#ok'); }, multi: async (c, q, i) => { await c('.faces [data-k="' + i + '"]'); await c('#ok'); },
  robot: async c => { await c('.ordres [data-k="g"]'); await c('#ok'); }, barres: async c => { await c('[data-k="+0"]'); await c('#ok'); }, cubes: async c => { await c('.sol [data-k="0"]'); await c('#ok'); },
  mesure: async (c, q) => { await chiffres(c, q.bon + 1); await c('#ok'); }, aiguilles: async (c, q, i) => { const m = x => x[0] % 12 * 60 + x[1]; if (i) return c('#ok'); await c('[data-k="60"]'); if ((m(q.bon) - m(q.depart || [12, 0]) + 720) % 720 === 60) await c('[data-k="60"]'); await c('#ok'); }, report: async c => { await c('[data-k="n+"]'); await c('#ok'); }, jetons: async (c, q, i) => { const v = q.pieces.find(x => x !== q.bon), w = q.pieces.find(x => v + x !== q.bon); /* les pièces restent posées : la deuxième ne doit pas compléter la somme juste */ await c('.caisse [data-k="+' + (i ? w : v) + '"]'); await c('#ok'); },
  tri: async (c, q, i, p) => { for (;;) { const t = await p.textContent('.etiquette'), o = q.items.find(x => x.t === t); if (!o) break; await c('.boites [data-k="' + (o.b + 1) % q.boites.length + '"]'); } await c('#ok'); },
  rangees: async c => { await c('#ok'); }, partage: async c => { await c('#ok'); }, sauts: async (c, q) => { await c('[data-k="' + q.boutons[0] + '"]'); await c('[data-k="' + q.boutons[0] + '"]'); await c('#ok'); }
};
Object.assign(FAUX, {
  tambour: async (c, q) => { for (let i = 0; i <= q.bon; i++) await c('.tambour'); await c('#ok'); }, fondre: (c, q) => c('.choix [data-k]:not([data-k="' + q.bon + '"]):not([disabled])'), poser: (c, q, i, p) => pose(c, q, p, false), accorder: c => c('#ok'),
  relier: async (c, q) => { for (let i = 0; i < q.bon.length; i++) { await c('[data-k="g' + i + '"]'); await c('[data-k="d' + (q.bon[i] + 1) % q.bon.length + '"]'); } await c('#ok'); }, ranger: async (c, q) => { for (const o of q.items) await c('.boites [data-k="' + (o.b + 1) % q.boites.length + '"]'); await c('#ok'); },
  eclair: async (c, q, i, p) => { if (!i) await montrer(c, p, q); else { await c('.volet'); await p.waitForFunction(() => !document.querySelector('.volet').disabled); } await FAUX.choix(c, q); }, lecture: async (c, q, i) => { if (i) { await c('[data-k="r"]'); } await c('[data-k="f"]'); await FAUX.choix(c, q); }
});
Object.assign(FAUX, {
  colorier: async (c, q, i) => { await c('[data-k="c0"]'); await c('[data-k="m' + q.bon.findIndex(b => b !== 0) + '"]'); await c('#ok'); },
  ecrire: async (c, q) => { await c('.lettres28 [data-k="' + (q.bons[0][0] === 'z' ? 'e' : 'z') + '"]').catch(() => c('.lettres28 button')); await c('#ok'); },
  // on remplit les places en évitant toutes les réponses acceptées
  glisser: async (c, q, i, p) => { for (let j = 0; j < q.bons[0].length; j++) if (await reste(p, '.creux[data-k="p' + j + '"]')) { const t = await p.locator('.etiquettes button').evaluateAll(e => e.map(b => [b.dataset.k, b.textContent])), f = t.find(x => !q.bons.some(b => b[j] === x[1])) || t[t.length - 1]; await c('[data-k="p' + j + '"]'); await c('[data-k="' + f[0] + '"]'); } await c('#ok'); },
  // quand tous les mots changent, on n'en donne qu'un ; à la deuxième fois, il est resté choisi
  transformer: async (c, q, i, p) => { const f = q.mots.findIndex((m, i) => i !== q.levier && !q.bon.includes(i)), x = '.machine [data-k="' + (f < 0 ? q.bon[0] : f) + '"]'; if (await p.getAttribute(x, 'aria-pressed') !== 'true') await c(x); await c('#ok'); },
  faire: async (c, q, i, p) => { const o = q.bon.findIndex((b, j) => b >= 0); if (await reste(p, '[data-k="o' + o + '"]')) { await c('[data-k="o' + o + '"]'); await c('[data-k="p' + q.places.findIndex((x, j) => !q.bon.includes(j)) + '"]'); } await c('#ok'); }
});
Object.assign(FAUX, {
  virgule: async (c, q) => { await virg(c, q.bon + 10); await c('#ok'); }, colonnes: (c, q, i, p) => poser(c, q, p, true), placer: async (c, q, i) => { if (!i) { const v = (q.depart || 0) + 1 === q.bon; await REP(c, '.reponse [data-k="1"]', v ? 2 : 1); } await c('#ok'); }, coulisse: c => c('#ok'),
  rubans: async (c, q, i) => { if (!i) { await c('[data-k="n+"]'); if (q.bon[0] === 1 || q.coupe) await c('[data-k="d+"]').catch(() => c('[data-k="n+"]')); } await c('#ok'); }, carre: async (c, q, i) => { if (!i) await REP(c, '[data-k="c+"]', q.bon === 1 ? 2 : 1); await c('#ok'); },
  potence: async (c, q) => { await c('[data-t="' + (String(q.bon[0])[0] === '9' ? 8 : +String(q.bon[0])[0] + 1) + '"]'); await c('#ok'); }, paver: async (c, q, i) => { if (!i) { await c('.reponse [data-k="0"]'); if (q.aire === 1) await c('.reponse [data-k="1"]'); } await c('#ok'); },
  ouvrir: async (c, q) => c('#ok'), mesurer: async (c, q) => { await virg(c, q.bon * 10 + 10); await c('#ok'); }, pliage: async (c, q, i, p) => { if (!q.places) return c('.choix [data-k="' + (1 - q.bon) + '"]'); if (i) await p.waitForSelector('.place3', { timeout: 6000 }); const f = q.places.find(x => !q.bons.some(b => b.join() === x.join())); await c('.reponse [data-k="' + (f[1] * q.l + f[0]) + '"]'); await c('#ok'); },
  schema: async (c, q, i, p) => { for (let g = 0; g < 9 && await reste(p, '.barre5 .ici'); g++) { const ici = await p.evaluate(() => +document.querySelector('.barre5 .ici').dataset.k.slice(1)), l = await p.locator('.reserve button').evaluateAll(b => b.map(x => [x.dataset.k, +x.dataset.k.slice(1)])), f = l.find(x => q.etiquettes[x[1]] !== q.bons[ici]) || l[0]; await c('.reserve [data-k="' + f[0] + '"]'); } await c('#ok'); if (i) { await p.waitForSelector('.calcul .touches').catch(() => { }); } },
  temps: async (c, q, i, p) => { if (!i) { let d = q.fin - q.debut; for (const s of [60, 10, 5, 1]) for (; d >= s; d -= s) await c('[data-k="' + s + '"]'); await p.waitForSelector('.suite5'); } await FAUX.cases(c, { lignes: [[{ b: Math.floor((q.fin - q.debut) / 60) }, { b: (q.fin - q.debut) % 60 }]] }); },
  boucle: async (c, q, i) => { if (q.libre && !i) await c('.ordres [data-k="g"]'); await c('#ok'); }, pivoter: c => c('#ok'), reflet: async c => { await c('.reponse [data-k="0"]'); await c('.reponse [data-k="' + 1 + '"]'); await c('#ok'); },
  sac: async (c, q, i) => { if (!i) { const r = q.veut; await c(r[0] === 'impossible' || r[0] === 'moins' ? '[data-k="0+"]' : '[data-k="1+"]'); } await c('#ok'); }
});
Object.assign(FAUX, {
  prevoir: async (c, q, i, p) => { await prevu(c, q, p); await c('.conclure [data-k]:not([data-k="' + q.bon + '"]):not([disabled])'); }, varier: async (c, q, i) => { if (!i && q.depart.join() === q.temoin.join()) await c('[data-k="' + (q.teste + 1) % 3 + '"]'); await c('#ok'); },
  // tout décaler d'une place ; à la deuxième fois, ce qui était juste est resté posé
  legender: async (c, q, i, p) => { for (let j = 0; j < 9 && await reste(p, '.legende .ici'); j++) { const libres = await p.locator('.rond:not(.mis)').evaluateAll(e => e.map(x => +x.dataset.k)), m = q.mots.indexOf(await p.textContent('.legende .ici')); await c('.rond[data-k="' + (libres.find(x => x !== q.bon[m]) ?? libres[0]) + '"]'); } await c('#ok'); },
  frise: async (c, q, i, p) => { for (let j = 0; j < 9; j++) { const t = await p.locator('.etiquette b').textContent().catch(() => ''), o = q.items.find(x => x.t === t); if (!o) break; await c('.frise [data-k="' + (o.b + 1) % q.zones.length + '"]'); if (await p.isEnabled('#ok')) break; } await c('#ok'); },
  regler: c => c('#ok'), brancher: async (c, q, i) => { if (!i) { await c('.borne[data-k="0"]'); await c('.borne[data-k="1"]'); await c('.borne[data-k="2"]'); await c('.borne[data-k="3"]'); } await c('#ok'); }
});
Object.assign(FAUX, {
  decimal: async (c, q) => { await mille(c, q.bon + 1000); await c('#ok'); }, zoom: async (c, q, i, p) => { for (let j = 0; j < 4 && await p.textContent('#ok') === 'Zoomer'; j++) await c('#ok'); await c('#ok'); },
  divise: async (c, q, i, p) => { const m = /Dans (\d+), combien de fois (\d+)/.exec(await p.textContent('.etape')) || [0, 0, 1], b = Math.floor(m[1] / m[2]); await c('[data-t="' + (b === 9 ? 8 : b + 1) + '"]'); await c('#ok'); }, produit: async (c, q) => { await chiffres(c, 7); await c('#ok'); },
  // la première erreur dans le dessin, la deuxième aussi : on ne valide rien de juste
  table: async (c, q, i, p) => { if (!i) for (const o of q.sol) await c('.ordres [data-k="' + o + '"]'); await ecrit2(c, q, p, q.bon + 1000); }, remplir: async (c, q, i, p) => { if (!i) await REP(c, '.ordres button:nth-child(3)', q.H); await ecrit2(c, q, p, (q.L + q.P + q.H) * 1000 === q.bon ? 1000 : (q.L + q.P + q.H) * 1000); },
  rapporteur: async (c, q) => { await chiffres(c, 180 - q.bon); await c('#ok'); }, chantier: async (c, q, i, p) => { if (!i) { const a = q.etapes[0]; await c('.genre [data-k="' + (a[0] === 's' ? 'c' : 's') + '"]'); await c('.tout [data-k="' + a[1] + '"]'); await c('.tout [data-k="' + a[2] + '"]'); } await c('#ok'); },
  arbre: async (c, q, i) => { if (!i) for (let j = 0; j < q.listes.length; j++) await c('[data-k="' + j + '-0"]'); await c('#ok'); }, condition: async (c, q, i, p) => { if (!i) for (const j of [0, 1]) if (q.sol[j]) await c('.cote [data-k="' + j + (q.sol[j] === 'g' ? 'd' : 'g') + '"]'); await p.waitForFunction(() => !document.querySelector('#ok').disabled); await c('#ok'); await p.waitForFunction(i => Cahier.etat().essais > i, i); }
});
Object.assign(FAUX, {
  reduire: async (c, q, i, p) => { if (i) for (const k of await p.locator('.accordeon .parti2').evaluateAll(e => e.map(b => b.dataset.k))) await c('.accordeon [data-k="' + k + '"]'); await c('.accordeon [data-k="' + q.groupes.findIndex((x, j) => !q.bon.includes(j)) + '"]'); await c('#ok'); },
  labo: async (c, q, i) => { await c('[data-k="enlever"]'); await c('[data-k="f' + q.options.map((x, j) => j).filter(j => j !== q.bon)[i] + '"]'); await c('#ok'); },
  machine: async (c, q, i) => { await c('[data-k="p' + (q.bon[0] + 1 + i) % 6 + '"]'); await c('[data-k="t' + q.bon[1] + '"]'); await c('#ok'); },
  recette: async (c, q, i) => { for (let j = 0; j < 3; j++) await c('[data-k="' + j + '_' + (j === i ? q.lieux[j].findIndex(x => !x.a) : q.bon[j]) + '"]'); await c('#ok'); }
});
for (const g of ['pourcent', 'batir', 'tracerangle', 'arcs', 'hauteur', 'niveler', 'courbe', 'arpenter', 'partager2', 'roue']) FAUX[g] = c => c('#ok');
async function ouvrir(nav, l, h, base) { const t = l + 'x' + h + ' ', p = await nav.newPage({ viewport: { width: l, height: h }, hasTouch: true }); p.setDefaultTimeout(8000); p.on('pageerror', e => ok(false, t + e.message)); await p.goto(base + 'jeu-programme/?presse'); if (FR) await p.click('[data-matiere="' + MAT + '"]'); await p.click('[data-classe="' + CE + '"]'); return p; }
async function lignes(nav, l, h, base, L) {
  const p = await ouvrir(nav, l, h, base), t = l + 'x' + h + ' ', c = s => p.locator(s).first().click();
  const mesure = async x => { const T = x.t || t; const m = await p.evaluate(neuf => { const petits = !neuf ? [] : [...document.querySelectorAll('#jeu button, #scene:not(.finie) .cible .fond')].map(b => [b, b.getBoundingClientRect()]).filter(([b, r]) => r.width && Math.min(r.width, r.height) < 43.5).map(([b, r]) => (b.getAttribute('aria-label') || b.textContent || b.parentNode.dataset.k) + ' ' + Math.round(r.width) + 'x' + Math.round(r.height)); return { large: document.documentElement.scrollWidth <= innerWidth + 1 && [...document.querySelectorAll('.t-ranger .boites b')].every(b => b.scrollWidth <= b.clientWidth + 1 && b.parentNode.scrollWidth <= b.parentNode.clientWidth + 1), petits: petits.slice(0, 3), haut: document.documentElement.scrollHeight - innerHeight, pareil: (() => { const v = document.querySelector('.t-rubans .vue svg'), m = document.querySelector('.t-rubans .tout svg'); if (!v || !m) return true; const A = v.getBoundingClientRect(), B = m.getBoundingClientRect(); return Math.abs(A.width - B.width) < 2 && Math.abs(A.left - B.left) < 2 && B.top >= A.bottom - 1; })() }; }, L.find(y => y.id === x.id).neuf); ok(m.large, T + x.id + ' ' + x.k + ' déborde en largeur'); ok(m.pareil, T + x.id + ' ' + x.k + ' : les deux bandes n’ont pas la même longueur'); ok(!m.petits.length, T + x.id + ' ' + x.k + ' cible trop petite : ' + m.petits); if (x.debut) ok(!L.find(y => y.id === x.id).neuf || m.haut < 60, T + x.id + ' ' + x.k + ' : il faut faire défiler de ' + m.haut + ' px'); };
  for (const { id, cle } of L) try {
    await p.evaluate(x => Cahier.commencer(x), cle);
    for (let k = 0; k < 5; k++) {
      await p.waitForFunction(k => Cahier.etat().pret && Cahier.etat().k === k, k); const q = await p.evaluate(() => JSON.parse(JSON.stringify(Cahier.question()))), o = t + id + ' ' + k; await mesure({ id, k, debut: true }); for (const [l2, h2] of opt('aussi') ? AUSSI(l, h) : []) { await p.setViewportSize({ width: l2, height: h2 }); await mesure({ id, k, debut: true, t: l2 + 'x' + h2 + ' (retaillé) ' }); if (D) await p.screenshot({ path: path.join(D, id + k + '-' + l2 + '.png') }); await p.setViewportSize({ width: l, height: h }); } if (D) await p.screenshot({ path: path.join(D, id + k + '-' + l + '.png') });
      await auClavier(p); if (!JUSTE[q.type]) { ok(false, o + ' type ' + q.type); break; } await JUSTE[q.type](c, q, p); await p.waitForSelector('#continuer'); ok(await p.locator('#aide.bien').count() === 1, o + ' juste'); await mesure({ id, k }); await p.waitForFunction(() => Cahier.etat().pret); await c('#continuer');
    }
    ok(await p.evaluate(x => Cahier.memo.faits[x], cle) === 3, t + id + ' trois étoiles');
  } catch (e) { ok(false, t + id + ' ' + e.message.slice(0, 300)); }
  await p.close();
}
async function erreurs(nav, base, L) {
  const p = await ouvrir(nav, 360, 640, base), c = s => p.locator(s).first().click({ timeout: 1500 });
  for (const { id, cle } of L) for (const k of [0, 3]) try {
    let q; await p.evaluate(x => Cahier.commencer(x), cle); for (let j = 0; j < k; j++) { await p.waitForFunction(j => Cahier.etat().pret && Cahier.etat().k === j, j); await auClavier(p); await JUSTE[await p.evaluate(() => Cahier.question().type)](c, await p.evaluate(() => JSON.parse(JSON.stringify(Cahier.question()))), p); await p.waitForSelector('#continuer'); await p.waitForFunction(() => Cahier.etat().pret); await c('#continuer'); }
    await p.waitForFunction(k => Cahier.etat().pret && Cahier.etat().k === k, k); q = await p.evaluate(() => JSON.parse(JSON.stringify(Cahier.question()))); if (q.type === 'choix' && q.options.length < 3) continue; await auClavier(p); await FAUX[q.type](c, q, 0, p); await p.waitForFunction(() => Cahier.etat().essais === 1); ok((await p.textContent('#aide')).length > 20 && await p.isVisible('#aide') && !await p.locator('#continuer').count(), 'erreur ' + id + ' ' + k + ' : une piste');
    if (q.type === 'pliage' && !q.places) continue; /* oui ou non : la deuxième réponse est forcément juste */
    await FAUX[q.type](c, q, 1, p); await p.waitForSelector('#continuer'); ok(/Voici la réponse/.test(await p.textContent('#aide')), 'erreur ' + id + ' ' + k + ' : la réponse'); if (D) await p.screenshot({ path: path.join(D, id + k + '-erreur.png') });
  } catch (e) { ok(false, 'erreur ' + id + ' ' + k + ' : ' + e.message.slice(0, 250)); }
  await p.close();
}
async function cahier(nav, base) {
  const p = await ouvrir(nav, 390, 844, base); ok((await p.textContent('#classe')).includes(NIVEAU), 'le cahier du ' + NIVEAU); if (D) await p.screenshot({ path: path.join(D, 'cahier.png'), fullPage: true });
  for (const [l, h] of TAILLES) { await p.setViewportSize({ width: l, height: h }); ok(await p.evaluate(() => document.documentElement.scrollWidth <= innerWidth + 1), l + ' cahier déborde'); }
  const N = await p.evaluate(() => { Cahier.lignes().forEach(l => { Cahier.memo.faits[l.cle] = 3; }); localStorage.setItem('cahier-ecole', JSON.stringify(Cahier.memo)); return Cahier.lignes().length; });
  await p.reload(); ok((await p.textContent('#classe')).includes(NIVEAU) && (await p.textContent('#combien')).startsWith(N + ' lignes réussies sur ' + N), 'la classe et les étoiles sont gardées'); if (FR) await p.click('[data-matiere="Mathématiques"]'); await p.click('[data-classe="fr-cp-maths"]'); ok(/^0 .*69/.test(await p.textContent('#combien')), 'le CP n’a pas bougé'); await p.goto(base + 'jeu-programme/?classe=' + CE + '&ligne=' + UNE); ok(await p.evaluate(() => Cahier.etat().ligne) === CE + '/' + UNE, 'adresse directe'); await p.close();
}
srv.listen(0, async () => {
  if (D) fs.mkdirSync(D, { recursive: true }); const nav = await require('playwright').chromium.launch(), b = 'http://127.0.0.1:' + srv.address().port + '/', p0 = await ouvrir(nav, 390, 844, b);
  let L = await p0.evaluate(CE => { const P = Programmes.find(p => p.id === CE).parties; return Cahier.lignes().map(x => ({ id: x.id, cle: x.cle, neuf: !!P[x.partie].extrait })); }, CE); await p0.close(); L = L.filter(x => !SEULES || SEULES.includes(x.id)).filter((x, i) => i % SUR === PART - 1);
  const T = [() => erreurs(nav, b, L.filter(x => x.neuf))]; if (PART === 1) T.push(() => cahier(nav, b)); TAILLES.forEach(t => { for (let i = 0; i < L.length; i += 12) T.push(() => lignes(nav, t[0], t[1], b, L.slice(i, i + 12))); });
  await Promise.all([0, 1, 2].map(async () => { while (T.length) await T.shift()().catch(e => ok(false, e.message.slice(0, 400))); })); await nav.close(); srv.close(); console.log(n + ' contrôles, ' + ko + ' échec(s).'); process.exit(ko ? 1 : 0);
});
