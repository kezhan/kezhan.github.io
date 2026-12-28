#!/usr/bin/env node
/* node jeu-programme/outils/ce1.js [--part=1/3] [--lignes=fracun,frac] [--tailles=360x640] [--captures=DOSSIER]
 * On choisit le CE1 et on joue chaque ligne avec de vrais clics, cinq questions, dans cinq tailles d'écran ; rien ne déborde, et chaque bouton des nouvelles parties fait 44 px.
 * Puis on se trompe exprès : la première erreur ouvre une explication, la deuxième montre la réponse. Trois pages à la fois. */
'use strict';
const http = require('http'), fs = require('fs'), path = require('path'), R = path.join(__dirname, '../..'), opt = n => (process.argv.find(a => a.startsWith('--' + n + '=')) || '').slice(n.length + 3);
const D = opt('captures'), [PART, SUR] = (opt('part') || '1/1').split('/').map(Number), SEULES = opt('lignes') ? opt('lignes').split(',') : null, TAILLES = (opt('tailles') || '390x844,844x390,1024x768,360x640,667x375').split(',').map(t => t.split('x').map(Number));
const CE = opt('classe') || 'fr-ce1-maths', NIVEAU = CE === 'fr-gs-maths' ? 'Grande section' : CE.split('-')[1].toUpperCase(), FR = /francais$/.test(CE); // ce2.js, gs.js et francais.js s'en servent aussi
// --aussi=LxH,… : chaque question est aussi mesurée à ces tailles, dans la page de même sens (debout ou couchée)
const AUSSI = (l, h) => opt('aussi').split(',').map(t => t.split('x').map(Number)).filter(t => t[0] > t[1] === l > h);
const UNE = CE === 'fr-gs-maths' ? 'motifs' : CE === 'fr-ce1-francais' ? 'homoaF' : CE === 'fr-ce2-francais' ? 'roleF' : FR ? 'sujetF' : 'relation';
let n = 0, ko = 0; const dits = {}, ok = (v, t) => { n++; if (!v) { ko++; const c = t.replace(/ \d /, ' '); if (!dits[c]) console.log('✗ ' + t); dits[c] = 1; } };
const srv = http.createServer((q, r) => { let f = path.join(R, decodeURIComponent(q.url.split('?')[0])); if (/\/$/.test(f)) f += 'index.html'; fs.readFile(f, (e, b) => { if (e) { r.writeHead(404); return r.end(); } r.writeHead(200, { 'content-type': { '.html': 'text/html', '.js': 'text/javascript', '.css': 'text/css', '.svg': 'image/svg+xml' }[path.extname(f)] || 'application/octet-stream' }); r.end(b); }); });
const chiffres = async (c, x) => { for (const d of String(x)) await c('[data-t="' + d + '"]'); };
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
    await c('.reserve [data-k="' + (e.t.find(t => (t[1] === q.bon[e.i]) === bien) || e.t[0])[0] + '"]');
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
const montrer = async (c, p, q) => { ok(!await p.isVisible('.choix') && !await p.textContent('.ciel'), 'éclair : rien à lire avant de toucher'); await c('.volet'); await p.waitForSelector('.reponse:not(.avant)'); ok(!await p.textContent('.ciel'), 'éclair : le mot se cache'); };
const pas = (q, d) => { const p = q.minutes || 15; return p === 1 && d >= 5 ? 5 : p; };
// un geste faux
const FAUX = {
  panier: async (c, q, i) => { if (i) return c('#ok'); await c(q.train ? '[data-k="+"]' : '.reserve [data-k="0"]'); if (q.bon === 1) await c(q.train ? '[data-k="+"]' : '.reserve [data-k="1"]'); await c('#ok'); },
  choix: (c, q, i) => c('.choix [data-k]:not([data-k="' + q.bon + '"]):not([disabled])'), touche: (c, q, i, p) => p.locator('.vue .cible:not([data-k="' + q.bon + '"])').last().click({ timeout: 1500 }), nombre: async (c, q) => { await chiffres(c, q.bon + 1); await c('#ok'); },
  ordre: async (c, q, i, p) => { for (;;) { const x = p.locator('.reserve [data-k]'); if (!await x.count()) break; const l = await x.evaluateAll(e => e.map(b => +b.dataset.k)), pose = await p.locator('.places [data-k]').count(); await c('.reserve [data-k="' + (l.find(z => z !== q.bon[pose]) ?? l[0]) + '"]'); } await c('#ok'); },
  segment: async c => { await c('[data-k="1"]'); await c('#ok'); }, miroir: async c => { await c('.reponse [data-k="0"]'); await c('.reponse [data-k="6"]'); await c('#ok'); }, compas: async (c, q, i) => { if (!i) for (const f of [0, 1]) for (let j = 0; j < q.figures[f].length; j++) await c('.cible[data-k="' + f + '"]'); await c('.choix [data-k]:not([data-k="' + q.bon + '"]):not([disabled])'); }, tour: async (c, q) => { await chiffres(c, q.bon + 1); await c('#ok'); },
  construire: async (c, q) => { await c(q.mille ? '[data-k="3+"]' : '[data-k="u+"]'); await c('#ok'); }, fraction: async (c, q) => { if (q.coupe) await c('[data-k="d+"]'); await c('#ok').catch(() => { }); },
  cases: async (c, q) => { const b = q.lignes.flat().filter(x => x && typeof x === 'object'); for (let i = 0; i < b.length; i++) if (!b[i].r) { await c('.case[data-k="' + i + '"]'); await c('[data-t="e"]'); await c('[data-t="' + (+String(b[i].b)[0] + 1) % 10 + '"]'); } await c('#ok'); },
  points: async (c, q) => { const s = [0, 1, 2, 3].filter(i => !q.sol.includes(i)).slice(0, q.n); for (const i of s) await c('.reponse [data-k="' + i + '"]'); await c('#ok'); }, tracer: async c => { await c('.reponse [data-k="0"]'); await c('.reponse [data-k="1"]'); await c('#ok'); }, multi: async (c, q, i) => { await c('.faces [data-k="' + i + '"]'); await c('#ok'); },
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
async function ouvrir(nav, l, h, base) { const t = l + 'x' + h + ' ', p = await nav.newPage({ viewport: { width: l, height: h }, hasTouch: true }); p.setDefaultTimeout(8000); p.on('pageerror', e => ok(false, t + e.message)); await p.goto(base + 'jeu-programme/?presse'); if (FR) await p.click('[data-matiere="Français"]'); await p.click('[data-classe="' + CE + '"]'); return p; }
async function lignes(nav, l, h, base, L) {
  const p = await ouvrir(nav, l, h, base), t = l + 'x' + h + ' ', c = s => p.locator(s).first().click();
  const mesure = async x => { const T = x.t || t; const m = await p.evaluate(neuf => { const petits = !neuf ? [] : [...document.querySelectorAll('#jeu button, #scene:not(.finie) .cible .fond')].map(b => [b, b.getBoundingClientRect()]).filter(([b, r]) => r.width && Math.min(r.width, r.height) < 43.5).map(([b, r]) => (b.getAttribute('aria-label') || b.textContent || b.parentNode.dataset.k) + ' ' + Math.round(r.width) + 'x' + Math.round(r.height)); return { large: document.documentElement.scrollWidth <= innerWidth + 1, petits: petits.slice(0, 3), haut: document.documentElement.scrollHeight - innerHeight }; }, L.find(y => y.id === x.id).neuf); ok(m.large, T + x.id + ' ' + x.k + ' déborde en largeur'); ok(!m.petits.length, T + x.id + ' ' + x.k + ' cible trop petite : ' + m.petits); if (x.debut) ok(!L.find(y => y.id === x.id).neuf || m.haut < 60, T + x.id + ' ' + x.k + ' : il faut faire défiler de ' + m.haut + ' px'); };
  for (const { id, cle } of L) try {
    await p.evaluate(x => Cahier.commencer(x), cle);
    for (let k = 0; k < 5; k++) {
      await p.waitForFunction(k => Cahier.etat().pret && Cahier.etat().k === k, k); const q = await p.evaluate(() => JSON.parse(JSON.stringify(Cahier.question()))), o = t + id + ' ' + k; await mesure({ id, k, debut: true }); for (const [l2, h2] of opt('aussi') ? AUSSI(l, h) : []) { await p.setViewportSize({ width: l2, height: h2 }); await mesure({ id, k, debut: true, t: l2 + 'x' + h2 + ' (retaillé) ' }); if (D) await p.screenshot({ path: path.join(D, id + k + '-' + l2 + '.png') }); await p.setViewportSize({ width: l, height: h }); } if (D) await p.screenshot({ path: path.join(D, id + k + '-' + l + '.png') });
      if (!JUSTE[q.type]) { ok(false, o + ' type ' + q.type); break; } await JUSTE[q.type](c, q, p); await p.waitForSelector('#continuer'); ok(await p.locator('#aide.bien').count() === 1, o + ' juste'); await mesure({ id, k }); await p.waitForFunction(() => Cahier.etat().pret); await c('#continuer');
    }
    ok(await p.evaluate(x => Cahier.memo.faits[x], cle) === 3, t + id + ' trois étoiles');
  } catch (e) { ok(false, t + id + ' ' + e.message.slice(0, 300)); }
  await p.close();
}
async function erreurs(nav, base, L) {
  const p = await ouvrir(nav, 360, 640, base), c = s => p.locator(s).first().click({ timeout: 1500 });
  for (const { id, cle } of L) for (const k of [0, 3]) try {
    let q; await p.evaluate(x => Cahier.commencer(x), cle); for (let j = 0; j < k; j++) { await p.waitForFunction(j => Cahier.etat().pret && Cahier.etat().k === j, j); await JUSTE[await p.evaluate(() => Cahier.question().type)](c, await p.evaluate(() => JSON.parse(JSON.stringify(Cahier.question()))), p); await p.waitForSelector('#continuer'); await p.waitForFunction(() => Cahier.etat().pret); await c('#continuer'); }
    await p.waitForFunction(k => Cahier.etat().pret && Cahier.etat().k === k, k); q = await p.evaluate(() => JSON.parse(JSON.stringify(Cahier.question()))); if (q.type === 'choix' && q.options.length < 3) continue; await FAUX[q.type](c, q, 0, p); await p.waitForFunction(() => Cahier.etat().essais === 1); ok((await p.textContent('#aide')).length > 20 && await p.isVisible('#aide') && !await p.locator('#continuer').count(), 'erreur ' + id + ' ' + k + ' : une piste');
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
