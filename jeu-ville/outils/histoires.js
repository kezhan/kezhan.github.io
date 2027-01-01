#!/usr/bin/env node
/* Walks the mission of a city from the first word to the last, as a child would, and takes a picture of each step (ticket GR72).
 *   python3 -m http.server 8123 &      (from the root of the site)
 *   node jeu-ville/outils/histoires.js VILLE [--age 5] [--langue fr] [--taille 1180x820] [--captures DIR]
 * Nothing is skipped: the robot arrives, walks on the ground of the game (the game's own steps, walls and stairs: VILLE.allerA then VILLE.avance, never VILLE.poser),
 * touches the button that a child would touch, answers once wrong and once right at every question, and goes on to the end.
 * It writes DIR/VILLE-AGE-LANGUE-TAILLE-NN-step.png and DIR/VILLE-AGE-LANGUE-TAILLE.txt: every text that was shown, in order. The pictures are to be looked at.
 * What it says is wrong (exit 1): a plate one cannot walk to, a button that does not come, a text that leaves its card or the screen, a question that accepts a wrong answer,
 * a mission that can be finished before its plates are read, a sentence left in French when the game is in English.
 * Kinds of mission: « faut » (three plates to read, then one question for the level: rue.js), « mission » (walk by the compass: axe.js). */
'use strict';
const { chromium } = require('playwright'), fs = require('fs'), A = process.argv.slice(2), arg = (n, d) => { const i = A.indexOf('--' + n); return i < 0 ? d : A[i + 1]; };
const id = A.find((a, i) => a[0] !== '-' && (i === 0 || A[i - 1].slice(0, 2) !== '--')) || 'seville', AGE = +arg('age', 8), LANGUE = arg('langue', 'fr'), [W, H] = arg('taille', '1180x820').split('x').map(Number), CAPT = arg('captures', '');
const SITE = process.env.SITE || 'http://localhost:8123', nom = [id, AGE, LANGUE, W + 'x' + H].join('-'), soucis = [], journal = []; let n = 0;
const T0 = Date.now(), dire = t => { journal.push(t); console.log(t + (/^\[/.test(t) && process.env.TEMPS ? '   ' + Math.round((Date.now() - T0) / 1000) + ' s' : '')); }, ok = (v, t) => { if (!v) soucis.push(t); dire((v ? '  ✓ ' : '  ✗ ') + t); return v; };

(async () => {
  const b = await chromium.launch({ args: ['--use-gl=swiftshader', '--enable-unsafe-swiftshader', '--ignore-gpu-blocklist'] });
  const c = await b.newContext({ viewport: { width: W, height: H }, hasTouch: true, isMobile: W < 700 }), p = await c.newPage();
  p.on('pageerror', e => soucis.push('erreur : ' + e.message)); p.on('response', r => r.status() >= 400 && r.url().startsWith(SITE) && !/favicon/.test(r.url()) && soucis.push(r.status() + ' ' + r.url()));
  const att = ms => p.waitForTimeout(ms), photo = async k => { n++; if (CAPT) await p.screenshot({ path: CAPT + '/' + nom + '-' + String(n).padStart(2, '0') + '-' + k + '.png' }); };
  // what is on the screen: the card (who, text, choices, buttons), the short sentence at the bottom, the bar of the mission ; and what leaves its box
  const ecran = () => p.evaluate(() => {
    const $ = i => document.getElementById(i), vu = e => e && !e.hidden && e.offsetWidth > 0, C = $('carte'), hors = [];
    const dans = e => { const r = e.getBoundingClientRect(); if (r.width && (r.left < -1 || r.right > innerWidth + 1 || r.top < -1)) hors.push((e.id || e.textContent.slice(0, 20)) + ' leaves the screen'); if (e.scrollWidth > e.clientWidth + 2) hors.push((e.id || e.textContent.slice(0, 20)) + ' is cut'); };
    if (vu(C)) { dans(C); C.querySelectorAll('button').forEach(k => vu(k) && dans(k)); } if (vu($('dit'))) dans($('dit')); if (vu($('agir'))) dans($('agir'));
    const E = VILLE.etat;
    return { carte: vu(C), qui: vu(C) ? $('qui').innerText : '', texte: vu(C) ? $('texte').innerText : '', choix: vu(C) ? [...$('choix').children].filter(vu).map(k => k.innerText.trim() + (k.disabled ? ' (off)' : '')) : [], suite: vu(C) ? [...$('suite').children].filter(vu).map(k => k.innerText.trim()) : [],
      dit: vu($('dit')) ? $('dit').innerText : '', agir: vu($('agir')) ? $('agir').innerText.trim() : '', titre: [...document.querySelectorAll('#fil, #chrono')].filter(vu).map(e => e.innerText.trim()).join(' | '), haute: vu(C) && C.scrollHeight > C.clientHeight + 2, hors, x: E.x, z: E.z, ecran: E.ecran };
  });
  const noter = async k => { const e = await ecran(); await photo(k); dire('[' + String(n).padStart(2, '0') + ' ' + k + '] ' + (e.carte ? '« ' + e.qui + ' » ' + e.texte + (e.choix.length ? '\n      choices: ' + e.choix.join(' / ') : '') + (e.suite.length ? '\n      buttons: ' + e.suite.join(' / ') : '') : '') + (e.dit ? ' (said: ' + e.dit + ')' : '') + (e.titre ? ' (bar: ' + e.titre + ')' : '') + (e.agir ? ' (button: ' + e.agir + ')' : ''));
    e.hors.forEach(t => ok(false, k + ' : ' + t)); return e; };
  const petit = async v => { await p.setViewportSize(v ? { width: Math.round(W / 4), height: Math.round(H / 4) } : { width: W, height: H }); await att(v ? 150 : 900); };
  // walk: the whole way is found once on the walkable ground, then followed leg by leg with the game's own steps
  const marcher = async (x, z, pres, k) => {
    const l = await p.evaluate(([x, z]) => { const S = VILLE.terrain, [a, y, c] = VILLE.lieu(), l = S.route([a, c, y], [x, z], 900000); return l ? { l, L: S.longueur(l) } : null; }, [x, z]);
    if (!l && await p.evaluate(([x, z]) => Math.hypot(VILLE.etat.x - x, VILLE.etat.z - z) < 12, [x, z])) { await p.evaluate(([x, z]) => { VILLE.allerA(x, z); VILLE.avance(4); }, [x, z]); await att(600); const d = await p.evaluate(([x, z]) => Math.hypot(VILLE.etat.x - x, VILLE.etat.z - z), [x, z]); ok(d < pres + 3, k + ' : a few steps away, reached on foot (' + d.toFixed(1) + ' m from it)'); return 0; }
    if (!ok(!!l, k + ' : a way on foot exists')) return 0;
    let milieu = false; const debut = Date.now(); await petit(true);      // drawing a small picture while walking: the software renderer of the robot is slow, the steps are the same
    for (let i = 1; i < l.l.length && Date.now() - debut < 150000; i = Math.min(l.l.length - 1, i + 40) + (i >= l.l.length - 1 ? 1 : 0)) {
      const but = l.l[Math.min(l.l.length - 1, i + 39)];
      for (let t = 0, avant = 1e9, bloque = true; t < 60; t++) {      // touch the place once ; touch it again only if the feet have stopped before it
        const d = await p.evaluate(([x, z, X, Z, r, va]) => { const E = VILLE.etat; if (Math.hypot(E.x - X, E.z - Z) < r) return -1; if (va) VILLE.allerA(x, z); VILLE.avance(1.5); const F = VILLE.etat; return Math.hypot(F.x - x, F.z - z); }, [but[0], but[1], x, z, pres, bloque]);
        if (d < 2.5) break; bloque = avant - d < .05; avant = d; }
      if (!milieu && l.L > 80 && i > l.l.length / 2) { milieu = true; await petit(false); await photo(k + '-on-the-way'); await petit(true); }
      const fin = await p.evaluate(([X, Z, r]) => Math.hypot(VILLE.etat.x - X, VILLE.etat.z - Z) < r, [x, z, pres]); if (fin) break;
    }
    await p.evaluate(() => { VILLE.avance(.3); }); await petit(false);
    const d = await p.evaluate(([X, Z]) => Math.hypot(VILLE.etat.x - X, VILLE.etat.z - Z), [x, z]); ok(d < pres + 3, k + ' : reached on foot (' + Math.round(l.L) + ' m walked, ' + d.toFixed(1) + ' m from it)'); return l.L;
  };
  // answer a question: once wrong (the game lets one try again), then right ; the explanation is read
  const repondre = async (juste, k) => {
    let e = await noter(k + '-question'); ok(e.choix.length >= 2, k + ' : a question with choices'); ok(e.choix.includes(juste), k + ' : the right answer « ' + juste + ' » is among the choices (' + e.choix.join(' / ') + ')');
    const faux = e.choix.find(t => t !== juste); await p.evaluate(t => [...document.getElementById('choix').children].find(k => k.innerText.trim() === t).click(), faux); await att(400);
    e = await noter(k + '-wrong'); ok(e.choix.some(t => t === faux + ' (off)') && e.choix.includes(juste), k + ' : after a wrong answer one may try again');
    await p.evaluate(t => [...document.getElementById('choix').children].find(k => k.innerText.trim() === t).click(), juste); await att(500);
    e = await noter(k + '-right'); ok(e.texte.length > 20 && e.suite.length > 0, k + ' : the right answer is explained, and a button goes on'); return e;
  };
  const toucher = async t => { await p.evaluate(t => { const k = [...document.querySelectorAll('#suite button')].find(k => k.offsetWidth && (!t || new RegExp(t, 'i').test(k.innerText))); if (k) k.click(); }, t || ''); await att(450); };
  const francais = (t, k) => { if (LANGUE !== 'fr') ok(!/ (le|la|les|des|une|est|dans|pour|avec|qui)\s/i.test(' ' + t + ' ') && !/[éèêàùç]/.test(t.replace(/Séville|Défense|Légende|Pékin|café|Café/g, '')), k + ' : no French left (' + t.slice(0, 70) + ')'); };

  await p.goto(SITE + '/jeu-ville/?langue=' + LANGUE); await p.waitForSelector('#villes button[data-ville="' + id + '"]', { state: 'visible', timeout: 60000 });
  await p.evaluate(a => { const i = document.getElementById('age'); i.value = a; i.oninput({ target: i }); }, AGE); await att(300); await photo('choice');
  await p.setViewportSize({ width: Math.round(W / 4), height: Math.round(H / 4) }); await p.evaluate(v => document.querySelector('#villes button[data-ville="' + v + '"]').click(), id); await p.waitForFunction(v => window.VILLE && VILLE.etat.ecran === 'rue' && VILLE.etat.ville === v && document.getElementById('voile').classList.contains('parti'), id, { timeout: 150000 }); await p.setViewportSize({ width: W, height: H }); await att(1500);
  dire('== ' + nom + ' (level ' + (AGE < 7 ? 0 : AGE < 11 ? 1 : AGE < 16 ? 2 : 3) + ')'); let e = await noter('arrival'); francais(e.dit, 'arrival');
  const V = await p.evaluate(async id => { const v = (await import('../jeu-ville/villes/' + id + '.js')).default, t = s => window.Langues ? Langues.t(s) : s, niv = VILLE.journal.age < 7 ? 0 : VILLE.journal.age < 11 ? 1 : VILLE.journal.age < 16 ? 2 : 3, P = VILLE.rue.panneaux;
    const m = P.find(q => q.p.faut), un = q => { const p = q.p.petits && niv === 0 ? { ...q.p, ...q.p.petits } : q.p; return { id: q.id, x: q.x, z: q.z, t: t(p.t), juste: t(p.c[p.ok]) }; };
    return { faut: m ? { ...un({ ...m, p: { ...m.p, c: ['?'], ok: 0 } }), juste: t(m.p.niveaux[Math.min(niv, m.p.niveaux.length - 1)].c[m.p.niveaux[Math.min(niv, m.p.niveaux.length - 1)].ok]), plaques: m.p.faut.map(k => un(P.find(q => q.id === k))) } : null,
      axe: v.mission ? { points: VILLE.mission.points, juste: (F => t(F.c[F.ok]))(v.mission.fin.niveaux ? v.mission.fin.niveaux[Math.min(niv, v.mission.fin.niveaux.length - 1)] : v.mission.fin), rayons: v.mission.etapes.map(e => e.r || 0), depart: (VILLE.etat.donneurs || []).filter(q => q.sorte === 'mission').map(q => [q.x, q.z])[0] } : null, depart: VILLE.depart }; }, id);
  ok(!!(V.faut || V.axe), 'the city has a mission of its own');
  if (V.faut) { for (let i = 0; i < 180 && !/mission/i.test((await ecran()).dit); i++) await att(500); e = await noter('invitation'); ok(/mission/i.test(e.dit), 'on arrival, the child is told that a mission waits (« ' + e.dit + ' »)'); francais(e.dit, 'invitation'); }
  let total = 0;
  const plaque = async (q, k) => {      // walk to a plate, touch the button a child would touch, and check that it is this plate that opens
    total += await marcher(q.x, q.z, 3.2, k); let e = await noter(k + '-there'); ok(!!e.agir, k + ' : near the plate, a button to read it (« ' + e.agir + ' »)');
    if (e.agir) { await p.click('#agir'); await att(600); } e = await ecran();
    if (!ok(e.carte && e.qui === q.t, k + ' : the button opens this plate (« ' + e.qui + ' » for « ' + q.t + ' »)')) { await p.evaluate(i => { VILLE.fermer(); VILLE.rue.lire(VILLE.rue.panneaux.find(q => q.id === i)); }, q.id); await att(500); }
  };
  if (V.faut) {
    const m = V.faut; dire('-- the mission plate « ' + m.t + ' » is ' + Math.round(Math.hypot(m.x - e.x, m.z - e.z)) + ' m from the arrival, as the crow flies');
    await plaque(m, 'mission'); e = await noter('mission-before'); francais(e.texte, 'mission-before');
    ok(e.choix.length === 0, 'mission : nothing to answer before the plates are read'); ok(e.suite.length >= 2, 'mission : « show me the way » is offered (' + e.suite.join(' / ') + ')');
    await toucher('chemin|way'); ok(await p.evaluate(() => !!VILLE.etat.chemin), 'mission : « show me the way » draws a way');
    for (let i = 0; i < m.plaques.length; i++) {      // the child follows the way shown to a plate not read yet, answers, and touches « the next plate », then « back to the mission »
      const reste = await p.evaluate(ids => { const lus = VILLE.journal.lus || {}, E = VILLE.etat; return ids.filter(q => !lus[q.id]).sort((a, b) => Math.hypot(a.x - E.x, a.z - E.z) - Math.hypot(b.x - E.x, b.z - E.z))[0]; }, m.plaques);
      await att(500); await photo('way-shown-' + (i + 1)); await plaque(reste, 'plate' + (i + 1)); e = await repondre(reste.juste, 'plate' + (i + 1)); francais(e.texte, 'plate' + (i + 1));
      if (i < m.plaques.length - 1) { ok(/suivante|next/i.test(e.suite[0] || ''), 'plate ' + (i + 1) + ' : the first button leads on (« ' + e.suite.join(' / ') + ' »)'); await toucher('suivante|next'); await att(1500);
        const va = await p.evaluate(ids => { const lus = VILLE.journal.lus || {}, E = VILLE.etat; return { chemin: !!E.chemin, pres: ids.filter(q => !lus[q.id]).some(q => Math.hypot(q.x - E.x, q.z - E.z) < 8) }; }, m.plaques); ok(va.chemin || va.pres, 'plate ' + (i + 1) + ' : the button draws the way to the next plate' + (va.pres && !va.chemin ? ' (no way on foot from here: the bus of the game carried the child there)' : '')); if (va.pres && !va.chemin) { dire('   the bus of the game carried the child to the next plate'); await att(2500); } }
      else { ok(/mission/i.test(e.suite[0] || ''), 'last plate : the first button is the question of the mission (« ' + e.suite.join(' / ') + ' »)'); await toucher('mission'); }
    }
    e = await repondre(m.juste, 'mission-end'); francais(e.texte, 'mission-end'); ok(e.qui === m.t, 'the question of the mission opens where the last plate is read'); await toucher(''); await att(600); e = await noter('after'); ok(await p.evaluate(() => !VILLE.rue.mission()), 'the mission is done: its star goes');
  } else if (V.axe) {
    const m = V.axe; if (ok(!!m.depart, 'somebody gives the mission at the arrival')) { total += await marcher(m.depart[0], m.depart[1], 2.6, 'giver'); e = await noter('giver-there'); ok(!!e.agir, 'giver : a button to talk (« ' + e.agir + ' »)'); if (e.agir) await p.click('#agir'); await att(600); e = await noter('giver-says'); francais(e.texte, 'giver'); await toucher(''); await att(400); }
    ok(await p.evaluate(() => VILLE.mission.actif), 'the mission has begun');
    for (let i = 0; i < m.points.length; i++) { e = await noter('step' + (i + 1) + '-asked'); francais(e.titre, 'step' + (i + 1)); total += await marcher(m.points[i][0], m.points[i][1], m.rayons[i] ? Math.max(2.5, m.rayons[i] - 2) : 13, 'step' + (i + 1)); await att(500); if (i < m.points.length - 1) { e = await noter('step' + (i + 1) + '-there'); francais(e.dit, 'step' + (i + 1) + '-there'); ok(await p.evaluate(i => VILLE.mission.etape === i + 1, i), 'step ' + (i + 1) + ' is counted'); } }
    e = await repondre(m.juste, 'end'); francais(e.texte, 'end'); await toucher(''); await att(500); await noter('after');
  }
  dire('-- ' + Math.round(total) + ' m walked in all');
  await b.close(); dire(soucis.length ? soucis.length + ' problem(s):\n' + soucis.join('\n') : 'No problem: ' + nom + '.');
  if (CAPT) fs.writeFileSync(CAPT + '/' + nom + '.txt', journal.join('\n') + '\n'); process.exit(soucis.length ? 1 : 0);
})().catch(e => { console.error(e); process.exit(2); });
