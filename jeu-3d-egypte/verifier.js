#!/usr/bin/env node
// node verifier.js : contrôle les secrets de la pyramide sans navigateur ni WebGL (node 22.7 ou plus récent).
//   – les trente-trois missions des six marches sont déroulées pour de vrai, du premier au dernier texte, avec un joueur automatique ; le dessin est remplacé par des mannequins ;
//   – chaque question a une seule bonne réponse, des réponses toutes différentes et une explication pour chaque erreur ; idem pour ce qu'on touche dans la scène ;
//   – les défis sont faisables : labyrinthes, crue, traîneau, nombres à écrire, prénoms de A à Z ; et une mauvaise réponse n'est pas acceptée ;
//   – les hiéroglyphes demandés sont dessinés, les nombres égyptiens sont justes, les suites n'ont qu'une continuation ;
//   – les marches : chaque mission une seule fois, la sauvegarde d'avant toujours lue, l'étape de départ selon le niveau ;
//   – quelques garde-fous sur les faits : pas d'esclaves bâtisseurs, pas de rampe présentée comme certaine.
// La navigation du bateau et le balayage du sable ont besoin du vrai jeu : outils/jouer.cjs, outils/cas.cjs.
// Code de sortie 1 au moindre échec.
'use strict';
const fs = require('fs'), path = require('path'), lire = f => fs.readFileSync(path.join(__dirname, f), 'utf8');
const vus = new Set(), reglages = []; let faits = 0, rates = 0;
function ok(v, quoi) { faits++; if (!v) { rates++; if (!vus.has(quoi)) { vus.add(quoi); if (vus.size < 50) console.log('  ✗ ' + quoi); } } return v; }
const melange = l => { l = l.slice(); for (let i = l.length - 1; i > 0; i--) { const j = Math.floor(Math.random() * (i + 1)); [l[i], l[j]] = [l[j], l[i]]; } return l; };

/* un objet à tout faire : on peut l'appeler, lire et écrire dessus */
function mannequin(base = {}) {
  const o = Object.assign(function () {}, base), p = new Proxy(o, {
    get(o, k) { if (k === Symbol.toPrimitive) return () => 0; if (k === Symbol.iterator) return function* () {}; if (k === 'then') return undefined; if (Object.hasOwn(o, k) && !['name', 'length', 'prototype'].includes(k)) return o[k]; if (['name', 'length', 'prototype'].includes(k)) return k === 'length' ? 0 : ''; return (o[k] = mannequin()); },
    set(o, k, v) { Object.defineProperty(o, k, {value: v, writable: true, configurable: true, enumerable: true}); return true; }, apply() { return p; }, construct() { return mannequin(); }
  }); return p;
}
/* un faux élément de page, assez vrai pour des boutons */
function element(texte = '') { const e = mannequin({textContent: texte, onclick: null, disabled: false, hidden: false, value: 0, enfants: []}); e.dataset = {}; e.append = (...l) => { e.enfants.push(...l); }; e.querySelectorAll = () => e.enfants.filter(x => x.onclick !== undefined); return e; }

(async () => {
  const {SIGNES, NOMS, LETTRE, svgSigne, enSignes} = await import('./signes.js'), THREE = await import('../jeu-3d-chateau/lib/three-gltf.min.js'), V3 = THREE.Vector3, src = lire('missions.js'), scenes = lire('scenes.js'), monde = lire('monde.js'), jeu = lire('jeu.js');
  // les noms des objets modelés, lus dans l'en-tête des fichiers .glb
  const modeles = new Set(['decor', 'objets', 'vivants'].flatMap(f => { const b = fs.readFileSync(path.join(__dirname, 'modeles', f + '.glb')), j = JSON.parse(b.subarray(20, 20 + b.readUInt32LE(12)).toString()); return j.nodes.map(n => n.name); }));
  const extrait = (s, n) => { const m = s.match(new RegExp('export const ' + n + ' = (.*);')); ok(m, n + ' introuvable'); return new Function('return ' + m[1])(); }, DIEUX = extrait(monde, 'DIEUX'), LIEUX = extrait(monde, 'LIEUX'), CARRE = extrait(monde, 'CARRE'), CLEOPATRE = extrait(scenes, 'CLEOPATRE'), PTOLEMEE = extrait(scenes, 'PTOLEMEE');

  /* ───── 1. les textes ───── */
  let textes = 0; const tous = [];
  function phrase(t, ou) {
    textes++; if (!ok(typeof t === 'string' && t.trim().length > 0, ou + ' : texte vide')) return; tous.push(t); ok(!/undefined|NaN|null|\[object/.test(t), ou + ' : « ' + t + ' »'); ok(!/'/.test(t), ou + ' : apostrophe droite dans « ' + t + ' »'); ok(!/ {2}|^\s/.test(t), ou + ' : espace en trop dans « ' + t + ' »'); ok(!/[^\s!?…][!?;:»]/.test(t), ou + ' : espace manquante avant la ponctuation dans « ' + t + ' »'); ok(!/« [^»]*$/.test(t), ou + ' : guillemet jamais fermé');
  }
  const signe = (s, ou) => [].concat(s).forEach(x => ok(SIGNES[x] && svgSigne(x).length > 60, ou + ' : signe « ' + x + ' » sans dessin'));

  /* ───── 2. les signes et les nombres ───── */
  for (const a of 'ABCDEFGHIJKLMNOPQRSTUVWXYZ') { ok(LETTRE[a] && LETTRE[a].length, 'lettre ' + a + ' sans signe'); (LETTRE[a] || []).forEach(s => { signe(s, 'lettre ' + a); ok(NOMS[s], 'signe ' + s + ' sans nom'); }); }
  const noms = Object.values(NOMS); ok(new Set(noms).size === noms.length, 'deux signes portent le même nom'); const VAL = {baton: 1, anse: 10, corde: 100, lotus: 1000, doigt: 10000, tetard: 100000}; for (const s in VAL) signe(s, 'nombres');
  for (let n = 1; n < 1000000; n += n < 10000 ? 1 : 97) { const l = enSignes(n); ok(l.reduce((a, s) => a + VAL[s], 0) === n && l.length === String(n).split('').reduce((a, c) => a + +c, 0), n + ' mal écrit en signes'); ok(l.every((s, i) => !i || VAL[l[i - 1]] >= VAL[s]), n + ' : signes dans le désordre'); }
  for (const l of [CLEOPATRE, PTOLEMEE]) for (const [s] of l) signe(s, 'cartouche'); ok(PTOLEMEE.map(x => x[1]).join('') === 'PTOLMYS', 'Ptolémée : ' + PTOLEMEE.map(x => x[1]).join(''));
  for (const x of 'LPO') ok(CLEOPATRE.find(s => s[1] === x)[0] === PTOLEMEE.find(s => s[1] === x)[0], 'le signe du ' + x + ' diffère entre les deux noms');

  /* ───── 3. charger les missions, avec de faux décors ───── */
  const M = mannequin(); let zoneEnCours = null; const fauxPage = {createElement: () => element(), getElementById: () => element(), activeElement: element()};
  const surTable = (x = 0, y = 0, z = 0) => new V3(x, z, y), groupe = () => { const g = new THREE.Group(); return g; };
  const S = mannequin({CLEOPATRE, PTOLEMEE, surTable, HE: 1, svg: 0}); S.forme = S.tuile = groupe; S.patron = () => ({g: groupe(), case: () => new V3(), pose() {}, replie() {}}); S.etages = () => ({g: groupe(), l: [0, 1, 2, 3, 4, 5].map(groupe)}); S.explorateur = () => mannequin();
  S.musee = () => ({bandes: {hiero: 1, demotique: 1, grec: 1}, montre() {}, peint() {}, cadre: () => [new V3(), new V3(), new V3(), new V3()]}); S.escales = () => ({g: groupe(), depart: new V3(), hip: [groupe(), groupe()], jar: [groupe(), groupe(), groupe()]}); S.rampes = () => ({g: groupe()});
  const obj = l => Object.fromEntries(l.map(n => [n, groupe()])); const Mvrai = () => { Object.assign(M, {temps: 0, ombreSale: 0, ville: [0, 0], lum: [mannequin()], nil: {eau: 0, limon: 0, saison: 1}, betes: obj(['crocodile', 'hippopotame', 'ibis']), statues: obj(Object.keys(DIEUX)), petits: obj(['palette', 'calame', 'godet', 'papyrus_roule']), tireurs: [mannequin({count: 20}), mannequin({count: 20})]}); for (const n of ['bateau', 'pyramide', 'sphinx', 'pharaon', 'chat', 'scribe', 'four', 'equipe', 'pinceau', 'couvercle', 'verseur']) M[n] = groupe(); for (const n in M.statues) M.statues[n].userData.socle = groupe(); };
  const ctx = mannequin(); let plans = [];
  const corps = src.replace(/^import .*$/gm, '').replace('export const MISSIONS', 'const MISSIONS').replace('async function parcours(', 'async function parcoursVrai(').replace('function chantierFouille(', 'function chantierFouilleVrai(') + '\nreturn MISSIONS;';
  const outils = {DIEUX, THREE, V3, M, LIEUX, FEUILLE: mannequin(), CARRE, axeNil: () => 0, hauteur: () => 0, nil: o => Object.assign(M.nil, o), balaie() {}, profondeur: () => 1, sableNeuf() {}, peintFeuille: f => f && f(ctx, 1300, 900), surPlan: () => null, borne: (v, a, b) => Math.max(a, Math.min(b, v)), doux: k => k, calme: true, vue: {c: new V3(), vol: null}, Son: mannequin(), melange, mesure() {}, S, NOMS, LETTRE, svgSigne, enSignes,
    peintSigne: (x, s) => signe(s, 'papyrus'), document: fauxPage, addEventListener() {}, removeEventListener() {}, innerWidth: 1024, innerHeight: 768,
    parcours: async (c, plan, o) => labyrinthe(c, plan, o),
    chantierFouille: (c, l) => { ok(new Set(l.map(o => o.x + ',' + o.z)).size === l.length, c.ou + ' : deux objets enfouis au même endroit'); l.forEach(o => { ok(Math.abs(o.x) < CARRE.cote / 2 && Math.abs(o.z) < CARRE.cote / 2, c.ou + ' : ' + o.nom + ' hors du carré'); ok(o.y > 0 && o.y <= CARRE.prof, c.ou + ' : ' + o.nom + ' trop profond pour le pinceau'); ok(modeles.has(o.nom), c.ou + ' : objet inconnu ' + o.nom); }); const reste = new Set(l.map(o => { const g = groupe(); g.userData = o; return g; })); return {reste, objets: [...reste], attend: async () => { const o = [...reste][0]; reste.delete(o); return o; }, leve: async () => {}}; }};
  const MISSIONS = new Function(...Object.keys(outils), corps)(...Object.values(outils));
  // la série difficile : mêmes outils ; une maquette et le soleil sont remplacés par des mannequins
  M.lieux = {coupe: groupe(), atelier: groupe()}; const place = groupe(); S.lieuPlace = () => place; S.retire = () => {}; M.proto = {pyramide: groupe()};
  Object.assign(outils, {ombreVers() {}, peintFeuille: f => f && f(ctx, 1380, 810)});
  Object.assign(outils, {VILLAGE: JSON.parse(monde.match(/VILLAGE = (\[[^\]]*\])/)[1]), boite: groupe, teinte: m => m});
  const module = (f, rend) => new Function(...Object.keys(outils), lire(f).replace(/^import .*$/gm, '').replace(/^export /gm, '') + '\nreturn ' + rend + ';')(...Object.values(outils));
  Object.assign(outils, module('missions9.js', '{M9, lit, ecrit, mot, pain}')); MISSIONS[9] = outils.M9; ok(MISSIONS[9].length === 8, 'série difficile : huit missions'); ok(!/\b[47] ans\b/.test(lire('missions9.js').replace(/(tous les|fois) 4 ans/g, '')), 'série difficile : un âge est écrit');
  ok(MISSIONS[4].length === 9 && MISSIONS[7].length === 10, 'nombre de missions : ' + MISSIONS[4].length + ' et ' + MISSIONS[7].length); ok(/'egypte-' \+ m\.cle\[0\] \+ '-mission-' \+ \(m\.cle\[1\] \+ 1\)/.test(jeu), 'la raison des paquets de cartes a changé'); ok(/'jeu-3d-egypte'/.test(jeu), 'la clé de sauvegarde a changé');
  ok(MISSIONS[4].map(m => m.titre).concat(MISSIONS[7].map(m => m.titre)).join('|') === 'Bonjour l’Égypte|Les animaux du Nil|Le carré et les triangles|La frise du peintre|Le bateau sur le Nil|Les affaires du scribe|La pyramide en escalier|Le petit labyrinthe|Le petit archéologue|La crue du Nil|Au cœur de la pyramide|Tirer les blocs|Les bâtisseurs|Compter comme un Égyptien|Ton prénom en hiéroglyphes|Qui est ce dieu ?|La pierre de Rosette|La fouille|Le labyrinthe du scribe', 'l’ordre des missions a changé : les missions déjà réussies par les enfants sont rangées par numéro');

  Object.assign(outils, {ANCIENNES: {4: MISSIONS[4], 7: MISSIONS[7]}, NEUVES: module('missions-neuves.js', 'NEUVES')}); const {SERIES, MISSIONS: MARCHES, marche0} = module('marches.js', '{SERIES, MISSIONS, marche0}'); const toutes = SERIES.flatMap(a => MARCHES[a]);
  ok(toutes.length === 33 && new Set(toutes).size === 33 && new Set(toutes.map(m => m.cle.join('-'))).size === 33, 'marches : ' + toutes.length + ' missions, une mission manque ou revient'); for (const k of [4, 7, 9]) MISSIONS[k].forEach((m, i) => ok(toutes.includes(m) && m.cle[0] === k && m.cle[1] === i, m.titre + ' : la place dans la sauvegarde a changé'));
  ok([...Array(4)].every((_, i) => MARCHES[6][i].cle.join() === '6,' + i) && MARCHES[4][9].cle.join() === '4,9' && MARCHES[11][4].cle.join() === '11,0', 'marches : la clé d’une mission neuve a changé');
  const rien = () => false, tout = () => true; for (const [porte, niveau, f, attendu] of [[4, 0, rien, 4], [4, 3, tout, 4], [4, 4, rien, 4], [4, 5.5, rien, 4], [4, 5.5, a => a === 4, 6], [7, 0, rien, 7], [7, 6, rien, 6], [7, 7, rien, 7], [7, 7, a => a === 7, 8], [7, 8, rien, 8], [7, 9, rien, 9], [7, 10, rien, 9], [7, 10.5, rien, 11], [7, 12, tout, 11]]) ok(marche0(porte, niveau, f) === attendu, 'départ : porte ' + porte + ', niveau ' + niveau + ' : ' + marche0(porte, niveau, f) + ' au lieu de ' + attendu);
  ok(!/\b[47] ans\b|maternelle|\bC[PEM][12]?\b/.test(lire('missions-neuves.js').replace(/\/\/.*$/gm, '')), 'missions neuves : un âge ou une classe est écrit');

  /* ───── 4. le labyrinthe : tout s'atteint, une porte à la fois ───── */
  async function labyrinthe(c, plan, o) {
    phrase(o.txt, c.ou); if (o.txt2) phrase(o.txt2, c.ou); const W = plan[0].length, t = plan.join(''); ok(plan.every(l => l.length === W), c.ou + ' : lignes inégales'); ok((t.match(/D/g) || []).length === 1 && (t.match(/S/g) || []).length === 1, c.ou + ' : un départ et une arrivée');
    ok(plan[0] === '#'.repeat(W) && plan[plan.length - 1] === '#'.repeat(W) && plan.every(l => l[0] === '#' && l[W - 1] === '#'), c.ou + ' : bord ouvert'); const d = t.indexOf('D'), vu = new Set([d]), file = [d]; while (file.length) { const k = file.shift(); for (const v of [k - W, k + W, k - 1, k + 1]) if (t[v] !== '#' && !vu.has(v)) { vu.add(v); file.push(v); } }
    for (let k = 0; k < t.length; k++) if (t[k] !== '#') ok(vu.has(k), c.ou + ' : case ' + (k % W) + ',' + Math.floor(k / W) + ' inatteignable'); const tr = (t.match(/[a-c]/g) || []); for (const x of tr) ok(o.objets && modeles.has(o.objets[x]), c.ou + ' : trésor ' + x + ' inconnu'); ok(new Set(tr).size === tr.length, c.ou + ' : trésor en double');
    if (o.trouve) for (let r = tr.length - 1; r >= 0; r--) o.trouve(tr[0], r); if (tr.length) phrase(o.manque, c.ou); const portes = (t.match(/[1-3]/g) || []).sort(); ok(new Set(portes).size === portes.length, c.ou + ' : porte en double'); for (const n of portes) await o.porte(n); plans.push(plan);
  }

  /* ───── 5. le joueur automatique ───── */
  function course(age, m, prenom, essai = 0) {
    const calcule = m.cle[0] !== 4 && m.cle[0] !== 7, ou = 'marche ' + age + ', ' + m.titre; let boutons = [], zone = element(), texte = '', aide = ''; const cl = l => { const e = l.find(x => x.onclick); e && e.onclick(); };
    const c = mannequin({age, ou, etapes: 0}); Object.assign(c, {
      vue: async v => { ok(v && v.l && v.c.every(isFinite), ou + ' : vue incomplète'); }, ecris(t) { if (t !== '') phrase(t, ou); texte = t; c.etapes++; }, aide(t) { aide = t; phrase(t, ou + ' aide'); }, sansAide() { aide = ''; }, dis: async t => phrase(t, ou), bravo: async t => { if (t) phrase(t, ou); texte = t || texte; c.dernier = t; }, suite: async () => {}, pause: async () => {}, points(n, t) { ok(n <= t, ou + ' : compteur ' + n + '/' + t); }, rappel: () => () => {}, fin() {}, eclats() {}, pointe() {}, cotes() {}, image: () => 'x',
      anime: async (s, f) => { ok(s > 0 && s < 6, ou + ' : animation de ' + s + ' s'); f(0.5); f(1); }, sansOutils() { boutons = []; zone = element(); }, zone: () => zone, outil(t, cls, s) { if (t) phrase(t, ou + ' bouton'); if (s) signe(s, ou); const b = element(t); boutons.push(b); return b; },
      async touche(o) {
        if (o.txt) { phrase(o.txt, ou); texte = o.txt; } c.etapes++; const cles = Object.keys(o.parmi), bons = [].concat(o.bon); ok(bons.length === 1 && o.parmi[bons[0]], ou + ' : « ' + bons + ' » n’est pas dans la scène'); ok(cles.length >= 2 || /dernier/.test(o.txt), ou + ' : rien d’autre à toucher'); for (const k of cles) { ok(o.parmi[k], ou + ' : ' + k + ' absent de la scène'); if (!bons.includes(k)) phrase((o.aides && o.aides[k]) || o.aide, ou + ', aide de ' + k); }
        if (/Et après \?$/.test(o.txt || '')) c.suite_ = o.txt.replace(/… Et après \?$/, '').toLowerCase().split(', '); if (o.oui) await c.bravo(o.oui); return bons[0];
      },
      async choix(o) {
        phrase(o.txt, ou + ' question'); c.etapes++; const l = o.options, bon = l.filter(p => p.ok); if (calcule && bon[0]) reglages.push([o.txt, bon[0].l || bon[0].nom]); ok(l.length >= 2 && l.length <= 4, ou + ' : ' + l.length + ' réponses à « ' + o.txt + ' »'); ok(bon.length === 1, ou + ' : ' + bon.length + ' bonne(s) réponse(s) à « ' + o.txt + ' »'); ok(new Set(l.map(p => JSON.stringify(p.l || p.s || p.im))).size === l.length, ou + ' : deux réponses identiques à « ' + o.txt + ' »');
        for (const p of l) { phrase(p.l || p.nom, ou + ' réponse'); if (p.s && !/^base/.test(p.s)) signe(p.s, ou); if (p.im) ok(modeles.has(p.im) || new RegExp('\\b' + p.im + '\\b').test(scenes + monde + jeu), ou + ' : image ' + p.im); if (!p.ok) { phrase(p.aide, ou + ', aide de « ' + (p.l || p.nom) + ' »'); ok(p.aide !== (bon[0] && bon[0].aide), ou + ' : aide'); } }
        if (bon[0] && bon[0].l) ok(!/esclave/i.test(bon[0].l), ou + ' : une bonne réponse parle d’esclaves'); if (o.signes) ok(String(o.signes) === bon[0].l.replace(/\D/g, ''), ou + ' : la porte montre ' + o.signes); const q = o.txt; if (o.fait) await o.fait(); await c.bravo((bon[0] && bon[0].oui) || o.oui); if (/quel nombre/i.test(q)) { const n = (o.oui.match(/(\d) (fleurs? de lotus|cordes?|anses?|bâtons?)/g) || []).reduce((a, x) => a + +x[0] * (/lotus/.test(x) ? 1000 : /corde/.test(x) ? 100 : /anse/.test(x) ? 10 : 1), 0); if (n) ok(String(n) === bon[0].l.replace(/\D/g, ''), ou + ' : le détail fait ' + n + ', pas ' + bon[0].l); }
      },
      async libre(o) { phrase(o.txt, ou); c.etapes++; ok(o.options.length >= 2 && o.options.every(p => p.ok === undefined && p.aide === undefined), ou + ' : un avis n’est ni juste ni faux'); o.options.forEach(p => { phrase(p.l, ou); phrase(p.oui, ou); }); return o.options[essai % o.options.length]; },
      async regle(o) {
        phrase(o.txt, ou); phrase(o.nom, ou); texte = o.txt; c.etapes++; reglages.push([o.txt, o.bon]); ok(o.val !== o.bon && o.bon < o.max && (o.bon - o.min) % o.pas === 0 && (o.val - o.min) % o.pas === 0, ou + ' : la bonne valeur n’est pas sur le curseur');
        for (let v = o.min; v <= o.max; v += o.pas) { phrase(o.dit(v), ou); o.bouge(v); if (v !== o.bon) phrase((v < o.bon ? o.moins : o.plus)(v), ou + ', à ' + v); } await c.bravo(o.oui);
      },
      async lignes(o) {
        phrase(o.txt, ou); c.etapes++; let justes = 0; for (let k = 0; k < 2 ** o.l.length; k++) { const p = o.l.filter((_, i) => k >> i & 1), s = p.reduce((a, n) => a + n, 0); o.bouge(p); if (s === o.but) justes++; else phrase(o.aide(s, p), ou + ', aide pour ' + p); } o.l.forEach(n => phrase(o.dit(n), ou)); ok(justes === 1, ou + ' : ' + justes + ' façons de cocher les lignes'); reglages.push([o.txt, o.but]); await c.bravo(o.oui);
      },
      async ordre(o) { phrase(o.txt, ou); c.etapes++; ok(o.suite.length >= 3 && new Set(o.suite.map(p => p.l)).size === o.suite.length, ou + ' : étapes en double'); o.suite.forEach((p, i) => { phrase(p.l, ou); if (p.s) signe(p.s, ou); if (i < o.suite.length - 1) phrase(o.aide(i, i + 1), ou + ', aide de l’étape ' + (i + 1)); if (o.fait) o.fait(i); }); await c.bravo(o.oui); },
      /* les étapes qui attendent un geste : on essaie d'abord de se tromper, puis on réussit */
      async att(p) {
        let fait = false; p = Promise.resolve(p); p.then(() => { fait = true; }, e => { fait = true; ok(false, ou + ' : ' + e.message); }); const tic = async () => { for (let i = 0; i < 30; i++) await null; }; await tic(); if (fait) return p;
        const refuse = async (f, quoi) => { aide = ''; f(); await tic(); ok(!fait, ou + ' : ' + quoi + ' est accepté'); ok(aide, ou + ' : ' + quoi + ', sans explication'); }, nom = t => boutons.find(b => b.textContent === t);
        if (/bateau/.test(m.titre)) return;                    // la navigation se joue dans le vrai jeu
        if (nom('C’est bon !')) { const r = curseur, b = nom('C’est bon !'); for (const v of [0, 25, 100, 80]) { r.value = v; r.oninput(); await refuse(() => b.onclick(), 'une crue à ' + v + ' %'); } let bons = 0; r.value = 50; r.oninput(); b.onclick(); }
        else if (nom('Tirer !')) { const t = nom('Tirer !'), v = nom('Verser'), s = nom('Sable sec'); for (let n = 0; n <= 2; n++) { await refuse(() => t.onclick(), n + ' dose(s) d’eau'); v.onclick(); await tic(); } for (let i = 0; i < 6; i++) v.onclick(); await refuse(() => t.onclick(), 'trop d’eau'); s.onclick(); for (let i = 0; i < 4; i++) v.onclick(); t.onclick(); }
        else if (nom('Vérifier')) { const v = nom('Vérifier'), n = +(v.dataset.nombre || texte.replace(/\D/g, '')), b = s => boutons.find(x => x.dataset.signe === s); ok(n > 0 && enSignes(n).length <= 27 && (!calcule || reglages.push([texte, n])), ou + ' : nombre à écrire « ' + texte + ' »'); await refuse(() => v.onclick(), 'une feuille vide'); b('baton').onclick(); await refuse(() => v.onclick(), '1 au lieu de ' + n); nom('Effacer').onclick(); for (const s of melange(enSignes(n))) b(s).onclick(); v.onclick(); }
        else if (nom('Ouvrir la pyramide')) nom('Ouvrir la pyramide').onclick();
        else if (zone.enfants.length === 1 && /clavier/.test(zone.enfants[0].className)) { const k = zone.enfants[0].enfants, okB = k.find(b => b.textContent === 'OK'); ok(k.filter(b => b.dataset.lettre).length === 26, ou + ' : il manque des touches'); await refuse(() => okB.onclick(), 'un prénom vide'); for (const a of prenom) k.find(b => b.dataset.lettre === a).onclick(); okB.onclick(); }
        else if (zone.enfants.length === 2) { const [A, K] = zone.enfants.map(g => g.enfants); let n = 0; for (const a of A) for (const k of K) { if (fait) break; aide = ''; a.onclick(); k.onclick(); await tic(); n++; if (!fait) ok(aide, ou + ' : mauvaise case sans explication'); } ok(fait, ou + ' : aucune case du carnet n’est la bonne'); }
        await tic(); if (!ok(fait, ou + ' : un geste attendu n’aboutit pas après « ' + texte + ' »')) throw new Error('bloquée'); return p;
      }
    });
    return c;
  }
  // le curseur de la crue : la zone rend toujours le même
  let curseur = element(); { const vrai = element; element = function (t) { const e = vrai(t); e.querySelector = s => s === 'input' ? curseur : vrai(); return e; }; }

  const PRENOMS = ['ANOUK', 'MAX', 'BCDEFGHIJKLM', 'NOPQRSTUVWXY', 'ZOE', 'ALICE', 'EVE', 'II'];
  for (const age of SERIES) for (const [i, m] of MARCHES[age].entries()) {
    const ou = 'marche ' + age + ', mission ' + (i + 1); phrase(m.titre, ou); phrase(m.bravo, ou); phrase(m.retenir, ou); ok(m.s || m.im, ou + ' : sans image'); if (m.s) signe(m.s, ou);
    for (const [essai, prenom] of (/prénom/.test(m.titre) ? PRENOMS : PRENOMS.slice(0, 4)).entries()) { Mvrai(); M.table = groupe(); curseur = element(); const c = course(age, m, prenom, essai); try { await m.joue(c); ok(c.etapes >= 2 || /labyrinthe|bateau/i.test(m.titre), ou + ' : mission vide'); } catch (e) { ok(false, ou + ' (' + m.titre + ') : ' + (e.stack || e).split('\n').slice(0, 3).join(' ')); } }
  }

  /* ───── 6. la frise : la suite visible n'a qu'une continuation, et c'est celle qu'on attend ───── */
  { let n = 0; const m = MISSIONS[4][3]; Mvrai(); const c = course(4, m), b = c.bravo; c.bravo = async t => { await b(t); if (!c.suite_) return; const l = c.suite_; let p = 1; while (p < l.length && l.some((x, i) => i >= p && x !== l[i - p])) p++; ok(p < l.length, 'frise : le motif ne se répète pas dans « ' + l.join(', ') + ' »'); ok(t === 'Oui ! Après, c’est ' + l[l.length - p] + '.', 'frise : après « ' + l.join(', ') + ' » viendrait ' + l[l.length - p] + ', le jeu dit « ' + t + ' »'); n++; c.suite_ = null; }; await m.joue(c); ok(n === 4, 'frise : ' + n + ' suites contrôlées'); }

  /* ───── 7. les faits à ne pas perdre ───── */
  const B = MISSIONS[7][3]; ok(/ouvriers égyptiens/.test(B.retenir), 'bâtisseurs : les ouvriers égyptiens ne sont plus dans « à retenir »'); for (const t of tous) if (/esclave/i.test(t)) ok(/^Des foules d’esclaves$/.test(t), 'les esclaves apparaissent dans « ' + t + ' »');
  ok(tous.some(t => t === 'On ne le sait pas encore avec certitude'), 'rampes : l’incertitude a disparu'); ok(plans.length > 0, 'labyrinthes non contrôlés');
  /* ───── 8. la série difficile : chaque réponse recalculée ici ───── */
  const CALCULS = [[/6 places/, 6 - 4], [/7 blocs. Il en faut 10/, 10 - 7], [/Deux rangées de 5/, 2 * 5], [/15 blocs/, 15 / 5], [/8 pains et 4/, 8 / 4], [/15 pains et 3/, 15 / 3], [/7 pains et 3/, Math.floor(7 / 3)], [/Il reste 1 pain pour 3/, 'Je le coupe en ' + 3 + ' parts pareilles'], [/^Écris 14/, 14], [/^Écris 25/, 25], [/Voici 10 bâtons/, 'une anse'], [/Quel avis cette raison/, null], [/Un fait se vérifie/, 'La pierre est arrivée à Londres en 1802'], [/Quelle raison peut-il/, null],
    [/^Quel est ce nombre/, null], [/24 305/, 24305], [/999/, 27], [/130 020/, 130020], [/8 et 6 font 14/, null], [/178 plus 256/, 178 + 256], [/n’a que 3 bâtons/, null], [/503 moins 128/, 503 - 128], [/243 par 10/, 2430], [/Et 8 fois/, 8 * 24], [/13 fois 24\. Coche/, 13], [/font 13 fois 24/, 13 * 24], [/22 fois 15\. Coche/, 22], [/font 22 fois 15/, 22 * 15],
    [/2 pains en deux/, 'Un quart de pain'], [/une bouche/, 'Un quart'], [/6 pains entre 10/, 10 / 2], [/dernier pain/, 'Un demi plus un dixième'], [/Quelle équipe/, 3 / 4 > 6 / 10 ? 'Celle des 3 pains pour 4' : ''], [/barre jaune/, 280], [/52,4/, Math.round(280 * .524)], [/Chaque côté mesure 230/, 4 * 230], [/7 paumes de montée/, 7 * 220 / 280],
    [/ombre du bâton touche/, Math.round(Math.atan(1) * 180 / Math.PI)], [/32 mètres du pied/, 115 + 32], [/obélisque/, 40 / 2], [/au même moment/, null], [/172 hommes pour/, Math.round(58000 / 172 / 10) * 10], [/2 500 kilos/, Math.ceil(2500 / 340)], [/2 300 000/, 2300000 / 20], [/115 000 blocs en/, Math.round(115000 / 365)], [/3 saisons/, 3 * 4 * 30 + 5], [/30 jours, trop tôt/, 30 * 4], [/De qui Cléopâtre/, 2050 < 4600 - 2050 ? 'De nous' : '']];
  const connus = new Set(); for (const [t, r] of reglages) { const k = CALCULS.findIndex(x => x[0].test(t)); if (!ok(k >= 0, 'calculs : « ' + t + ' » n’est pas recalculé')) continue; connus.add(k); const v = CALCULS[k][1]; if (v !== null) ok(typeof v === 'number' ? (typeof r === 'number' ? r : +r.replace(/[^\d,]/g, '').replace(',', '.')) === v : r === v, 'calculs : « ' + t + ' » : le jeu dit ' + r + ', le calcul ' + v); }
  ok(connus.size === CALCULS.length, 'série difficile : des calculs ne servent plus : ' + CALCULS.filter((_, i) => !connus.has(i)).map(x => x[0])); ok(Math.abs(280 / 440 - 147 / 230) < .005, 'pyramide : coudées et mètres ne vont pas ensemble');
  // aux premières marches, tout ce qui s'affiche est dit à voix haute
  for (const f of ['ecris', 'aide']) ok(new RegExp('^  ' + f + '\\(t.*if \\(this\\.age <= DITE\\) dire\\(t\\)', 'm').test(jeu), 'premières marches : ' + f + '() ne parle plus');
  console.log(faits + ' contrôles, ' + textes + ' textes relus, ' + (rates ? rates + ' échec(s)' : 'tout est bon')); process.exit(rates ? 1 : 0);
})().catch(e => { console.error(e); process.exit(1); });
