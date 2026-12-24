#!/usr/bin/env node
// node verifier.js : contrôle le grand chantier sans navigateur ni WebGL (node 22.7 ou plus récent).
//   – les dix-huit missions ont titre, image, fait à retenir et leur code ; les identifiants, qui servent de clés, sont uniques ;
//   – chaque question a trois réponses différentes, une seule bonne, et une explication pour chaque erreur ;
//   – la voix lit bien les nombres et les unités (« 3 m » et « 3 mètres » se disent pareil) ;
//   – les missions des machines simples sont jouées pour de vrai, sans dessin, en suivant l'aide du jeu : elles doivent aller au bout ;
//   – les nombres affichés sont recalculés ici avec les formules du levier, de la rampe, de la brouette, du moufle et de la grue.
// Les missions où l'on creuse, roule ou vise dans la scène ont besoin du vrai jeu : outils/jouer.mjs, outils/erreurs.mjs.
// Code de sortie 1 au moindre échec.
'use strict';
const fs = require('fs'), path = require('path'), lire = f => fs.readFileSync(path.join(__dirname, f), 'utf8');
const vus = new Set(); let faits = 0, rates = 0;
function ok(v, quoi) { faits++; if (!v) { rates++; if (!vus.has(quoi)) { vus.add(quoi); if (vus.size < 50) console.log('  ✗ ' + quoi); } } return v; }

/* un objet à tout faire : on peut l'appeler, lire et écrire dessus ; il remplace le dessin, les sons et les personnages */
function mannequin() {
  const p = new Proxy(function () {}, {
    get(o, k) { if (k === Symbol.toPrimitive) return () => 0; if (k === Symbol.iterator) return function* () {}; if (k === 'then') return undefined; if (k in o && k !== 'name' && k !== 'length') return o[k]; return (o[k] = mannequin()); },
    set(o, k, v) { Object.defineProperty(o, k, {value: v, writable: true, configurable: true, enumerable: true}); return true; }, apply() { return p; }, construct() { return mannequin(); }
  }); return p;
}

(async () => {
  const {MISSIONS, ENGINS} = await import('./donnees.js'), T = await import('./moteur/three.min.js'), {creerMissions} = await import('./missions.js'), TYPES = creerMissions(), jeu = lire('jeu.js'), html = lire('index.html');

  /* ───── 1. les données ───── */
  const phrase = (t, ou) => { ok(typeof t === 'string' && t.length > 1, ou + ' : texte vide'); t = String(t); ok(!/undefined|NaN|null|\[object/.test(t), ou + ' : « ' + t + ' »'); ok(!/'/.test(t), ou + ' : apostrophe droite dans « ' + t + ' »'); ok(!/ {2}|\s$|^\s/.test(t), ou + ' : espace en trop'); ok(!/\S[!?;»]/.test(t.replace(/[!?…]+[!?]/g, ' !')), ou + ' : espace manquante avant la ponctuation dans « ' + t + ' »'); };
  const images = new Set(); (jeu.match(/^.*portraits.*$/gm) || []).join(' ').replace(/['"](\w+)['"]|(\w+)(?=:)/g, (_, a, b) => images.add(a || b)); const toutJeu = jeu + lire('monde.js');
  for (const age of [4, 7]) {
    ok(MISSIONS[age].length === 9, age + ' ans : neuf missions'); ok(new Set(MISSIONS[age].map(m => m.id)).size === 9, age + ' ans : identifiants en double');
    for (const m of MISSIONS[age]) {
      const ou = age + ':' + m.id; phrase(m.titre, ou + ' titre'); phrase(m.fait, ou + ' fait'); ok(/[.!]$/.test(m.fait), ou + ' : le fait finit par un point'); ok(typeof TYPES[age][m.id] === 'function', ou + ' : la mission n’a pas de code'); ok(new RegExp('\\b' + m.image + '\\b').test(toutJeu), ou + ' : image « ' + m.image + ' » inconnue');
      ok(!!m.quiz === (age === 7), ou + ' : question à 7 ans seulement'); if (!m.quiz) continue; const q = m.quiz; phrase(q.question, ou + ' question'); phrase(q.bravo, ou + ' bravo');
      ok(q.choix.length === 3, ou + ' : trois réponses'); ok(new Set(q.choix.map(c => c.t.toLowerCase())).size === q.choix.length, ou + ' : deux réponses identiques'); ok(q.choix.filter(c => c.ok).length === 1, ou + ' : une seule bonne réponse');
      for (const c of q.choix) { phrase(c.t, ou + ' réponse'); if (!c.ok) phrase(c.aide, ou + ' aide de « ' + c.t + ' »'); }
    }
  }
  for (const k in ENGINS) for (const c of ['nom', 'le', 'role', 'signe']) phrase(ENGINS[k][c], 'engin ' + k + ' ' + c);
  ok(/'chantier-' \+ age \+ '-' \+ m\.id/.test(jeu), 'la raison des paquets de cartes a changé'); ok(/jeu-3d-chantier/.test(jeu), 'la clé de sauvegarde a changé');
  // les identifiants sont des clés déjà enregistrées chez les enfants : ils ne bougent plus
  ok(MISSIONS[4].map(m => m.id).join() === 'engins,creuser,camion,rouleau,beton,murs,ordre,toit,cour', '4 ans : identifiants changés'); ok(MISSIONS[7].map(m => m.id).join() === 'plan,fondations,levier,rampe,roue,aplomb,poulie,contrepoids,grue', '7 ans : identifiants changés');
  for (const [, id] of jeu.matchAll(/\$\('(\w+)'\)/g)) ok(new RegExp('id="' + id + '"').test(html), 'index.html : il manque #' + id);

  /* ───── 2. la voix : on reprend les remplacements écrits dans jeu.js ───── */
  const ligne = (jeu.match(/new SpeechSynthesisUtterance\((t(?:\.replace\(\/.*?\/g, '[^']*'\))+)\)/) || [])[1]; ok(ligne, 'remplacements de la voix introuvables dans jeu.js');
  const voix = ligne ? new Function('t', 'return ' + ligne) : t => t;
  for (const [a, b] of [['3 mètres', '3 mètres'], ['3 m.', '3 mètres.'], ['4 m de corde', '4 mètres de corde'], ['5 tonnes', '5 tonnes'], ['3 t × 6 m', '3 tonnes × 6 mètres'], ['30 cm', '30 centimètres'], ['30 centimètres', '30 centimètres'], ['25 kg', '25 kilos'], ['4 murs', '4 murs'], ['2 tuiles', '2 tuiles']]) ok(voix(a) === b, 'la voix dit « ' + voix(a) + ' » pour « ' + a + ' »');

  /* ───── 3. les missions des machines simples, jouées en suivant l'aide ───── */
  const G = 0.05; let entendus = 0;
  function partie(id, debout) {
    const etat = {fini: 0, erreurs: [], cmds: [], choix: null, texte: '', jauge: null, balance: null}, cmd = {x: 0, y: 0, z: 0, r: 0, action: 0}; let attentes = [], figer = false, f = null, balanceMax = null;
    const entendre = (t, ou) => { entendus++; phrase(t, id + ' ' + ou); ok(!/(mètres|tonnes|kilos)[a-zà-ÿ]/.test(voix(t)), id + ' : la voix dit « ' + voix(t) + ' »'); };
    const M = mannequin(); M.T = T; M.temps = 0; M.sol = {hauteur: () => 0}; M.surSol = (px, py) => ({x: px, y: 0, z: py});
    const ecole = mannequin(); M.ecole = ecole;
    const parc = {}, J = {
      M, E: mannequin(), age: 7, calme: true, sons: mannequin(), cmd, brut: mannequin(), debout, temps: 0, aideActive: false,
      prendre(n) { const o = parc[n] || (parc[n] = mannequin()); for (const k of ['placer', 'voir', 'aller']) o[k] = function (x, z) { if (k === 'placer') { o.x = x; o.z = z; } if (k === 'aller') { o.x = x; o.z = z; o.but = null; } return o; }; o.x = o.z = 0; o.y = 0; o.but = null; o.calme = true; return o; },
      pose: (n, x = 0, y = 0, z = 0) => { const g = new T.Group(); g.position.set(x, y, z); g.name = n; return g; }, ajoute: o => o, garderTrace: o => o, enleve() {}, cadrer() {}, plan() {}, pips(n, t) { ok(n <= t, id + ' : compteur ' + n + '/' + t); }, dire() {},
      consigne(t, dit) { etat.texte = t; entendre(t, 'consigne'); if (dit) entendre(dit, 'consigne dite'); }, aide(t) { entendre(t, 'aide'); }, bien(t) { if (t) entendre(t, 'bravo'); }, erreur(t) { etat.erreurs.push(t); entendre(t, 'erreur'); }, remarque(t) { J.erreur(t); return true; },
      progres() {}, apres(s, g) { attentes.push({t: s, g}); }, figer(o) { figer = o; }, get bloque() { return figer; }, reussir() { etat.fini++; },
      commandes(c) { etat.cmds = c ? Object.keys(c) : []; f = c && c.action && c.action.f; }, choix(l, g) { etat.choix = l ? {l, g} : null; if (l) { ok(new Set(l.map(x => x.id)).size === l.length, id + ' : choix en double'); l.forEach(x => x.t && phrase(x.t, id + ' bouton')); } },
      jauge(q) { etat.jauge = q; if (q) { ok(isFinite(q.v) && q.v >= 0, id + ' : jauge ' + q.v); if (q.limite !== undefined) ok(q.limite > 0 && q.limite < q.max, id + ' : limite hors de la jauge'); phrase(q.texte || 'rien', id + ' jauge'); } }, balance(q) { etat.balance = q; if (q) { ok(q.g <= q.max && q.d <= q.max, id + ' : barre d’équilibre trop longue'); phrase(q.tg, id + ' balance'); phrase(q.td, id + ' balance'); } }
    };
    let m = null; const p = {etat, cmd, J, M, parc, get m() { return m; }, pas(dt = G) { M.temps += dt; J.temps += dt; for (const a of attentes.slice()) if ((a.t -= dt) <= 0) { attentes.splice(attentes.indexOf(a), 1); a.g(); } if (!etat.fini) m.tic(dt); }, agir(c) { for (const k in cmd) cmd[k] = 0; for (const x of [].concat(c || [])) { if (x === 'action') { cmd.action = 1; if (f) f(); } else cmd[x[0]] = x[1] === '+' ? 1 : -1; } } };
    m = TYPES[7][id](J); return p;
  }
  function suivre(p, id, max = 240, arret) {       // rend vrai si la mission finit (ou si l'arrêt demandé arrive)
    let t = 0, avant = ''; while (t < max && !p.etat.fini) {
      const g = p.J.bloque ? null : p.m.guide(); if (arret && arret(p, g)) return true;
      if (!g) p.agir(null); else { if (g.aide) { if (g.aide !== avant) phrase(avant = g.aide, id + ' guide'); }
        if (g.choix !== undefined) { p.agir(null); const c = p.etat.choix; if (ok(c && c.l.some(x => x.id === g.choix), id + ' : le guide demande un choix absent, ' + g.choix)) c.g(g.choix); else return false; }
        else { for (const c of [].concat(g.cmd || [])) ok(p.etat.cmds.includes(c === 'action' ? 'action' : c[0]), id + ' : le guide demande un bouton absent, ' + c); p.agir(g.cmd); } }
      p.pas(); t += G;
    } return !!p.etat.fini;
  }
  const JOUEES = ['levier', 'rampe', 'roue', 'aplomb', 'poulie', 'contrepoids'];
  for (const id of JOUEES) for (const debout of [false, true]) {
    let p, fin = false; try { p = partie(id, debout); fin = suivre(p, id); } catch (e) { ok(false, id + ' : ' + e.stack.split('\n').slice(0, 2).join(' ')); continue; }
    ok(fin, id + (debout ? ' (debout)' : '') + ' : la mission ne finit pas en suivant l’aide — ' + p.etat.texte + ' ' + JSON.stringify(p.m.guide())); ok(p.etat.fini === 1, id + ' : réussite annoncée ' + p.etat.fini + ' fois'); ok(!p.etat.erreurs.length, id + ' : suivre l’aide provoque une erreur — ' + p.etat.erreurs[0]);
  }
  // sans rien faire, on ne gagne pas
  for (const id of JOUEES) { const p = partie(id, false); for (let t = 0; t < 40; t += G) p.pas(); ok(!p.etat.fini, id + ' : gagnée sans rien faire'); }

  /* ───── 4. le contrepoids : chaque nombre de blocs, aux deux premières manches ───── */
  [[3, 10], [3, 16]].forEach(([charge, dist], r) => {
    let bons = 0; for (let n = 0; n <= 8; n++) {
      const p = partie('contrepoids', false); if (r) suivre(p, 'contrepoids', 60, q => /16 mètres/.test(q.etat.texte)); while (p.m.n !== n) p.etat.choix.g(p.m.n < n ? 'plus' : 'moins');
      const b = p.etat.balance; ok(b.d === charge * dist && b.g === 6 * n, 'contrepoids : les barres affichent ' + b.g + ' et ' + b.d); p.agir('action'); p.agir(null); let texte = p.etat.texte; for (let t = 0; t < 14 && !p.etat.erreurs.length && p.etat.texte === texte; t += G) p.pas();
      const tient = Math.abs(charge * dist - 6 * n) <= 12; bons += tient; ok(tient === !p.etat.erreurs.length, 'contrepoids manche ' + (r + 1) + ', ' + n + ' blocs : ' + charge * dist + ' contre ' + 6 * n + ', la grue devrait ' + (tient ? 'tenir' : 'basculer'));
      if (!tient) ok((6 * n < charge * dist ? /en avant/ : /en arrière/).test(p.etat.erreurs[0]), 'contrepoids : mauvais sens de bascule avec ' + n + ' blocs');
    } ok(bons > 0 && bons < 9, 'contrepoids manche ' + (r + 1) + ' : ' + bons + ' réglages bons sur 9');
  });

  /* ───── 5. les jauges : la physique refaite à part, sur ce que lit l'enfant ───── */
  const nombres = s => (s.match(/\d+(?:,\d+)?/g) || []).map(x => +x.replace(',', '.')), F = {
    levier: (n, poids) => poids * n[0] / n[1], rampe: n => n[2] * n[1] / n[0], roue: (n, poids) => /poignées/.test(n.texte) ? poids * n[0] / n[1] : NaN, poulie: (n, poids) => { const v = n[1] / n[0]; return n[0] > 0.8 ? poids / v : NaN; }
  };
  for (const id of ['levier', 'rampe', 'roue', 'poulie']) {
    let compares = 0; const p = partie(id, false); suivre(p, id, 240, q => { const j = q.etat.jauge; if (!j || !j.texte) return false; const n = Object.assign(nombres(j.texte), {texte: j.texte}), poids = +(q.etat.texte.match(/(\d+) kg/) || [])[1], poidsConnu = id === 'rampe' || poids > 0; if (poidsConnu && n.length >= 2 && j.v > 1) { const v = F[id](n, poids); if (!(v > 0)) return false; compares++; ok(Math.abs(j.v - v) < Math.max(2, v * 0.09), id + ' : la jauge montre ' + j.v.toFixed(1) + ' kg, le calcul donne ' + v.toFixed(1) + ' (' + j.texte + ', ' + poids + ' kg)'); } return false; }); ok(compares > 20, id + ' : jauge jamais comparée (' + compares + ')');
  }
  console.log(faits + ' contrôles, ' + entendus + ' textes entendus, ' + (rates ? rates + ' échec(s)' : 'tout est bon')); process.exit(rates ? 1 : 0);
})().catch(e => { console.error(e); process.exit(1); });
