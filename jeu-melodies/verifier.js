#!/usr/bin/env node
// node verifier.js [tirages] : relit donnees.js, dessins.js et jeu.js et contrôle toute la musique du jeu, sur des centaines de tirages.
// Chaque défi a une seule bonne réponse (recalculée ici, sans croire le champ « bon »), les notes sont dans la gamme annoncée,
// et les écarts sont assez grands pour des oreilles de 4 ans : hauteur, force, vitesse.
'use strict';
var fs = require('fs'), path = require('path');
var M = require('./grands.js'), S = require('./sons.js');
global.window = {}; require('./dessins.js'); var D = global.window.Dessins;
var TIRAGES = +(process.argv[2] || 600), echecs = [], faits = 0;
function ok(v, quoi) { faits++; if (!v) { if (echecs.length < 40) console.log('  ✗ ' + quoi); echecs.push(quoi); } return v; }
function titre(s) { console.log(s); }
function hauteurs(a) { return a.filter(function (n) { return n.m !== null; }).map(function (n) { return n.m; }); }
function moy(a) { var h = hauteurs(a); return h.reduce(function (s, x) { return s + x; }, 0) / h.length; }
function classe(m) { return ((m % 12) + 12) % 12; }
function memes(a, b) { return JSON.stringify(a.map(function (n) { return [n.m, n.d]; })) === JSON.stringify(b.map(function (n) { return [n.m, n.d]; })); }
var MAJ = [0, 2, 4, 5, 7, 9, 11], MIN = [0, 2, 3, 5, 7, 8, 11], PENTA = [0, 2, 4, 7, 9];
function dans(a, gamme, ton) { return hauteurs(a).every(function (m) { return gamme.indexOf(classe(m - (ton || 0))) >= 0; }); }
function sens(a) { var h = hauteurs(a), m = 0, d = 0; h.forEach(function (x, i) { if (i) { if (x > h[i - 1]) m++; if (x < h[i - 1]) d++; } }); return m && !d ? 'monte' : d && !m ? 'descend' : '?'; }
// la série difficile : les intervalles se comptent sur les sept notes blanches, les accords en demi-tons, sans croire donnees ni grands
var BLANCHES = [0, 2, 4, 5, 7, 9, 11], NOMBRE = { seconde: 2, tierce: 3, quarte: 4, quinte: 5, octave: 8 };
function rang(m) { return Math.floor(m / 12) * 7 + BLANCHES.indexOf(classe(m)); }
function pas(a, b) { return Math.abs(rang(a) - rang(b)) + 1; }
function couleur(h) { var s = h.slice().sort(function (a, b) { return a - b; }), a = s[1] - s[0], b = s[2] - s[1]; return a === 4 && b === 3 ? 'majeur' : a === 3 && b === 4 ? 'mineur' : '?'; }
function nommables(a, ou) { hauteurs(a).forEach(function (z) { ok(M.nom(z), ou + ' : note sans nom ' + z); }); }
function uneSeule(m, test, ou) { var b = m.options.map(test); ok(b.filter(Boolean).length === 1, ou + ' : ' + b.filter(Boolean).length + ' bonnes réponses'); ok(b[m.bon], ou + ' : la réponse annoncée n’est pas la bonne'); }

titre('Notes, gammes et airs');
ok(M.midi('do') === 72 && M.midi('la-') === 69 && Math.abs(S.freq(69) - 440) < 1e-9, 'le la n’est pas à 440 Hz');
ok(M.GAMMES.penta.notes.every(function (m) { return PENTA.indexOf(classe(m)) >= 0; }), 'la gamme des petits n’est pas pentatonique');
ok(M.GAMMES.majeur.notes.map(classe).join() === '0,2,4,5,7,9,11,0', 'la gamme majeure est fausse');
// pentatonique : aucune paire de notes à un demi-ton ni à un triton, donc rien ne peut frotter ; et l'accompagnement non plus
var graves = []; Object.keys(M.ACCOMP).forEach(function (k) { M.ACCOMP[k].pas.forEach(function (p) { graves = graves.concat(p[0]); ok(p[1] + p[2] <= 4, 'accompagnement ' + k + ' : trop long'); }); });
M.GAMMES.penta.notes.concat(graves).forEach(function (a) { M.GAMMES.penta.notes.concat(graves).forEach(function (b) { var e = classe(a - b); ok(e !== 1 && e !== 11 && e !== 6, 'l’atelier des petits peut frotter : ' + M.nom(a) + ' et ' + M.nom(b)); }); });
Object.keys(M.AIRS).forEach(function (k) { var x = M.AIRS[k]; ['notes', 'A', 'B'].forEach(function (p) { if (x[p]) { ok(dans(x[p], MAJ), k + ' : note hors de do majeur'); ok(M.duree(x[p]) % 4 === 0, k + ' ' + p + ' : mesures incomplètes (' + M.duree(x[p]) + ' temps)'); } }); ok(/tradition|1824/.test(x.origine), k + ' : origine non précisée'); });
var R = M.RITOURNELLE; ok(M.duree(R.notes) === M.duree(R.basse) && M.duree(R.notes) % 3 === 0, 'la ritournelle et sa basse n’ont pas la même longueur'); ok(dans(R.notes, MAJ) && classe(R.notes[R.notes.length - 1].m) === 0, 'la ritournelle ne finit pas à la maison');
[6, 8].forEach(function (t) { var avant = -1, n, c; for (n = 0; n <= t; n++) { c = R.notes.filter(function (_, i) { return M.presente(i, n, t); }).length; ok(c >= 5 && c >= avant, 'la ritournelle ne se complète pas'); avant = c; } ok(avant === R.notes.length, 'la boîte réparée ne joue pas toutes ses notes'); });
M.CHANSONS.forEach(function (c, i) { ok(dans(c.A, MAJ) && dans(c.B, MAJ) && M.duree(c.A) === 8 && M.duree(c.B) === 8, 'chanson ' + i + ' mal formée'); ok(Math.abs(moy(c.A) - moy(c.B)) >= 2, 'chanson ' + i + ' : couplet et refrain trop semblables'); });

titre('Activités, dessins et textes');
[4, 7, 9].forEach(function (a) {
  var c = M.compte(a), p = c.map(function (x) { return x.piece; });
  ok(c.length === (a === 4 ? 6 : 8), a + ' ans : nombre d’activités'); ok(new Set(p).size === p.length, a + ' ans : une pièce est gagnée deux fois');
  ok(M.ACTIVITES[a].some(function (x) { return x.id === 'atelier'; }), a + ' ans : pas d’atelier');
  M.ACTIVITES[a].forEach(function (x) { ok(x.nom.length <= 26, 'nom trop long : ' + x.nom); if (x.piece) ok(M.PIECES[x.piece] && D.I[x.piece], 'pièce sans nom ou sans dessin : ' + x.piece); });
  ok(M.GRADES[a][M.GRADES[a].length - 1][0] === c.length, a + ' ans : le dernier grade n’est pas pour la boîte réparée');
});
Object.keys(D.I).forEach(function (n) { var s = D.un(n); ok(/^<svg/.test(s) && !/undefined|NaN/.test(s), 'dessin abîmé : ' + n); });
['', 'joie', 'oups', 'ecoute'].forEach(function (h) { ok(!/undefined|NaN/.test(D.picot(h) + D.tete(h)), 'Picot abîmé : ' + h); });
var tout = {}; Object.keys(M.PIECES).forEach(function (p) { tout[p] = 1; ok((D.boite({}).match(/creux/g) || []).length > 5, 'la boîte vide n’a pas de creux'); var o = {}; o[p] = 1; ok(D.boite(o).indexOf('pc-' + p) > 0, 'la pièce n’apparaît pas : ' + p); }); ok(D.boite(tout).indexOf('creux') < 0, 'la boîte complète a encore des creux');
['donnees.js', 'grands.js', 'dessins.js', 'jeu.js', 'index.html', 'style.css', 'sons.js'].forEach(function (f) { var t = fs.readFileSync(path.join(__dirname, f), 'utf8'); ok(!/[\u{1F000}-\u{1FAFF}\u{2600}-\u{27BF}]/u.test(t.replace(/[♭♯]/g, '')), f + ' : un emoji s’est glissé'); });
var html = fs.readFileSync(path.join(__dirname, 'index.html'), 'utf8'); ok(/href="\.\.\/jeux\/"/.test(html) && /cartes\/paquet\.js/.test(html) && /lang="fr"/.test(html), 'index.html : lien retour, cartes ou langue');

titre('Les manches, ' + TIRAGES + ' tirages par activité');
var vus = {};
function manche(m, age, ou, x) {
  ok(typeof m.dit === 'string' && (m.t === 'atelier' || m.dit.length > 10) && m.dit.length <= 140, ou + ' : consigne absente ou trop longue (' + m.dit.length + ')');
  if (m.t !== 'atelier') ok(m.apres && m.apres.length <= 110, ou + ' : félicitation absente ou trop longue');
  ok(!/ [?!:;»]|« /.test(m.dit + (m.apres || '') + (m.aide || '')), ou + ' : espace insécable manquante « ' + m.dit + ' »');
  if (m.timbre) ok(S.TIMBRES[m.timbre], ou + ' : timbre inconnu ' + m.timbre);
  if (m.options && m.options[0].img) m.options.forEach(function (o) { ok(D.I[o.img], ou + ' : image absente ' + o.img); });
  if (m.guide) ok(D.I[m.guide], ou + ' : image absente ' + m.guide);
  if (m.t === 'etages') { var h = moy(m.air); ok(h >= 82 || h <= 58, ou + ' : hauteur ambiguë ' + h); ok((h > 70 ? 'haut' : 'bas') === m.bon, ou + ' : mauvais étage'); ok(Math.max.apply(null, hauteurs(m.air)) - Math.min.apply(null, hauteurs(m.air)) <= 4, ou + ' : motif trop étendu'); return; }
  if (m.t === 'choix') {
    ok(m.bon >= 0 && m.bon < m.options.length, ou + ' : réponse hors liste');
    if (m.vue === 'chat') { ok(m.vol === M.FORT || m.vol === M.DOUX, ou + ' : force'); uneSeule(m, function (o) { return o.txt === (m.vol > 0.5 ? 'fort' : 'doux'); }, ou); }
    else if (m.vue === 'danse') { ok(m.bpm >= 180 || m.bpm <= 80, ou + ' : vitesse ambiguë'); uneSeule(m, function (o) { return o.txt === (m.bpm > 120 ? 'vite' : 'lentement'); }, ou); }
    else if (m.vue === 'deux') { var a = M.regler(m.air, m.un), b = M.regler(m.air, m.deux), dv = b.bpm / a.bpm, dh = moy(b.air) - moy(a.air); ok((Math.abs(Math.log2(dv)) > 0.9) !== (Math.abs(dh) >= 12), ou + ' : il faut un seul changement, bien net'); uneSeule(m, function (o) { return { 'plus vite': dv > 1.8, 'plus lent': dv < 0.6, 'plus aigu': dh >= 12, 'plus grave': dh <= -12 }[o.txt]; }, ou); }
    else if (m.quoi === 'intervalle') { var z = hauteurs(m.air); ok(z.length === 2 && dans(m.air, MAJ) && Math.abs(z[0] - z[1]) !== 6, ou + ' : intervalle'); ok(m.basse.map(function (n) { return n.m; }).join() === z.join(), ou + ' : le son d’ensemble'); uneSeule(m, function (o) { return NOMBRE[o.txt] === pas(z[0], z[1]); }, ou); }
    else if (m.quoi === 'accord') { var q = hauteurs(m.air); nommables(m.air, ou); ok(couleur(q) !== '?' && couleur(m.basse.map(function (n) { return n.m; })) === couleur(q), ou + ' : accord'); uneSeule(m, function (o) { return o.txt === couleur(q); }, ou); ok(new RegExp(couleur(q)).test(m.apres), ou + ' : explication'); }
    else if (m.ton) { var der = m.air[m.air.length - 1].m, f = classe(der - m.ton); ok(m.air[0].m === m.ton || classe(m.air[0].m - m.ton) === 7, ou + ' : départ étrange'); ok(f === 0 || f === 2 || f === 11, ou + ' : fin ambiguë'); ok(dans(m.air, MAJ, m.ton), ou + ' : hors gamme'); uneSeule(m, function (o) { return /rentrée/.test(o.txt) === (f === 0); }, ou); }
    else { var s = sens(m.air), g = hauteurs(m.air); ok(s !== '?', ou + ' : ni montée ni descente franche'); ok(Math.abs(g[0] - g[g.length - 1]) >= 7, ou + ' : pente trop faible'); ok(dans(m.air, PENTA), ou + ' : hors gamme'); uneSeule(m, function (o) { return o.txt === (s === 'monte' ? 'ça monte' : 'ça descend'); }, ou); }
    return;
  }
  if (m.t === 'ecoute') {
    var O = m.options, A = O.map(function (o) { return o.air; });
    if (m.quoi === 'aigu' || m.quoi === 'grave') { ok(Math.abs(moy(A[0]) - moy(A[1])) >= 9, ou + ' : écart trop petit pour 4 ans'); uneSeule(m, function (o, i) { var d = moy(A[i]) - moy(A[1 - i]); return m.quoi === 'aigu' ? d > 0 : d < 0; }, ou); }
    else if (m.quoi === 'fort' || m.quoi === 'doux') { var db = 20 * Math.log10(Math.max(O[0].vol, O[1].vol) / Math.min(O[0].vol, O[1].vol)); ok(db >= 12, ou + ' : écart de force trop petit'); ok(memes(A[0], A[1]), ou + ' : la mélodie devrait être la même'); uneSeule(m, function (o, i) { return m.quoi === 'fort' ? o.vol > O[1 - i].vol : o.vol < O[1 - i].vol; }, ou); }
    else if (m.quoi === 'vite') { ok(Math.max(O[0].bpm, O[1].bpm) / Math.min(O[0].bpm, O[1].bpm) >= 1.9, ou + ' : vitesses trop proches'); uneSeule(m, function (o, i) { return o.bpm > O[1 - i].bpm; }, ou); }
    else if (m.quoi === 'descend') uneSeule(m, function (o) { return sens(o.air) === 'descend'; }, ou);
    else if (m.quoi === 'reponse') { var k = m.question.length > 10 ? 6 : 4; ok(classe(m.question[m.question.length - 1].m) !== 0, ou + ' : la question est déjà rentrée'); A.forEach(function (z) { ok(M.duree(z) === M.duree(m.question) && dans(z, MAJ), ou + ' : réponse mal formée'); }); uneSeule(m, function (o) { return memes(o.air.slice(0, k), m.question.slice(0, k)) && classe(o.air[o.air.length - 1].m) === 0; }, ou); m.options.forEach(function (o, i) { if (i !== m.bon) ok(m.aides[m.sortes[i]], ou + ' : pas d’explication'); }); }
    else if (m.quoi === 'transpose') { var ecarts = function (a) { return hauteurs(a).map(function (x) { return x - a[0].m; }).join(); }; A.forEach(function (a) { nommables(a, ou); ok(M.duree(a) === M.duree(m.question) && a[0].m !== m.question[0].m, ou + ' : réponse mal formée'); }); ok(new Set(A.map(ecarts)).size === A.length, ou + ' : deux réponses pareilles'); uneSeule(m, function (o) { return ecarts(o.air) === ecarts(m.question); }, ou); ok((A[m.bon][0].m > m.question[0].m) === /plus aigu/.test(m.apres), ou + ' : sens'); O.forEach(function (o, i) { if (i !== m.bon) ok(m.aides[m.sortes[i]], ou + ' : pas d’explication'); }); }
    else if (m.quoi === 'mode') { ok(!memes(A[0], A[1]) && dans(A[0], MAJ) && dans(A[1], MIN), ou + ' : majeur et mineur'); ok(!m.guide, ou + ' : l’image donne la réponse'); uneSeule(m, function (o) { return memes(o.air, m.mystere.air); }, ou); }
    else if (m.quoi === 'basse') uneSeule(m, function (o) { return !!o.basse; }, ou);
    else ok(false, ou + ' : question inconnue ' + m.quoi);
    return;
  }
  if (m.t === 'peigne') {
    ok(new Set(m.lames).size === m.lames.length && m.lames.length <= 8, ou + ' : lames'); m.air.forEach(function (n) { ok(m.lames.indexOf(n.m) >= 0, ou + ' : note injouable'); });
    if (m.vue === 'escalier') { ok(sens(m.air) === 'monte', ou + ' : ça ne monte pas'); m.air.forEach(function (n, i) { if (i) ok(n.m - m.air[i - 1].m >= 5, ou + ' : lames trop proches pour 4 ans'); }); ok(sens(m.lames.map(function (z) { return { m: z }; })) === '?', ou + ' : lames déjà rangées'); }
    else { if (m.envers) ok(hauteurs(m.modele).reverse().join() === hauteurs(m.air).join() && hauteurs(m.modele).join() !== hauteurs(m.air).join(), ou + ' : l’envers'); ok(dans(m.air, MAJ), ou + ' : hors gamme'); ok(m.air.length >= 3 && m.air.length <= 7, ou + ' : longueur'); hauteurs(m.air).forEach(function (z, i, h) { if (i) ok(Math.abs(z - h[i - 1]) <= 7, ou + ' : saut trop grand'); }); }
    return;
  }
  if (m.t === 'paires') { var c = {}; m.tiroirs.forEach(function (t) { c[t] = (c[t] || 0) + 1; }); ok(Object.keys(c).length === m.sons.length && Object.keys(c).every(function (t) { return c[t] === 2; }), ou + ' : il faut des paires'); m.sons.forEach(function (a, i) { m.sons.forEach(function (b, j) { if (i < j) ok(Math.max.apply(null, a.air.map(function (n, q) { return Math.abs(n.m - b.air[q].m); })) >= 7 || a.timbre !== b.timbre, ou + ' : deux sons trop semblables'); }); }); return; }
  if (m.t === 'manivelle') { ok(m.but === 'lent' || m.but === 'vite', ou + ' : but'); return; }
  if (m.t === 'bulles') { ok(m.notes.length >= (m.modele ? 4 : 5) && m.n >= 4, ou + ' : bulles'); if (age === 4) ok(m.notes.every(function (z) { return PENTA.indexOf(classe(z)) >= 0; }), ou + ' : peut sonner faux'); if (m.modele) { ok(m.modele.length === m.n && m.modele.every(function (n) { return m.notes.indexOf(n.m) >= 0; }) && dans(m.modele, MAJ), ou + ' : dictée injouable'); hauteurs(m.modele).forEach(function (z, i, h) { if (i) ok(z !== h[i - 1] && Math.abs(z - h[i - 1]) <= 5, ou + ' : saut'); }); } else if (m.regle) ok(m.notes.some(function (z) { return classe(z - m.ton) === 0; }) && classe(m.question[m.question.length - 1].m - m.ton) !== 0, ou + ' : la maison est introuvable'); return; }
  if (m.t === 'intrus') { var dif = []; m.air.forEach(function (n, i) { if (n.m !== m.copie[i].m) dif.push(i); ok(n.d === m.copie[i].d, ou + ' : durée changée'); }); ok(m.air.length === m.copie.length && dif.length === 1 && dif[0] === m.bon, ou + ' : ' + dif.length + ' notes changées'); ok(Math.abs(m.air[m.bon].m - m.copie[m.bon].m) >= (m.fin ? 1 : 3), ou + ' : changement trop petit'); nommables(m.copie, ou); if (m.fin) ok(/demi-ton/.test(m.apres) === (Math.abs(m.air[m.bon].m - m.copie[m.bon].m) === 1) && Math.abs(m.air[m.bon].m - m.copie[m.bon].m) <= 2, ou + ' : ton ou demi-ton'); ok(m.fin || dans(m.copie, MAJ), ou + ' : hors gamme'); ok((m.copie[m.bon].m > m.air[m.bon].m) === /aiguë/.test(m.apres), ou + ' : explication fausse'); return; }
  if (m.t === 'fin' && m.quoi) {
    var z = hauteurs(m.air), dern = z[z.length - 1]; ok(new Set(m.options.map(classe)).size === 3, ou + ' : options en double'); m.options.forEach(function (x) { ok(M.nom(x), ou + ' : note sans nom'); }); ok(m.options[m.bon] === dern, ou + ' : la fin annoncée');
    if (m.quoi === 'intervalle') ok(m.options.filter(function (x) { return pas(z[0], x) === NOMBRE[m.nomme] && (x < z[0]) === m.descend; }).length === 1 && pas(z[0], dern) === NOMBRE[m.nomme] && Math.abs(z[0] - dern) !== 6, ou + ' : intervalle');
    else ok(m.options.filter(function (x) { var k = couleur([z[0], z[1], x]); return m.quoi === 'quinte' ? k !== '?' : k === (m.clair ? 'majeur' : 'mineur'); }).length === 1 && new RegExp(couleur(z)).test(m.quoi === 'quinte' ? couleur(z) : m.apres), ou + ' : accord');
    return;
  }
  if (m.t === 'fin') { ok(new Set(m.options).size === 3, ou + ' : options en double'); ok(m.air[0].m === m.ton && m.air[m.air.length - 1].m === m.ton, ou + ' : la phrase ne part pas de la maison'); ok(dans(m.air, MAJ, m.ton), ou + ' : hors gamme'); ok(m.options.filter(function (z) { return classe(z - m.ton) === 0; }).length === 1 && m.options[m.bon] === m.ton, ou + ' : une seule maison'); m.options.forEach(function (z) { ok([0, 2, 5, 9, 10, 11].indexOf(classe(z - m.ton)) >= 0, ou + ' : une autre note pourrait aussi finir'); }); return; }
  if (m.t === 'leviers') { if (m.but) ok(['vite', 'clair', 'haut'].every(function (z) { return typeof m.but[z] === 'boolean'; }), ou + ' : modèle'); ok(dans(m.air, MAJ) && dans(M.mineur(m.air), MIN), ou + ' : hors gamme'); return; }
  if (m.t === 'forme') { ok(m.ordre.length >= 2 && m.ordre.indexOf('A') >= 0 && m.ordre.indexOf('B') >= 0, ou + ' : plan'); ok(!memes(m.parties.A, m.parties.B) && (Math.abs(moy(m.parties.A) - moy(m.parties.B)) >= 2 || Math.abs(Math.min.apply(null, hauteurs(m.parties.A)) - Math.min.apply(null, hauteurs(m.parties.B))) >= 5 || Math.abs(m.parties.A[0].m - m.parties.B[0].m) >= 5), ou + ' : parties trop semblables'); return; }
  if (m.t === 'plan') { ok(m.n === 5, ou + ' : plan'); return; }
  if (m.t === 'basse') { ok(m.mesures.length === m.suite.length, ou + ' : mesures'); m.mesures.forEach(function (a, i) { var b = m.choix.filter(function (z) { return a.some(function (n) { return classe(n.m) === classe(M.BASSES[z]); }); }); ok(b.length === 1 && b[0] === m.suite[i], ou + ' : mesure ' + (i + 1) + ', basses possibles : ' + b.join()); ok(M.duree(a) === 4, ou + ' : mesure incomplète'); }); return; }
  if (m.t === 'accomp') { ok(dans(m.air, MAJ), ou + ' : hors gamme'); return; }
  ok(m.t === 'atelier', ou + ' : moteur inconnu ' + m.t);
}
[4, 7, 9].forEach(function (age) {
  M.ACTIVITES[age].forEach(function (x) {
    var g, varie = {};
    for (g = 0; g < TIRAGES; g++) { var l = M.manches(age, x.id, M.hasard(g * 7919 + age)); ok(l.length >= (x.id === 'atelier' ? 1 : 3) && l.length <= 5, age + ' ' + x.id + ' : nombre de manches'); l.forEach(function (m, i) { manche(m, age, age + ' ans ' + x.id + ' manche ' + (i + 1) + ' graine ' + g, x); vus[m.t] = 1; }); varie[JSON.stringify(l)] = 1; }
    if (x.id !== 'atelier' && x.id !== 'bulles') ok(Object.keys(varie).length >= Math.min(8, TIRAGES), age + ' ' + x.id + ' : toujours les mêmes défis');
  });
});
var moteurs = fs.readFileSync(path.join(__dirname, 'jeu.js'), 'utf8'); Object.keys(vus).forEach(function (t) { ok(moteurs.indexOf('T.' + t + ' = function') > 0, 'moteur absent du jeu : ' + t); });

titre('L’atelier');
[4, 7, 9].forEach(function (age) {
  ok(M.airPropre(null, age) === null && M.airPropre({}, age) === null && M.airPropre({ parts: 3 }, age) === null && M.airPropre({ parts: [['x', 99, -4, null, 1.5]] }, age) === null, 'un air abîmé passe');
  for (var g = 0; g < 200; g++) { var v = M.airVide(age); if (age !== 4 && g % 2) v.gamme = 'majeur'; v.parts[0] = M.propose(M.hasard(g), v); var p = M.airPropre(JSON.parse(JSON.stringify(v)), age); ok(p && JSON.stringify(p) === JSON.stringify(v), 'un air gardé ne revient pas pareil'); ok(v.parts[0].length === M.PAS && hauteurs(M.partie(v, 0)).pop() % 12 === 0, 'l’idée de Picot ne rentre pas à la maison'); }
  ok(M.airPropre({ parts: [[1, 2, 3]], gamme: '__proto__', accomp: 'toString', timbre: 'x', tempo: 9 }, age).timbre === 'boite', 'réglages abîmés');
  if (age === 4) ok(M.airPropre({ parts: [[7, 7, 1]], gamme: 'majeur' }, 4).gamme === 'penta', 'à 4 ans, l’atelier doit rester pentatonique');
});
console.log(echecs.length ? '\n' + echecs.length + ' problème(s) sur ' + faits + ' contrôles' : '\nTout est juste : ' + faits + ' contrôles');
process.exit(echecs.length ? 1 : 0);
