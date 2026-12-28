// node jeu-route/verifier.js : relit toutes les missions du chemin de l'école, aux deux âges, sans navigateur. À chaque question, une
// bonne réponse et une seule, et une explication pour chaque erreur ; les panneaux ont la forme, la couleur et le sens du Code de la
// route ; les numéros d'urgence sont justes ; chaque image demandée existe. Sort avec le code 1 si quelque chose ne passe pas.
'use strict';
var fs = require('fs'), path = require('path'), vm = require('vm');
function lire(f) { return fs.readFileSync(path.join(__dirname, f), 'utf8').replace(/\r/g, ''); }
var bac = {}; vm.createContext(bac); vm.runInContext(lire('dessins.js'), bac); var D = bac.Dessins;
var source = lire('missions.js'), jeu = lire('jeu.js');
var n = 0, soucis = [], questions = 0;
function verif(ok, t) { n++; if (!ok) soucis.push(t); }
function uniques(t) { return new Set(t).size === t.length; }
function texte(t, ou, point) {
  if (typeof t !== 'string' || !t.trim()) { verif(false, ou + ' : texte vide'); return; } var x = t.replace(/<[^<>]+>/g, '').replace(/\u00a0/g, ' ');
  verif(x === x.trim() && !/ {2}|\b(?:undefined|null|NaN)\b|\[object|�|[<>{}\\]|'|\.\.\./.test(x) && !/[^\s!?…][!?;:»]|«\S/.test(x) && (!point || /[.!?…»]$/.test(x)), ou + ' : signe étrange ou point oublié dans « ' + x + ' »');
}
/* lire un bout de code : la fin d'un crochet, ou les morceaux séparés par des virgules, sans se perdre dans les textes */
function fin(s, i) { for (var p = 0, q = ''; i < s.length; i++) { var c = s[i]; if (q) { if (c === '\\') i++; else if (c === q) q = ''; } else if (c === "'" || c === '"') q = c; else if ('([{'.indexOf(c) >= 0) p++; else if (')]}'.indexOf(c) >= 0 && !--p) return i; } return -1; }
function morceaux(s) { var t = [], d = 0; for (var i = 0, p = 0, q = ''; i < s.length; i++) { var c = s[i]; if (q) { if (c === '\\') i++; else if (c === q) q = ''; } else if (c === "'" || c === '"') q = c; else if ('([{'.indexOf(c) >= 0) p++; else if (')]}'.indexOf(c) >= 0) p--; else if (c === ',' && !p) { t.push(s.slice(d, i)); d = i + 1; } } if (s.slice(d).trim()) t.push(s.slice(d)); return t; }
function champ(o, nom) { var m = new RegExp('[{,]\\s*' + nom + ": '((?:[^'\\\\]|\\\\.)*)'").exec(o); return m ? m[1].replace(/\\'/g, "'") : null; }

/* une liste de réponses écrite dans une mission */
function question(liste, ou, sorte) {
  var l = morceaux(liste).map(function (o) { return o.trim(); }), bons = l.filter(function (o) { return /[{,] ?ok: true/.test(o); }); questions++;
  verif(l.length >= 2 && l.length <= 4, ou + ' : ' + l.length + ' réponses'); verif(bons.length === 1, ou + ' : ' + bons.length + ' bonnes réponses au lieu d’une');
  var noms = l.map(function (o) { return champ(o, 'texte') || champ(o, 'label') || champ(o, 'nom') || champ(o, 'l'); }); verif(noms.every(Boolean) && uniques(noms), ou + ' : une réponse sans nom, ou deux pareilles'); noms.forEach(function (x) { if (x) texte(x, ou); });
  l.forEach(function (o, i) { var non = champ(o, 'non'); if (bons.indexOf(o) < 0) texte(non, ou + ', « ' + noms[i] + ' »', true); else verif(non === null, ou + ' : la bonne réponse est aussi refusée'); });
  var lettres = l.map(function (o) { return champ(o, 'lettre'); }).filter(Boolean); if (lettres.length) verif(lettres.join('') === 'ABCD'.slice(0, l.length), ou + ' : lettres ' + lettres.join(''));
  if (sorte === 'cibles') { var pos = l.map(function (o) { return (/x: ([\w.]+), y: ([\w.]+)/.exec(o) || []).slice(1).join(); }); verif(uniques(pos) && pos.every(Boolean), ou + ' : deux endroits au même point'); }
}

var CARTES = { 4: morceau('var QUATRE = [', '\n];'), 7: morceau('var SEPT = [', '\n];') };
function morceau(a, b) { var i = source.indexOf(a), j = source.indexOf(b, i); if (i < 0 || j < 0) { console.log('  ECHEC missions.js a changé : je ne trouve plus « ' + a + ' »'); process.exit(1); } return source.slice(i + a.length, j); }
var blocs = {};
[4, 7].forEach(function (age) {
  var ids = [], M = CARTES[age].split(/\n(?=\{ id: ')/).filter(function (x) { return /^\{ id: '/.test(x); });
  verif(M.length >= 7, age + ' ans : ' + M.length + ' missions'); 
  M.forEach(function (m) {
    var id = champ(m, 'id'), titre = champ(m, 'titre'), ou = age + ' ans, « ' + titre + ' »'; ids.push(id); blocs[id] = m;
    texte(titre, ou); texte(champ(m, 'bravo'), ou, true); texte(champ(m, 'regle'), ou, true); verif(/jouer: async function \(M\)/.test(m), ou + ' : rien à jouer');
    var re = /M\.(choix|cibles)\(\[/g, x, k = 0; while ((x = re.exec(m))) { var d = x.index + x[0].length - 1, f = fin(m, d); question(m.slice(d + 1, f), ou + ', question ' + (++k), x[1]); }
    re = /questionPlan\(M, \{[^}]*\}, '((?:[^'\\]|\\.)*)', \[/g; while ((x = re.exec(m))) { d = x.index + x[0].length - 1; f = fin(m, d); texte(x[1], ou, true); question(m.slice(d + 1, f), ou + ', plan ' + (++k)); }
    verif(k > 0 || /M\.clicScene\(\)/.test(m), ou + ' : aucune question');
    // tout ce qui est dit, et toutes les images demandées
    (m.match(/M\.(?:dire|erreur|info)\('(?:[^'\\]|\\.)*'(?=[,)])/g) || []).forEach(function (t) { texte(t.slice(t.indexOf("'") + 1, -1), ou, true); });
    (m.match(/\bI\.(\w+)/g) || []).forEach(function (i) { verif(!!D.IMG[i.slice(2)], ou + ' : image manquante ' + i); });
    (m.match(/D\.panneau\('(\w+)'\)/g) || []).forEach(function (i) { verif(!!D.P[i.slice(11, -2)], ou + ' : panneau manquant ' + i); });
    (m.match(/M\.sons\.(\w+)/g) || []).forEach(function (s) { verif(new RegExp('\\b' + s.slice(7) + ':').test(jeu), ou + ' : son manquant ' + s); });
  });
  verif(uniques(ids), age + ' ans : deux missions ont le même nom de code');
});

var main = morceau('async function donnerMain', '\n}'); verif(/M\.cibles\(\[\{[^{}]*ok: true[^{}]*\}\]\)/.test(main), 'donner la main : le grand à toucher n’est pas la bonne réponse');
/* les panneaux : la famille officielle de chacun, écrite ici à part ; la forme et la couleur du dessin doivent suivre */
var CODE = { stop: 'special', cedez: 'special', sensInterdit: 'interdiction', interditTous: 'interdiction', trente: 'interdiction', interditPietons: 'interdiction', interditVelos: 'interdiction', dangerEnfants: 'danger', dangerPassage: 'danger', dangerFeux: 'danger', dangerVelos: 'danger', dangerAutre: 'danger',
  pisteObligatoire: 'obligation', cheminPietons: 'obligation', toutDroit: 'obligation', aDroite: 'obligation', passage: 'indication', parking: 'indication', sensUnique: 'indication', pisteConseillee: 'indication', arretBus: 'indication' };
var ROUGE = '#d2232a', BLEU = '#1456a6';
Object.keys(D.P).forEach(function (k) {
  var p = D.P[k], ou = 'panneau ' + p.nom; texte(p.nom, ou); texte(p.sens, ou, true); verif(p.f === CODE[k], ou + ' : rangé dans « ' + p.f + ' », pas « ' + CODE[k] + ' »');
  var rond = /^<circle/.test(p.d), carre = /^<rect/.test(p.d), rouge = p.d.indexOf(ROUGE) >= 0, bleu = p.d.indexOf(BLEU) >= 0;
  verif({ interdiction: rond && rouge && !bleu, danger: !rond && !carre && rouge && !bleu, obligation: rond && bleu && !rouge, indication: carre && bleu && !rouge, special: rouge && !bleu }[p.f], ou + ' : la forme ou la couleur ne va pas avec sa famille');
});
Object.keys(D.FAMILLES).forEach(function (f) { texte(D.FAMILLES[f].nom, f); texte(D.FAMILLES[f].phrase, f, true); verif(Object.keys(D.P).filter(function (k) { return D.P[k].f === f; }).length >= 2, 'famille ' + f + ' : il faut deux panneaux au moins'); });
function donnee(id, nom) { var m = new RegExp('var (?:.*, )?' + nom + ' = ([[{])').exec(blocs[id] || ''); if (!m) { verif(false, 'je ne trouve plus ' + nom + ' dans « ' + id + ' »'); return []; } var d = m.index + m[0].length - 1; return vm.runInNewContext('(' + blocs[id].slice(d, fin(blocs[id], d) + 1) + ')'); }
var Q = donnee('panneaux', 'Q'), NOMS = donnee('panneaux', 'NOMS'); verif(uniques(Q.map(function (q) { return q[0]; })), 'panneaux : deux fois le même à trouver');
verif(Q.length === { Dix: 10, Douze: 12, Quinze: 15 }[(champ(blocs.panneaux, 'titre') || '').split(' ')[0]], 'panneaux : ' + Q.length + ' questions, le titre en annonce un autre nombre');
Q.forEach(function (q) { questions++; verif(q.length === 3 && q.every(function (k) { return D.P[k]; }), 'panneaux : panneau inconnu dans ' + q); if (!q.every(function (k) { return D.P[k]; })) return; verif(uniques(q.map(function (k) { return NOMS[k] || D.P[k].nom; })), 'panneaux : deux réponses pareilles pour ' + q[0]); });
Object.keys(NOMS).forEach(function (k) { texte(NOMS[k], 'panneaux ' + k); verif(!!D.P[k], 'panneaux : nom sans panneau ' + k); });

/* les objets à choisir, les secours, les bruits */
var velo = donnee('equipement', 'OBJ'), nuit = donnee('nuit', 'OBJ');
velo.forEach(function (o) { texte(o[1], 'vélo'); verif(!!D.IMG['o_' + o[0]], 'vélo : image manquante ' + o[0]); verif(!o[2] !== !o[3], 'vélo, ' + o[1] + ' : juste ou faux, pas les deux'); texte(o[2] || o[3], 'vélo, ' + o[1], true); verif((['ecouteurs', 'telephone', 'tongs'].indexOf(o[0]) < 0) === !!o[2], 'vélo, ' + o[1] + ' : mal rangé'); });
nuit.forEach(function (o) { texte(o[1], 'nuit'); verif(!!D.IMG['o_' + o[0]], 'nuit : image manquante ' + o[0]); if (!o[2]) texte(o[3], 'nuit, ' + o[1], true); verif((['sombre', 'capuche'].indexOf(o[0]) < 0) === !!o[2], 'nuit, ' + o[1] + ' : mal rangé'); }); verif(nuit.filter(function (o) { return o[2]; }).length >= 3 && nuit.some(function (o) { return !o[2]; }), 'nuit : trois bons choix, et des pièges');
verif(donnee('urgence', 'ET').map(function (e) { return e[0]; }).join('') === 'pas', 'accident : protéger, alerter, secourir, dans cet ordre');
var APPEL = { 15: /SAMU/, 18: /pompiers/, 112: /Europe/ }, appels = donnee('urgence', 'APPELS'); verif(uniques(appels.map(function (a) { return a[0]; })) && appels.length === 3, 'accident : trois numéros différents'); appels.forEach(function (a) { texte(a[1], 'accident', true); verif(APPEL[a[0]] && APPEL[a[0]].test(a[1]), 'accident : le ' + a[0] + ' n’est pas le bon numéro pour « ' + a[1] + ' »'); });
source.replace(/[Ll]e (15|18|112) pour (le SAMU|les pompiers)/g, function (t, no, qui) { verif((no === '15') === (qui === 'le SAMU') && no !== '112', 'numéro faux : « ' + t + ' »'); });
Object.keys(D.VEHICULES).forEach(function (k) { var v = D.VEHICULES[k]; texte(v.nom, k); texte(v.bruit, k, true); verif(new RegExp('\\b' + k + ':').test(jeu), k + ' : pas de bruit'); verif(new RegExp('ONO = \\{[^}]*\\b' + k + ": '").test(blocs.bruits || ''), k + ' : bruit jamais écrit'); });

/* ───── la série difficile : des milliers de tirages, chaque calcul refait pas à pas, chaque carrefour rejoué voiture par voiture ───── */
var Gr = require('./grands.js');
function fois(k, f) { for (var i = 0; i < k; i++) f(i); }
function reagir(v) { return v / 10 + v / 10 + v / 10; }
function freiner(v) { var s = 0; fois(v / 10, function () { s += v / 10; }); return s; }
var REFAIT = {
  reaction: function (d) { return reagir(d.v); }, freinage: function (d) { return freiner(d.v); }, arret: function (d) { return reagir(d.v) + freiner(d.v); }, pluie: function (d) { return reagir(d.v) + freiner(d.v) + freiner(d.v); },
  marge: function (d) { return d.D - freiner(d.v) - reagir(d.v); }, pied: function (d) { var m = 0; while (m * 80 < d.d) m++; return m * 80 === d.d ? m : -1; }, velo: function (d) { var m = 0; while (m * 200 < d.d) m++; return m * 200 === d.d ? m : -1; },
  gain: function (d) { return REFAIT.pied(d) - REFAIT.velo(d); }, vitesse: function (d) { return d.v * d.m / 60 * 1000; }, retard: function (d) { return d.h - REFAIT.pied(d); }
};
function insec(t, ou) { verif(!/ [!?:;»]|« /.test(t), ou + ' : espace sécable avant la ponctuation dans « ' + t + ' »'); texte(t, ou, true); }
function tour(t, ou) {
  if (vus[JSON.stringify([ou, t.d, t.dit, t.qui])]) return; vus[JSON.stringify([ou, t.d, t.dit, t.qui])] = 1;
  insec(t.dit, ou); insec(t.fait, ou);
  if (t.t === 'calcul') {
    ou += ' ' + t.d.k; insec(t.aide, ou); Object.keys(t.pieges).forEach(function (p) { insec(t.pieges[p], ou); verif(+p !== t.bon && +p > 0, ou + ' : piège ' + p); });
    verif(Math.abs(REFAIT[t.d.k](t.d) - t.bon) < 1e-6, ou + ' : ' + t.bon + ', recalculé ' + REFAIT[t.d.k](t.d) + ' ' + JSON.stringify(t.d)); verif(Number.isInteger(t.bon) && t.bon > 0 && t.bon < 1e6, ou + ' : impossible à taper ' + t.bon);
    verif(t.fait.replace(/\u00a0/g, '').indexOf(t.bon) >= 0, ou + ' : l’explication ne donne pas la réponse'); verif(t.lignes.length >= 2 && t.lignes.length <= 4, ou + ' : lignes'); t.lignes.forEach(function (l) { verif(!!D.IMG[l[0]], ou + ' : image ' + l[0]); texte(l[1], ou); texte(String(l[2]), ou); });
  } else if (t.t === 'choix') {
    questions++; verif(t.rep.length === 3 && t.rep.filter(function (r) { return !r[1]; }).length === 1 && uniques(t.rep.map(function (r) { return r[0]; })), ou + ' : trois réponses, une seule bonne'); t.rep.forEach(function (r) { insec(r[0], ou); if (r[1]) insec(r[1], ou); });
    verif(t.panneau ? !!D.P[t.panneau] : !!D.IMG[t.img], ou + ' : image ou panneau manquant « ' + t.dit + ' »');
  } else {
    insec(t.aide, ou); var AUTOUR = ['N', 'E', 'S', 'O'], reste = Object.keys(t.qui), passe = []; verif(uniques(reste.map(function (b) { return t.qui[b].nom; })), ou + ' : deux véhicules pareils');
    // vu du ciel, on tourne N, E, S, O dans le sens des aiguilles : la droite de celui qui arrive du sud est l'est, c'est-à-dire la branche d'avant
    while (reste.length) {
      var libres = reste.filter(function (b) { var droite = AUTOUR[(AUTOUR.indexOf(b) + 3) % 4]; return t.qui[b].signe ? reste.length === 1 : reste.indexOf(droite) < 0 || !!t.qui[droite].signe; });
      verif(libres.length === 1, ou + ' : ' + libres.length + ' véhicules peuvent passer en même temps ' + JSON.stringify(t.qui)); if (libres.length !== 1) return; passe.push(libres[0]); reste.splice(reste.indexOf(libres[0]), 1);
    }
    verif(passe.join() === t.ordre.join(), ou + ' : ordre ' + t.ordre + ', rejoué ' + passe);
  }
}
var vus = {}; verif(Gr.MISSIONS.length === 9 && uniques(Gr.MISSIONS.map(function (m) { return m.id; })), 'série difficile : neuf missions différentes');
Gr.MISSIONS.forEach(function (m) { var ou = 'série difficile, « ' + m.titre + ' »'; texte(m.titre, ou); insec(m.bravo.replace(' !', '\u00a0!'), ou); insec(m.regle, ou); verif(!!D.IMG[m.img], ou + ' : image'); fois(1500, function () { var T = m.tours(); verif(T.length >= 4 && T.length <= 10, ou + ' : ' + T.length + ' tours'); T.forEach(function (t) { tour(t, ou); }); }); });

/* par terre : chaque marque est dans une balade et une seule, a ses textes, trois réponses différentes, une explication par erreur, et un dessin propre */
(function () {
  var b = { window: {} }; vm.createContext(b); vm.runInContext(lire('sol.js'), b); var C = b.window.Sol, l = C.BALADES.reduce(function (r, x) { return r.concat(x.l); }, []);
  verif(uniques(l) && l.length === Object.keys(C.M).length && l.every(function (i) { return C.M[i]; }), 'par terre : une marque manque dans les balades, ou y est deux fois');
  verif(uniques(l.map(function (i) { return C.M[i].q; })) && uniques(l.map(function (i) { return C.M[i].n; })), 'par terre : deux marques disent la même chose');
  C.BALADES.forEach(function (x, k) { x.l.forEach(function (i) { var m = C.M[i], d = C.morceau(i, 1); questions++;
    verif(m.b === k, 'par terre : ' + i + ' est rangée dans une autre balade'); [m.n, m.s, m.m, m.q].forEach(function (s) { verif(typeof s === 'string' && s.length > 5 && !/ {2}|'/.test(s), 'par terre : texte à revoir, ' + i + ' : ' + s); });
    verif(m.r.length === 3 && uniques([m.r[0], m.r[1][0], m.r[2][0]]) && m.r[1][1].length > 10 && m.r[2][1].length > 10, 'par terre : réponses de ' + i);
    verif(m.z[0] >= 0 && m.z[1] >= 0 && m.z[0] + m.z[2] <= 600 && m.z[1] + m.z[3] <= C.H, 'par terre : zone de ' + i); verif(!/NaN|undefined|script/.test(d), 'par terre : dessin de ' + i);
  }); });
})();
/* le carnet des panneaux : chaque panneau a son dessin, sa famille, ses textes ; aucun fichier en trop ; rien d'actif ni de distant dans les dessins */
(function () {
  var b = { window: {} }; vm.createContext(b); vm.runInContext(lire('panneaux.js'), b); var C = b.window.Panneaux, vus = {};
  Object.keys(C.P).forEach(function (i) { var p = C.P[i], ou = 'carnet, ' + i; vus[i] = 1; verif(!!C.FAMILLES[p[0]], ou + ' : famille'); var net = function (t) { return t.replace(/ ([!?:;»])/g, '\u00a0$1').replace(/« /g, '«\u00a0'); }; /* comme typo() à l'écran */
    texte(net(p[1]), ou); [p[2], p[3]].concat(p[4] || []).forEach(function (t) { insec(net(t), ou); }); });
  C.AILLEURS.forEach(function (a) { verif(!a[1] || !!C.P[a[1]], 'ailleurs, ' + a[0]); a[2].forEach(function (x) { vus[x[0]] = 1; }); }); C.FACILES.forEach(function (i) { verif(!!C.P[i], 'panneau courant inconnu : ' + i); }); verif(uniques(C.FACILES) && C.FACILES.length >= 18, 'la chasse a de quoi changer');
  var noms = Object.keys(C.P).map(function (i) { return C.P[i][1]; }), sens = Object.keys(C.P).map(function (i) { return C.P[i][2]; }); verif(uniques(noms) && uniques(sens), 'deux panneaux du carnet disent la même chose');
  var f = fs.readdirSync(path.join(__dirname, 'signes')); verif(f.length === Object.keys(vus).length, 'dessins en trop ou manquants dans signes/');
  Object.keys(vus).forEach(function (i) { verif(f.indexOf(i + '.svg') >= 0, 'dessin manquant : ' + i); if (f.indexOf(i + '.svg') < 0) return; var s = lire('signes/' + i + '.svg'); verif(/^<svg/.test(s) && !/<script|<foreignObject|\son\w+=|href="(?!#|data:image\/png;base64,)/.test(s), 'dessin douteux : ' + i); });
})();

// le moment « comprendre l'autre » (autre.html)
var autre = require('../joueurs/outils/autre-verifier.js')(__dirname); verif(!autre.length, 'vite, on traverse : ' + autre.join(' ; '));

soucis.forEach(function (s) { console.log('  ECHEC ' + s); });
console.log(soucis.length ? soucis.length + ' erreur(s) sur ' + n + ' contrôles.' : 'Tout est bon : ' + n + ' contrôles, ' + questions + ' questions.');
process.exit(soucis.length ? 1 : 0);
