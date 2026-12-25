// node verifier.js : prouve que chaque défi des trois séries a une solution, une seule, et que rien ne manque
// (dessin, nom, indice, explication). Sort avec le code 1 si un défi ne passe pas.
'use strict';
var D = require('./grands.js'), G = require('./dessins.js');
var soucis = 0;
function dit(ok, texte) { if (!ok) soucis++; console.log((ok ? '  ok    ' : '  ECHEC ') + texte); }
function sans(t) { return t.filter(function (x, i) { return t.indexOf(x) !== i; }); }   // les doublons
function phrase(s) { return typeof s === 'string' && s.length > 8 && /[.!?»…]$/.test(s); }

var VERIFS = {
  trouve: function (k) {
    var pb = [];
    if (k.choix.indexOf(k.bon) < 0) pb.push('la bonne réponse n’est pas proposée');
    if (sans(k.choix).length) pb.push('choix en double');
    if (k.choix.length < 3) pb.push('moins de 3 choix');
    k.choix.forEach(function (id) { var a = D.ALIMENTS[id]; if (!a) pb.push(id + ' inconnu'); else { if (!G.a(id)) pb.push(id + ' sans dessin'); if (!phrase(a.i)) pb.push(id + ' sans indice'); } });
    return ['trouver ' + k.bon + ' parmi ' + k.choix.length, pb];
  },
  tri: function (k) {
    var pb = [], vus = {};
    if (sans(k.bacs).length) pb.push('bac en double');
    k.bacs.forEach(function (b) { if (!D.BACS[b]) pb.push('bac ' + b + ' inconnu'); if (!G.a(b)) pb.push('bac ' + b + ' sans dessin'); vus[b] = 0; });
    var noms = k.items.map(function (it) { return it.id || it.txt; });
    if (sans(noms).length) pb.push('objet en double : ' + sans(noms));
    k.items.forEach(function (it) {
      var nom = it.id || it.txt;
      if (!(it.bac in vus)) pb.push(nom + ' : son bac ' + it.bac + ' n’est pas proposé'); else vus[it.bac]++;   // un seul bac par objet : la solution est unique
      if (it.id && (!D.ALIMENTS[it.id] || !G.a(it.id))) pb.push(nom + ' sans nom ou sans dessin');
      if (it.img && !G.a(it.img)) pb.push(nom + ' : dessin ' + it.img + ' manquant');
      if (!it.id && !it.txt) pb.push('objet sans nom');
      if (!phrase(it.fait)) pb.push(nom + ' sans explication');
    });
    Object.keys(vus).forEach(function (b) { if (!vus[b]) pb.push('rien à ranger dans ' + b); });
    return ['trier ' + k.items.length + ' objets dans ' + k.bacs.length + ' bacs (' + k.bacs.map(function (b) { return b + ' ' + vus[b]; }).join(', ') + ')', pb];
  },
  ordre: function (k) {
    var pb = [], n = k.etapes.length;
    if (n < 3 || n > 5) pb.push(n + ' étapes');
    if (sans(k.etapes.map(function (e) { return e.txt; })).length) pb.push('deux étapes identiques : l’ordre ne serait plus unique');
    if (!G.a(k.plat)) pb.push('dessin ' + k.plat + ' manquant');
    k.etapes.forEach(function (e, i) { if (!phrase(e.txt)) pb.push('étape ' + (i + 1) + ' sans texte'); if (!phrase(e.aide)) pb.push('étape ' + (i + 1) + ' sans aide'); if (e.img && !G.a(e.img)) pb.push('dessin ' + e.img + ' manquant'); });
    return ['ordonner « ' + k.titre + ' » : ' + n + ' étapes distinctes', pb];
  },
  carte: function (k) {
    var pb = [], pays = k.plats.map(function (p) { return D.PLATS[p] ? D.PLATS[p].pays : '?'; });
    if (sans(k.plats).length) pb.push('plat en double');
    if (sans(pays).length) pb.push('deux plats pour un même pays');
    k.plats.forEach(function (id) {
      var p = D.PLATS[id]; if (!p) { pb.push(id + ' inconnu'); return; }
      if (!G.a(id)) pb.push(id + ' sans dessin');
      var c = D.PAYS[p.pays]; if (!c) { pb.push(id + ' : pays ' + p.pays + ' inconnu'); return; }
      if (!phrase(p.desc) || !phrase(p.fait) || !phrase(c.ou)) pb.push(id + ' : texte manquant');
      var q = G.projeter(c.lon, c.lat);
      if (!(c.lat < G.NORD && c.lat > G.SUD && q[0] > 20 && q[0] < G.LARGEUR - 20 && q[1] > 20 && q[1] < G.HAUTEUR - 20)) pb.push(p.pays + ' hors de la carte');
    });
    return ['placer ' + k.plats.length + ' plats (' + pays.join(', ') + ')', pb];
  },
  quantites: function (k) {
    var pb = [], f = k.vers / k.de, sol = [];
    if ([2, 0.5, 3, 0.33, 1.5, 0.75, 2.5].indexOf(Math.round(f * 100) / 100) < 0) pb.push('facteur ' + f + ' sans explication dans jeu.js');
    if (!G.a(k.plat)) pb.push('dessin ' + k.plat + ' manquant');
    k.lignes.forEach(function (l) {
      var but = Math.round(l.q * f * 1e6) / 1e6, max = Math.max(l.q, but) * 2, v = l.q, coups = 0;
      // on appuie sur + ou − comme l'enfant : arrive-t-on exactement au but ?
      while (v !== but && coups < 200) { v += but > v ? l.pas : -l.pas; coups++; }
      if (v !== but || but !== Math.round(but) || but <= 0 || but > max) pb.push('« ' + (l.nom || l.des) + ' » : ' + but + ' inatteignable par pas de ' + l.pas);
      if (but === l.q) pb.push('rien à changer');
      if (l.u ? !l.nom : !(l.un && l.des)) pb.push('nom manquant');
      sol.push(l.q + ' → ' + but + (l.u ? ' ' + l.u : ''));
    });
    return [k.titre + ' pour ' + k.de + ' → ' + k.vers + ' : ' + sol.join(' ; '), pb];
  },
  mesurer: function (k) {
    var pb = [], n = {}; n[0] = 0;   // le plus petit nombre de pièces pour chaque total : huit pièces au plus à l'écran
    for (var s = 5; s <= k.but; s += 5) k.pieces.forEach(function (p) { if (n[s - p] !== undefined && (n[s] === undefined || n[s - p] + 1 < n[s])) n[s] = n[s - p] + 1; });
    if (!(n[k.but] <= 6)) pb.push('inatteignable en 6 pièces');
    if (k.unite === 'cl' && k.but > 100) pb.push('le pichet ne fait qu’un litre');
    if (!phrase(k.q) || !phrase(k.aide) || !phrase(k.bravo) || !G.a(k.img)) pb.push('texte ou dessin manquant');
    if (k.bravo.replace(/\s/g, '').indexOf(String(k.but)) < 0) pb.push('le mot de la fin ne dit pas ' + k.but);
    return ['mesurer « ' + k.q + ' » → ' + k.but + ' ' + k.unite, pb];
  },
  qcm: function (k) {
    var pb = [];
    if (k.calc) {   // le calcul est refait : une seule réponse a la bonne valeur (heures en minutes)
      var juste = Function('return ' + k.calc)(), lu = k.choix.map(function (c) { var h = /^(\d+) h ?(\d*)$/.exec(c); if (h && +h[2] > 59) return NaN; return h ? h[1] * 60 + +(h[2] || 0) : parseFloat(c.replace(',', '.')); });
      if (Math.abs(lu[k.bon] - juste) > 1e-9 || lu.filter(function (x) { return Math.abs(x - juste) < 1e-9; }).length !== 1) pb.push('le calcul donne ' + juste);
    }
    if (!(k.bon >= 0 && k.bon < k.choix.length)) pb.push('pas de bonne réponse');
    if (sans(k.choix).length) pb.push('réponses en double');
    if (!phrase(k.q) || !phrase(k.aide) || !phrase(k.bravo)) pb.push('texte manquant');
    if (k.recette ? !D.RECETTES[k.recette] : !G.a(k.img)) pb.push('ni recette ni image');
    return ['« ' + k.q + ' » → ' + k.choix[k.bon], pb];
  }
};

[4, 7, 9].forEach(function (age) {
  var L = D.MISSIONS[age];
  console.log('\nsérie ' + age + ' : ' + L.length + ' missions');
  dit(L.length >= 8, 'au moins 8 missions');
  dit(!sans(L.map(function (m) { return m.id; })).length, 'identifiants de mission tous différents');
  L.forEach(function (m, i) {
    console.log(' ' + (i + 1) + '. ' + m.titre);
    dit(G.a(m.icone) && phrase(m.savais) && m.manches.length > 0, 'icône, « le savais-tu » et ' + m.manches.length + ' manche(s)');
    // cent tirages : autant de manches que prévu, et chacune passe les mêmes vérifications
    for (var n = 0, mal = ''; n < 100 && !mal; n++) { var L2 = D.tirage(m); if (L2.length !== m.manches.length) mal = L2.length + ' manches'; L2.forEach(function (k) { var r = VERIFS[k.type](k); if (r[1].length) mal = r.join(' '); }); }
    dit(!mal, 'cent tirages au sort' + (mal ? '  ←  ' + mal : ''));
    (m.plus || []).concat(m.manches).reduce(function (t, k) { return t.concat(k['var'] || [k]); }, []).forEach(function (k) {
      if (!VERIFS[k.type]) { dit(false, 'type inconnu : ' + k.type); return; }
      var r = VERIFS[k.type](k);
      dit(!r[1].length, r[0] + (r[1].length ? '  ←  ' + r[1].join(' ; ') : ''));
    });
  });
});
// une réponse de questionnaire ne doit pas toujours être à la même place
[7, 9].forEach(function (age) {
  var places = [0, 0, 0];
  D.MISSIONS[age].forEach(function (m) { m.manches.reduce(function (t, k) { return t.concat(k['var'] || [k]); }, []).forEach(function (k) { if (k.type === 'qcm') places[k.bon]++; }); });
  console.log(''); dit(places.every(function (n) { return n >= 3; }), 'bonnes réponses réparties entre A, B et C : ' + places.join(', '));
});
// chaque pays de la carte : son repère tombe bien à l'intérieur de ses frontières (Natural Earth)
var MONDE = require('./monde.js');
function dansTrace(d, x, y) {
  return d.split('M').filter(Boolean).some(function (a) {
    var p = a.replace('Z', '').split('L').map(function (c) { return c.split(' ').map(Number); }), dedans = false;
    for (var i = 0, j = p.length - 1; i < p.length; j = i++) if ((p[i][1] > y) !== (p[j][1] > y) && x < (p[j][0] - p[i][0]) * (y - p[i][1]) / (p[j][1] - p[i][1]) + p[i][0]) dedans = !dedans;
    return dedans;
  });
}
console.log('');
Object.keys(D.PAYS).forEach(function (id) { var c = D.PAYS[id], q = G.projeter(c.lon, c.lat); dit(!!MONDE.pays[id] && dansTrace(MONDE.pays[id], q[0], q[1]), 'le repère « ' + c.nom + ' » est bien dans le pays'); });
console.log(soucis ? '\n' + soucis + ' souci(s).' : '\nTous les défis ont une solution.');
process.exit(soucis ? 1 : 0);
