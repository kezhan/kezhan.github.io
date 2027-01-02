// node verifier.js : relit missions.js et vérifie que chaque manche est jouable, dans TOUTES ses variantes (une bonne réponse parmi
// les choix, une aide qui explique pour chaque mauvaise réponse, quelque chose à retenir à la fin). Sort avec un code d'erreur au moindre écart.
'use strict';
var M = require('./annees.js'), erreurs = 0, formes = 0;
function dire(ok, texte) { if (!ok) { erreurs++; console.log(' RATÉ ' + texte); } }
function sansDouble(t) { return t.every(function (x, i) { return t.indexOf(x) === i; }); }
// tous les textes : apostrophes courbes, pas de points de suspension tapés, pas d'espace double, une majuscule et une ponctuation finale
function texte(s, ou) {
  dire(typeof s === 'string' && s.length > 0, ou + ' : texte absent');
  if (typeof s !== 'string') return;
  dire(!/'|\.\.\.|  |"/.test(s), ou + ' : typographie (apostrophe droite, guillemet droit, « ... » ou double espace) dans « ' + s + ' »');
  dire(!/[^ ][?!;:»]|«[^ ]/.test(s.replace(/\d:\d/g, '')), ou + ' : espace manquante avant ? ! ; : » ou après « dans « ' + s + ' »');
  dire(/[.!?…»)]$/.test(s), ou + ' : pas de ponctuation finale dans « ' + s + ' »');
}
function formesDe(m) { return m.var ? m.var.map(function (v) { var x = {}, c; for (c in m) if (c !== 'var') x[c] = m[c]; for (c in v) x[c] = v[c]; return x; }) : [m]; }
[4, 7, 9].forEach(function (age) {
  dire(M[age].length === 10, age + ' : 8 missions, puis les 2 ajoutées avec les étapes (la sauvegarde dépend de leur place)');
  M[age].forEach(function (mi, i) {
    dire(mi.id && mi.titre && mi.icone && mi.manches.length >= 3, age + ' ans, mission ' + (i + 1) + ' : identifiant, titre, icône et au moins 3 manches');
    (mi.permute || []).forEach(function (g) { dire(g.every(function (k) { return k >= 0 && k < mi.manches.length && mi.manches[k].type !== 'info' && mi.manches[k].type !== 'cycle' && !mi.manches[k].suit; }), age + ' ans, mission ' + (i + 1) + ' : groupe à permuter ' + g.join()); });
    mi.manches.forEach(function (base, k) {
      if (base.suit) dire(k > 0 && base.var && mi.manches[k - 1].var && base.var.length === mi.manches[k - 1].var.length, age + ' ans, mission ' + (i + 1) + ', manche ' + (k + 1) + ' : « suit » demande autant de variantes que la manche d’avant');
      formesDe(base).forEach(function (m, v) {
        var ou = age + ' ans, mission ' + (i + 1) + ', manche ' + (k + 1) + (base.var ? ' variante ' + (v + 1) : '') + ' (' + m.type + ')'; formes++;
        texte(m.q, ou + ', consigne'); if (m.q2) texte(m.q2, ou + ', consigne bis');
        dire(m.type === 'info' || m.type === 'cycle' || (m.type === 'carte' && m.libre) || !!m.savoir, ou + ' : quelque chose à retenir');
        if (m.savoir) { texte(m.savoir, ou + ', à retenir'); dire(m.savoir.length >= 20, ou + ' : « ' + m.savoir + ' » ne laisse rien de précis à retenir'); }
        if (m.aide) texte(m.aide, ou + ', aide'); if (m.aides) Object.keys(m.aides).forEach(function (o) { texte(m.aides[o], ou + ', aide « ' + o + ' »'); });
        if (m.options) dire(sansDouble(m.options), ou + ' : une réponse est proposée deux fois');
        if (m.type === 'choix') { dire(m.options.indexOf(m.bon) >= 0, ou + ' : la bonne réponse est proposée'); m.options.forEach(function (o) { dire(o === m.bon || !!((m.aides && m.aides[o]) || m.aide), ou + ' : une aide pour « ' + o + ' »'); }); }
        if (m.type === 'multi') { dire(m.bons.every(function (b) { return m.options.indexOf(b) >= 0; }) && m.bons.length < m.options.length, ou + ' : les bonnes réponses sont proposées, avec des intrus'); m.options.forEach(function (o) { dire(m.bons.indexOf(o) >= 0 || !!((m.aides && m.aides[o]) || m.aide), ou + ' : une aide pour « ' + o + ' »'); }); }
        if (m.type === 'regle') {
          var haut = m.tab.k === 'bocal' ? 120 : 40, cran = m.tab.k === 'bocal' ? 5 : 1, arrive = function (z) { return (m.sous == null || z <= m.sous) && (m.dessus == null || z >= m.dessus); };
          dire(m.tab.k === 'thermo' || m.tab.k === 'bocal', ou + ' : un thermomètre à régler');
          dire(m.tab.v >= -20 && m.tab.v <= haut && m.tab.v % cran === 0, ou + ' : départ hors du thermomètre');
          if (m.cible != null) dire(m.cible >= -20 && m.cible <= haut && m.cible !== m.tab.v && !!m.aide, ou + ' : cible atteignable');
          else {
            dire(m.sous != null || m.dessus != null, ou + ' : ni cible, ni « sous », ni « dessus »');
            dire(!arrive(m.tab.v), ou + ' : déjà gagné au départ');
            dire([m.sous, m.dessus].every(function (z) { return z == null || (z >= -20 && z <= haut && z % (m.tab.petit ? 5 : cran) === 0); }), ou + ' : seuil impossible à atteindre avec les boutons');
            if (m.sous != null && m.dessus != null) dire(m.dessus < m.sous && !!m.aide, ou + ' : entre deux seuils, il faut une aide quand on dépasse');
          }
        }
        if (m.type === 'peins') dire(M.ARC.length === 7 && sansDouble(M.ARC.map(function (c) { return c[0]; })) && M.ARC.every(function (c) { return /^(le |l’)/.test(c[1]) && /^#[0-9a-f]{6}$/.test(c[2]); }) && m.sc && m.sc.arc === 1, ou + ' : sept couleurs et un arc dans le ciel');
        if (m.type === 'cycle') dire(Array.isArray(M[m.etapes || 'CYCLE']), ou + ' : liste d’étapes inconnue');
        if (m.calc && age === 9) calculer(m, ou);
        if (m.calc && age !== 9) {            // une lecture de graphique : la réponse se retrouve par le calcul
          var v = m.tab.v, c = m.calc.split(':'), a, attendu, uniq = function (x) { return v.filter(function (y) { return y === x; }).length === 1; }, liste = function (test) { return M.JOURS.filter(function (j, i) { return test(v[i]); }).join(' et '); };
          dire(Array.isArray(v) && v.length === 7 && (m.tab.k === 'barres' ? v.every(function (x) { return x >= 0 && x <= 20 && x % 2 === 0; }) : m.tab.k === 'courbe' && v.every(function (x) { return x >= -6 && x <= 8 && x % 1 === 0; })), ou + ' : sept valeurs lisibles sur le graphique');
          if (c[0] === 'min') { a = Math.min.apply(null, v); dire(uniq(a), ou + ' : deux jours ex æquo'); attendu = M.JOURS[v.indexOf(a)]; }
          if (c[0] === 'max') { a = Math.max.apply(null, v); dire(uniq(a), ou + ' : deux jours ex æquo'); attendu = M.JOURS[v.indexOf(a)]; }
          if (c[0] === 'neg') attendu = liste(function (x) { return x < 0; });
          if (c[0] === 'zeros') attendu = liste(function (x) { return x === 0; });
          if (c[0] === 'neg' || c[0] === 'zeros') dire(attendu.split(' et ').length === 2, ou + ' : la phrase à retenir parle de deux jours');
          if (c[0] === 'val') attendu = v[+c[1]] + ' mm';
          if (c[0] === 'ecart') { a = c[1].split('-'); dire(v[+a[0]] < 0 && v[+a[1]] > 0, ou + ' : l’écart doit traverser le zéro'); attendu = (v[+a[1]] - v[+a[0]]) + ' degrés'; }
          dire(m.bon === attendu, ou + ' : le graphique donne « ' + attendu + ' » et la bonne réponse est « ' + m.bon + ' »');
          dire(m.options.filter(function (o) { return o === attendu; }).length === 1, ou + ' : une seule réponse juste');
        }
        if (m.type === 'ordre') dire(m.ordre.slice().sort().join() === m.options.slice().sort().join() && m.ordre.every(function (o) { return m.aides && m.aides[o]; }), ou + ' : mêmes étiquettes, une aide pour chaque étape');
        if (m.type === 'linge') dire(['etendre', 'secher', 'rentrer', 'flaque'].indexOf(m.acte) >= 0 && (!m.options || m.options.indexOf('pluie') >= 0 && m.options.indexOf('soleil') >= 0 && !!m.aide), ou + ' : un acte connu, et la pluie expliquée');
        if (m.type === 'calendrier') dire(m.jours.length === 5 && m.jours[0] === m.sc.t && m.jours.every(function (j) { return m.options.indexOf(j) >= 0; }), ou + ' : cinq jours, le premier dans le paysage');
        if (m.type === 'tours') {
          var nj = function (o) { return m.jours.filter(function (j) { return j === o; }).length; }, maxi = Math.max.apply(null, m.tours.map(nj)), haute = m.tours.filter(function (o) { return nj(o) === maxi; });
          dire(m.jours.every(function (j) { return m.tours.indexOf(j) >= 0; }) && m.tours.every(nj) && haute.length === 1, ou + ' : une tour par temps vu, et une seule plus haute');
          dire(m.savoir.indexOf({ soleil: 'Le soleil a', pluie: 'La pluie a', neige: 'La neige a', vent: 'Le vent a' }[haute[0]]) === 0 && m.savoir.indexOf(maxi + ' jours') > 0, ou + ' : la conclusion ne dit pas la tour la plus haute');
        }
        if (m.type === 'ombre') dire(m.v >= 1 && m.v <= 11 && m.cible >= 1 && m.cible <= 11 && Math.abs(m.v - m.cible) > m.tol, ou + ' : le Soleil part loin de la réponse');
        if (m.type === 'souffle') dire(M.FORCES.length === 7 && m.cible >= 0 && m.cible <= 6 && m.v !== m.cible, ou + ' : une force de 0 à 6, pas celle du départ');
        if (m.type === 'ballon') { var ch = M.cheminBallon(m); dire(!!ch && ch.length >= 4 && m.but !== m.depart && (!m.mont || m.mont[0] !== m.but && m.mont[0] !== m.depart), ou + ' : aucun chemin vers le terrain, ou trop court'); }
        if (m.type === 'radar') {
          var pas = (m.tb - 840) / 60, dx = m.b[0] - m.a[0], dy = m.b[1] - m.a[1], dans = function (p) { return p[0] >= 0 && p[0] <= 9 && p[1] >= 0 && p[1] <= 5 && p[0] % 1 === 0 && p[1] % 1 === 0; }, nb = (m.cible - m.tb) / (m.tb - 840);
          dire(dans(m.a) && dans(m.b) && (pas === 1 || pas === 0.5), ou + ' : images hors de la carte');
          if (m.quoi === 'lieu') dire(dans(m.cible) && m.cible[0] === m.b[0] + dx * (m.t - m.tb) / (m.tb - 840) && m.q.indexOf(M.heure(m.t)) > 0, ou + ' : la pluie n’arrive pas là');
          if (m.quoi === 'heure') dire(m.b[0] + dx * nb === m.ville[0] && m.b[1] + dy * nb === m.ville[1] && nb % 1 === 0, ou + ' : la pluie n’arrive pas sur la ville à cette heure');
          if (m.quoi === 'vitesse') dire(!dy && dx * 10 / pas === m.cible, ou + ' : la vitesse est ' + dx * 10 / pas);
        }
        if (m.type === 'orbite') dire(['printemps', 'ete', 'automne', 'hiver'].indexOf(m.bon) >= 0 && !!m.aide, ou + ' : une saison à trouver');
        if (m.type === 'carte' && m.libre) { dire(m.palette.length >= 4 && m.palette.every(function (o) { return M.DU[o]; }), ou + ' : chaque pictogramme doit pouvoir être annoncé'); ['nord', 'sud', 'est', 'ouest'].forEach(function (z) { dire(M.LA[z] && m.q.indexOf(M.LA[z]) >= 0, ou + ' : la consigne ne parle pas de « ' + z + ' »'); }); }
        if (m.type === 'carte' && !m.libre) { dire(Object.keys(m.bulletin).length >= 2, ou + ' : au moins deux régions'); Object.keys(m.bulletin).forEach(function (z) { dire(['nord', 'sud', 'est', 'ouest', 'centre'].indexOf(z) >= 0 && m.palette.indexOf(m.bulletin[z]) >= 0, ou + ' : ' + z + ' = ' + m.bulletin[z]); dire(m.q.indexOf(z) >= 0, ou + ' : la consigne ne parle pas de « ' + z + ' »'); }); }
        if (m.tab && m.tab.k === 'thermo') dire(m.tab.v >= -20 && m.tab.v <= 40, ou + ' : température hors du thermomètre');
        if (m.tab && m.tab.k === 'thermo' && m.type === 'choix' && /°C$/.test(m.bon)) dire(m.bon === (m.tab.v < 0 ? '−' + (-m.tab.v) : m.tab.v) + ' °C', ou + ' : le thermomètre montre ' + m.tab.v + ' et la bonne réponse est ' + m.bon);
        if (m.tab && m.tab.k === 'pluvio' && m.type === 'choix' && / mm$/.test(m.bon)) dire(m.bon === m.tab.mm + ' mm' && m.tab.mm <= 50, ou + ' : le pluviomètre montre ' + m.tab.mm + ' et la bonne réponse est ' + m.bon);
        if (m.tab && m.tab.k === 'compte' && !m.calc) dire(m.bon === (m.tab.sec / 3) + ' km', ou + ' : ' + m.tab.sec + ' secondes et ' + m.bon);
        if (m.tab && m.tab.k === 'jours') m.tab.jours.forEach(function (j) { dire(j[1] > 0 && j[1] <= 50 && j[1] % 5 === 0, ou + ' : ' + j[0] + ' ' + j[1] + ' mm illisible sur la jauge'); });
      });
    });
  });
  console.log(age + ' : ' + M[age].length + ' missions, ' + M[age].reduce(function (n, mi) { return n + mi.manches.length; }, 0) + ' manches');
});
dire(M.CYCLE.length === 5 && M.CYCLE4.length === 3, 'le cycle de l’eau a cinq étapes à 7 ans, trois gestes à 4 ans');
[['CYCLE', 'cycle'], ['CYCLE4', 'pluie à fabriquer']].forEach(function (c) {
  M[c[0]].forEach(function (e, k) {
    var ou = c[1] + ' ' + (k + 1);
    texte(e.q, ou + ', consigne'); texte(e.aide, ou + ', aide'); texte(e.savoir, ou + ', à retenir');
    dire(['chauffe', 'refroidit', 'pousse', 'pleut', 'bouees'].indexOf(e.geste) >= 0 && e.n >= 1 && ['soleil', 'vapeur', 'nuage', 'bouee'].indexOf(e.cible) >= 0, ou + ' : geste, cible et nombre de touchers');
    dire(c[0] === 'CYCLE' ? !!e.nom : !!e.ic && !e.nom && !e.etiq, ou + ' : un nom à 7 ans, un dessin à 4 ans');
  });
});
var rangees = []; M.ETAPES.forEach(function (e, k) { texte(e.fin, 'étape ' + k); dire(e.l.length === 5 && e.l.some(function (x) { return x[1] > 7; }), 'étape ' + k + ' : cinq missions, dont une où l’on agit'); e.l.forEach(function (x) { dire(!!(M[x[0]] && M[x[0]][x[1]]), 'étape ' + k + ' : mission inconnue ' + x); dire(rangees.indexOf(String(x)) < 0, 'mission rangée deux fois : ' + x); rangees.push(String(x)); }); });
dire(M.ETAPES.length === 6 && rangees.length === M[4].length + M[7].length + M[9].length, 'six étapes, et chaque mission dans une étape');
Object.keys(M.DU).forEach(function (o) { dire(/^(du |de la |de l’)/.test(M.DU[o]), 'bulletin : « ' + M.DU[o] + ' »'); });
Object.keys(M.LA).forEach(function (z) { dire(/^(au |à l’)/.test(M.LA[z]), 'bulletin : « ' + M.LA[z] + ' »'); });
Object.keys(M.OPT).forEach(function (o) { dire(!/'/.test(M.OPT[o]), 'étiquette « ' + o + ' »'); });

// la troisième série : chaque réponse est recalculée ici
function calculer(m, ou) {
  var c = m.calc.split(':'), a = c.slice(1).map(Number), v = m.tab && m.tab.v, n = function (x) { return (x < 0 ? '−' + (-x) : String(x)).replace('.', ','); }, r = null, t = Array.isArray(v) ? v : [], som = t.reduce(function (x, y) { return x + y; }, 0), MAX = { 0: 5, 10: 9, 20: 17, 30: 30 }, ISO = { A: { 34: 1030, 64: 1025, 94: 1020, 124: 1015 }, D: { 24: 990, 44: 995, 64: 1000, 84: 1005, 104: 1010 } };
  var lisse = function (s) { return String(s).replace(/[\u00a0\u202f]/g, ' '); };
  switch (c[0]) {
    case 'baroLu': r = v + ' hPa'; dire(v % 5 === 0, ou + ' : l’aiguille tombe entre deux traits'); break;
    case 'baro': r = v < m.tab.avant ? 'Le temps va se gâter' : 'Le temps va s’améliorer'; break;
    case 'iso': r = ISO[m.tab.villes[0][1]][m.tab.villes[0][2]] + ' hPa'; break;
    case 'kmh': r = a[0] * 3600 / 1000 + ' km/h'; break;
    case 'froid': r = n(Math.round(13.12 + 0.6215 * Number(c[1].replace('−', '-')) - 11.37 * Math.pow(+c[2], 0.16) + 0.3965 * Number(c[1].replace('−', '-')) * Math.pow(+c[2], 0.16))) + ' °C'; break;      // la formule officielle du refroidissement éolien
    case 'hum': r = a[1] / MAX[a[0]] * 100 + ' %'; break;
    case 'cond': r = a[0] - MAX[a[1]] + ' g'; dire(m.tab.g <= MAX[m.tab.t], ou + ' : plus de vapeur que l’air ne peut en contenir'); break;
    case 'alt': r = n(a[0] - 6 * a[1]) + ' °C'; break;
    case 'lim': r = a[0] / 6 + ' 000 m'; break;
    case 'moy': r = n(som / 7) + ' °C'; break;
    case 'ampli': r = Math.max.apply(null, t) - Math.min.apply(null, t) + ' degrés'; break;
    case 'tot': r = som + ' mm'; break;
    case 'norm': r = t[a[0]] - a[1] + ' degrés'; break;
    case 'duree': r = a[0] / a[1] + ' heures'; break;
    case 'son': r = String(a[0] * 340).replace(/(\d)(\d{3})$/, '$1 $2') + ' m'; break;
    case 'proba': dire(m.bon.indexOf(m.tab.n + ' fois sur 10') >= 0 && m.q.indexOf(m.tab.n * 10) >= 0, ou + ' : la probabilité ne correspond pas au dessin'); return;
    default: dire(false, ou + ' : calcul inconnu ' + c[0]); return;
  }
  if (m.tab && m.tab.k === 'courbe') dire(t.length === 7 && t.every(function (x) { return x % 1 === 0 && x >= -6 && x <= 8; }), ou + ' : courbe hors du cadre');
  if (m.type === 'regle') { dire(n(m.cible) + ' °C' === r, ou + ' : on trouve ' + r + ', la cible est ' + m.cible); return; }
  dire(lisse(m.bon) === lisse(r), ou + ' : on trouve « ' + r + ' », la bonne réponse est « ' + m.bon + ' »');
}
console.log(formes + ' formes de manches relues. ' + (erreurs ? erreurs + ' problème(s)' : 'Tout est jouable.'));
process.exit(erreurs ? 1 : 0);
