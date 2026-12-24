// node verifier.js : contrôle les faits de géographie et les cibles du jeu, à partir des données. Sort en erreur au moindre écart.
//  - chaque ville, chaque monument est bien dans la région annoncée ; les villes sont bien sur leur fleuve ;
//  - les points cardinaux et les directions des trajets sont exacts ;
//  - chaque cible de chaque question se laisse toucher (son point de repère désigne bien elle, pas une voisine)
//    et reste assez loin des autres pour un doigt d'enfant sur un téléphone.
'use strict';
var D = require('./donnees.js'), M = require('./missions.js'), Geo = require('./geo.js'), Des = require('./dessins.js');
require('./petits.js'); require('./grands.js');
var EAUX = require('./donnees-grands.js'), G = Geo.creer(D, M.REPERES, EAUX), R = M.REPERES, erreurs = 0, controles = 0;
function dire(ok, texte) { controles++; if (!ok) { erreurs++; console.log(' RATÉ ' + texte); } else if (process.argv[2] === '-v') console.log('  ok  ' + texte); }
function titre(t) { console.log('\n=== ' + t + ' ==='); }
var LARGEUR_TEL = 390, PX = LARGEUR_TEL / D.vue[0];        // un téléphone tenu droit : la carte fait la largeur de l'écran

titre('Régions');
var ATTENDUES = ['Auvergne-Rhône-Alpes', 'Bourgogne-Franche-Comté', 'Bretagne', 'Centre-Val de Loire', 'Corse', 'Grand Est', 'Hauts-de-France', 'Île-de-France', 'Normandie', 'Nouvelle-Aquitaine', 'Occitanie', 'Pays de la Loire', 'Provence-Alpes-Côte d’Azur'];
dire(D.regions.map(function (r) { return r.nom; }).sort(function (a, b) { return a.localeCompare(b, 'fr'); }).join('|') === ATTENDUES.slice().sort(function (a, b) { return a.localeCompare(b, 'fr'); }).join('|'), 'les 13 régions de métropole portent leurs noms actuels : ' + D.regions.map(function (r) { return r.nom; }).join(', '));
D.regions.forEach(function (r) { var ici = G.regionIci(r.centre[0], r.centre[1]); dire(ici && ici.id === r.id, 'le repère de ' + r.nom + ' est dans la région'); dire(!!M.AIDE_REGION[r.id], r.nom + ' a son explication'); });

titre('Villes : chacune dans sa région');
var CHEF = { paris: 'idf', marseille: 'paca', lyon: 'ara', toulouse: 'occ', nice: 'paca', nantes: 'pdl', strasbourg: 'ges', bordeaux: 'naq', lille: 'hdf', rennes: 'bre', brest: 'bre', clermont: 'ara', dijon: 'bfc', orleans: 'cvl', rouen: 'nor', ajaccio: 'cor', montpellier: 'occ' };
D.villes.forEach(function (v) {
  var r = G.regionIci(v.x, v.y);
  dire(r && r.id === v.region && CHEF[v.id] === v.region, v.nom + ' (' + v.lat + ' N, ' + v.lon + ' E) est en ' + (r ? r.nom : 'mer !') + ', attendu : ' + CHEF[v.id]);
});
Object.keys(R.lieux).forEach(function (k) { var l = R.lieux[k], r = G.regionIci(l.x, l.y); dire(r && r.id === l.region, l.nom + ' est en ' + (r ? r.nom : 'mer !') + ', attendu : ' + l.region); dire(Des.g(l.dessin).length > 50, l.nom + ' a son dessin'); });

titre('Fleuves');
function distVilleFleuve(v, f) { var o = G.index['ville:' + v]; return G.distLigne(o.x, o.y, G.index['fleuve:' + f].pts); }
[['paris', 'seine'], ['rouen', 'seine'], ['nantes', 'loire'], ['orleans', 'loire'], ['lyon', 'rhone'], ['toulouse', 'garonne'], ['bordeaux', 'garonne']].forEach(function (c) {
  var d = distVilleFleuve(c[0], c[1]); dire(d < 12, c[0] + ' est sur ' + c[1] + ' (écart ' + d.toFixed(1) + ' unités, soit ' + (d * 1.1).toFixed(0) + ' km environ)');
});
[['paris', 'loire'], ['toulouse', 'rhone'], ['nantes', 'seine'], ['bordeaux', 'loire']].forEach(function (c) { dire(distVilleFleuve(c[0], c[1]) > 60, c[0] + ' n’est pas sur ' + c[1]); });
var MER_DE = { seine: 'manche', loire: 'atlantique', garonne: 'atlantique', rhone: 'mediterranee' }, SOURCE = { seine: null, loire: 'central', garonne: 'pyrenees', rhone: 'alpes' };
D.fleuves.forEach(function (f) {
  var n = f.pts.length, fin = [f.pts[n - 2], f.pts[n - 1]], deb = [f.pts[0], f.pts[1]], b = G.index['bouche:' + f.id];
  var km = G.longueur(f.pts) * 111 / D.proj.k;
  dire(Math.hypot(fin[0] - b.x, fin[1] - b.y) < 95, f.nom + ' finit près de son embouchure (' + Math.hypot(fin[0] - b.x, fin[1] - b.y).toFixed(0) + ' unités)');
  var mer = null; [[0, 0], [-14, 0], [14, 0], [0, -14], [0, 14], [-24, -10], [-24, 10], [10, 24]].forEach(function (d) { var x = b.x + d[0], y = b.y + d[1]; if (!mer && !G.regionIci(x, y) && !G.paysIci(x, y)) mer = G.merIci(x, y); });
  dire(mer === MER_DE[f.id], f.nom + ' se jette dans ' + mer + ' (attendu ' + MER_DE[f.id] + ')');
  if (SOURCE[f.id]) { var m = G.massifIci(deb[0], deb[1]); dire(m && m.id === SOURCE[f.id], f.nom + ' prend sa source dans le massif ' + (m ? m.id : 'aucun') + ' (attendu ' + SOURCE[f.id] + ')'); }
  console.log('       ' + f.nom + ' : tracé de ' + Math.round(km) + ' km à vol de ligne simplifiée');
  f._km = km;
});
var parLongueur = D.fleuves.slice().sort(function (a, b) { return b._km - a._km; });
dire(parLongueur[0].id === 'loire', 'la Loire est le plus long des quatre tracés (' + parLongueur.map(function (f) { return f.id + ' ' + Math.round(f._km); }).join(', ') + ')');
// le tracé de Natural Earth, lissé, gomme les méandres : il est plus court que le fleuve réel (1 006 km), mais du bon ordre de grandeur
dire(parLongueur[0]._km > 750 && parLongueur[0]._km < 1010, 'le tracé lissé de la Loire fait ' + Math.round(parLongueur[0]._km) + ' km, pour 1 006 km en réalité');

titre('Massifs, mers, pays');
function latlon(lat, lon) { return [G.X(lon), G.Y(lat)]; }
[['alpes', 45.833, 6.865, 'le mont Blanc'], ['alpes', R.lieux.blanc.lat, R.lieux.blanc.lon, 'l’épingle du mont Blanc'], ['pyrenees', 42.63, 0.66, 'l’Aneto'], ['central', 45.77, 2.96, 'le puy de Dôme'], ['vosges', 47.9, 7.1, 'le Grand Ballon'], ['jura', 46.27, 5.94, 'le crêt de la Neige']].forEach(function (c) {
  var p = latlon(c[1], c[2]), m = G.massifIci(p[0], p[1]); dire(m && m.id === c[0], c[3] + ' est dans le massif ' + (m ? m.id : 'aucun') + ' (attendu ' + c[0] + ')');
});
D.massifs.forEach(function (m) { dire(G.cible(m.centre[0], m.centre[1], ['massif:alpes', 'massif:pyrenees', 'massif:central', 'massif:vosges', 'massif:jura']) === 'massif:' + m.id, 'le repère de ' + m.nom + ' désigne ce massif'); });
[['manche', 49.9, -0.5], ['manche', 49.3, -3.6], ['atlantique', 46.0, -2.5], ['atlantique', 44.0, -1.6], ['mediterranee', 43.0, 4.0], ['mediterranee', 43.3, 7.6]].forEach(function (c) {
  var p = latlon(c[1], c[2]); dire(!G.regionIci(p[0], p[1]) && !G.paysIci(p[0], p[1]) && G.merIci(p[0], p[1]) === c[0], 'le point ' + c[1] + ' N ' + c[2] + ' E est dans ' + c[0]);
});
var CAPITALES = { esp: [41.65, -0.88], ita: [45.07, 7.69], che: [46.95, 7.45], deu: [49.0, 8.4], bel: [50.85, 4.35], lux: [49.61, 6.13], gbr: [51.28, 1.08], and: [42.51, 1.52] };   // une ville de chaque pays, dans le cadre
Object.keys(CAPITALES).forEach(function (k) { var p = latlon(CAPITALES[k][0], CAPITALES[k][1]), q = G.paysIci(p[0], p[1]); dire(q && q.id === k, 'une ville connue de ' + k + ' tombe bien dans ' + (q ? q.nom : 'la mer')); });
var z = R.zones;
dire(G.cible(z.mer.x, z.mer.y, ['zone:mer', 'zone:terre']) === 'zone:mer' && G.cible(z.terre.x, z.terre.y, ['zone:mer', 'zone:terre']) === 'zone:terre', 'repères mer et terre');
['mer', 'montagne', 'campagne'].forEach(function (k) { dire(G.cible(z[k].x, z[k].y, ['zone:mer', 'zone:montagne', 'zone:campagne']) === 'zone:' + k, 'repère ' + k); });
R.decor.arbres.forEach(function (p) { var q = latlon(p[0], p[1]), r = G.regionIci(q[0], q[1]); dire(r && !G.massifIci(q[0], q[1]), 'un arbre du décor est en plaine, en France (' + p + ')'); });
R.decor.voiliers.concat(R.decor.poissons).forEach(function (p) { var q = latlon(p[0], p[1]); dire(!G.regionIci(q[0], q[1]) && !G.paysIci(q[0], q[1]), 'un voilier ou un poisson du décor est en mer (' + p + ')'); });

titre('Outre-mer');
var OM = { guadeloupe: [16.25, -61.55, 'N'], martinique: [14.65, -61.0, 'N'], guyane: [4.0, -53.0, 'N'], reunion: [-21.1, 55.5, 'S'], mayotte: [-12.8, 45.15, 'S'] };
D.outremer.forEach(function (o) { var a = OM[o.id]; dire(Math.abs(o.lat - a[0]) < 0.6 && Math.abs(o.lon - a[1]) < 0.6, o.nom + ' est à ' + o.lat + ' / ' + o.lon + ' (attendu ' + a[0] + ' / ' + a[1] + ')'); dire(!!M.AIDE_OM[o.id], o.nom + ' a son explication'); });
dire(G.index['om:martinique'].lat < G.index['om:guadeloupe'].lat, 'la Martinique est au sud de la Guadeloupe');
dire(G.index['om:reunion'].lon > 47 && G.index['om:mayotte'].lon < 47, 'La Réunion est à l’est de Madagascar, Mayotte à l’ouest');

titre('Points cardinaux et trajets');
function extreme(ids, f) { return ids.slice().sort(function (a, b) { return f(G.index[b]) - f(G.index[a]); })[0]; }
var b1 = M[7][0], card = b1.questions[0].cibles;
dire(extreme(card, function (v) { return v.lat; }) === b1.questions[0].bon, 'la ville la plus au nord : ' + b1.questions[0].bon);
dire(extreme(card, function (v) { return -v.lat; }) === b1.questions[1].bon, 'la ville la plus au sud : ' + b1.questions[1].bon);
dire(extreme(card, function (v) { return v.lon; }) === b1.questions[2].bon, 'la ville la plus à l’est : ' + b1.questions[2].bon);
dire(extreme(card, function (v) { return -v.lon; }) === b1.questions[3].bon, 'la ville la plus à l’ouest : ' + b1.questions[3].bon);
var fr = G.index['zone:terre'], CAP = { nord: 0, est: 90, sud: 180, ouest: 270 };
function ecart(a, b) { var d = Math.abs(a - b) % 360; return d > 180 ? 360 - d : d; }
function capXY(a, b) { return (Math.atan2(b[0] - a[0], a[1] - b[1]) * 180 / Math.PI + 360) % 360; }
[['espagne', 'pays:esp'], ['allemagne', 'pays:deu'], ['belgique', 'pays:bel'], ['atlantique', 'mer:atlantique'], ['mediterranee', 'mer:mediterranee'], ['suisse', 'pays:che'], ['royaume-uni', 'pays:gbr']].forEach(function (c) {
  var q = b1.questions.filter(function (x) { return x.id === c[0]; })[0], a = capXY([fr.x, fr.y], G.centre(c[1]));
  dire(ecart(a, CAP[q.bon]) <= 50, c[0] + ' est au cap ' + Math.round(a) + '° depuis le centre de la France : « ' + q.bon + ' »');
});
var h = M[4][6].questions;
dire(extreme(h[0].cibles, function (v) { return v.lat; }) === h[0].bon && extreme(h[1].cibles, function (v) { return -v.lat; }) === h[1].bon, '4 ans : la ville tout en haut est Lille, tout en bas Marseille');
var mil = h[2].cibles.slice().sort(function (a, b) { var c = [D.vue[0] * 0.47, D.vue[1] * 0.5]; return Math.hypot(G.index[a].x - c[0], G.index[a].y - c[1]) - Math.hypot(G.index[b].x - c[0], G.index[b].y - c[1]); })[0];
dire(mil === h[2].bon, '4 ans : la ville la plus au milieu est ' + mil);
M[7][5].questions.forEach(function (q) {
  if (q.arrivee) { var a = G.cap('ville:' + q.depart, 'ville:' + q.arrivee); dire(ecart(a, CAP[q.bon]) <= 25, 'de ' + q.depart + ' à ' + q.arrivee + ' : cap ' + Math.round(a) + '°, « ' + q.bon + ' »'); }
  else {
    var bon = G.cap('ville:' + q.depart, q.bon); dire(ecart(bon, CAP[q.cap]) <= 25, 'de ' + q.depart + ' vers ' + q.cap + ' : ' + q.bon + ' est au cap ' + Math.round(bon) + '°');
    q.cibles.forEach(function (c) { if (c === q.bon) return; var e = ecart(G.cap('ville:' + q.depart, c), CAP[q.cap]); dire(e >= 40, '   ' + c + ' n’est pas vers ' + q.cap + ' (écart ' + Math.round(e) + '°)'); });
    dire(q.cibles.indexOf('ville:' + q.depart) < 0, '   la ville de départ n’est pas proposée');
  }
});

titre('Questions : une bonne réponse, des cibles distinctes et touchables');
var total = 0;
[3, 4, 7, 9].forEach(function (age) {
  var liste = M[age];
  dire(liste.length >= (age === 3 ? 6 : age === 9 ? 11 : 8), age + ' ans : ' + liste.length + ' étapes');
  dire(liste.map(function (m) { return m.id; }).filter(function (x, i, t) { return t.indexOf(x) === i; }).length === liste.length, age + ' ans : identifiants d’étapes uniques');
  liste.forEach(function (m, i) {
    var nom = age + ' ans étape ' + (i + 1) + ' « ' + m.titre + ' »';
    // le tirage au sort : chaque lot a de quoi tirer, et il reste assez de questions quelle que soit la partie
    var posees = m.questions.length;
    Object.keys(m.tire || {}).forEach(function (lot) {
      var n = m.questions.filter(function (q) { return q.lot === lot; }).length;
      dire(n > m.tire[lot], nom + ' : le lot « ' + lot + ' » a ' + n + ' questions pour en tirer ' + m.tire[lot]);
      posees -= n - m.tire[lot];
    });
    dire(age === 3 ? posees === 3 : posees >= 4 && posees <= 12, nom + ' : ' + posees + ' questions posées (sur ' + m.questions.length + '), toutes à réussir du premier coup');
    dire(m.id === 'b11' || m.id === 'c11' || (!!m.retiens && m.retiens.length > 30), nom + ' : une phrase à retenir');
    dire(m.questions.map(function (q) { return q.id; }).filter(function (x, k, t) { return t.indexOf(x) === k; }).length === m.questions.length, nom + ' : identifiants de questions uniques');
    dire(Des.g(m.icone).length > 50 && !!m.intro, nom + ' : icône et introduction');
    m.questions.forEach(function (q) {
      total++;
      // avec des leurres tirés au sort, on contrôle la bonne réponse et tous les leurres possibles
      var qn = nom + ' / ' + q.id, ids = q.leurres ? [q.bon].concat(q.leurres.parmi) : q.cibles || q.choix.map(function (c) { return c.id; });
      if (q.leurres) dire(q.leurres.n >= 2 && q.leurres.parmi.length > q.leurres.n, qn + ' : ' + q.leurres.n + ' leurres tirés parmi ' + q.leurres.parmi.length);
      // jamais deux réponses seulement (on gagnerait une fois sur deux au hasard), sauf le tri « mer ou terre » des 4 ans, qui n'en a que deux par nature
      dire((q.leurres ? q.leurres.n + 1 : ids.length) >= 3 || age === 3 || m.id === 'a1', qn + ' : au moins trois réponses possibles');
      dire(!!q.t && !!q.aide && q.aide.length > (age === 3 ? 11 : 15), qn + ' : consigne et aide');
      dire(ids.indexOf(q.bon) > -1 && ids.filter(function (x) { return x === q.bon; }).length === 1 && ids.length >= 2, qn + ' : une seule bonne réponse parmi ' + ids.length);
      dire(ids.filter(function (x, k, t) { return t.indexOf(x) === k; }).length === ids.length, qn + ' : pas de cible en double');
      if (q.montre) dire(Des.g(q.montre).length > 50, qn + ' : dessin « ' + q.montre + ' »');
      if (q.choix) { q.choix.forEach(function (c) { if (c.dessin) dire(Des.g(c.dessin).length > 50, qn + ' : dessin ' + c.dessin); if (c.om) dire(!!G.index['om:' + c.id], qn + ' : silhouette ' + c.id); }); return; }
      var c = q.calques || m.calques || {};
      ids.forEach(function (id) {
        var p = G.centre(id);
        dire(!!p, qn + ' : la cible ' + id + ' existe');
        if (!p) return;
        dire(p[0] > 30 && p[1] > 30 && p[0] < D.vue[0] - 30 && p[1] < D.vue[1] - 30, qn + ' : ' + id + ' est dans le cadre (' + Math.round(p[0]) + ', ' + Math.round(p[1]) + ')');
        dire(G.cible(p[0], p[1], ids) === id, qn + ' : toucher le repère de ' + id + ' désigne bien ' + id + ' (et non ' + G.cible(p[0], p[1], ids) + ')');
        // un doigt qui dévie de 9 px sur un téléphone doit encore désigner la même cible
        var marge = 9 / PX, ok = [[marge, 0], [-marge, 0], [0, marge], [0, -marge]].filter(function (d) { return G.cible(p[0] + d[0], p[1] + d[1], ids) === id; }).length;
        dire(ok >= (id.indexOf('fleuve:') === 0 ? 2 : id === 'pays:lux' || id === 'pays:and' ? 3 : 4), qn + ' : ' + id + ' tolère un doigt qui dévie (' + ok + '/4)');
        if (/^ville:/.test(id) && c.villes && !q.seules) dire(c.villes.indexOf(id.slice(6)) > -1 || !c.noms, qn + ' : ' + id + ' est dessinée sur la carte de l’étape');
        if (/^fleuve:/.test(id)) dire((c.fleuves || []).indexOf(id.slice(7)) > -1, qn + ' : ' + id + ' est dessiné');
        if (/^massif:/.test(id) || id === 'zone:montagne') dire(!!c.massifs, qn + ' : les massifs sont dessinés');
        if (/^lieu:/.test(id)) dire((c.lieux || []).indexOf(id.slice(5)) > -1, qn + ' : ' + id + ' a son épingle');
        if (/^bouche:/.test(id)) dire(!!c.bouches, qn + ' : les embouchures sont dessinées');
      });
      var pts = ids.filter(function (id) { return /^(ville|lieu|bouche):/.test(id); });
      pts.forEach(function (a, k) { pts.slice(k + 1).forEach(function (b) {
        var d = Math.hypot(G.index[a].x - G.index[b].x, G.index[a].y - G.index[b].y);
        dire(d * PX >= 33.5, qn + ' : ' + a + ' et ' + b + ' sont à ' + Math.round(d * PX) + ' px l’une de l’autre sur un téléphone (34 px au moins)');
      }); });
      if (q.depart) dire(!!G.index['ville:' + q.depart], qn + ' : ville de départ');
      if (q.fleuve) dire(q.bon === 'bouche:' + q.fleuve && R.bouches[q.fleuve].fleuve === q.fleuve, qn + ' : le fleuve éclairé mène à la bonne embouchure');
    });
  });
});
// les réponses « en clair » : chaque question nommée répond bien à son nom
M[7][1].questions.forEach(function (q) { dire(q.bon === 'ville:' + q.id && q.t.indexOf(G.index[q.bon].nom) > -1, 'villes : « ' + q.t + ' » → ' + q.bon); });
M[7][6].questions.concat(M[7][7].questions.slice(0, 6)).forEach(function (q) { dire(q.bon === 'region:' + q.id, 'régions : « ' + q.t + ' » → ' + q.bon); });
[['q-marseille', 'marseille'], ['q-toulouse', 'toulouse']].forEach(function (c) { var q = M[7][7].questions.filter(function (x) { return x.id === c[0]; })[0]; dire(q.bon === 'region:' + G.index['ville:' + c[1]].region, 'régions : ' + c[1] + ' → ' + q.bon); });
M[7][8].questions.forEach(function (q) { dire(q.bon === 'lieu:' + q.id && q.montre === q.id, 'trésors : « ' + q.t + ' » → ' + q.bon); });
M[4][2].questions.concat([M[4][6].questions[3], M[4][7].questions[4]]).forEach(function (q) { dire(q.bon === 'ville:paris', '4 ans : « ' + q.t + ' » → Paris'); });
M[4][0].questions.forEach(function (q) { dire(q.bon === ({ bateau: 'zone:mer', poisson: 'zone:mer', dauphin: 'zone:mer', vache: 'zone:terre', maison: 'zone:terre', arbre: 'zone:terre', tracteur: 'zone:terre', poule: 'zone:terre' })[q.id], '4 ans mer ou terre : ' + q.id + ' → ' + q.bon); });
M[4][1].questions.forEach(function (q) { dire(q.bon === ({ mer: 'mer', montagne: 'montagne', ville: 'ville', campagne: 'campagne', neige: 'montagne', sable: 'mer', immeubles: 'ville', ferme: 'campagne', voilier: 'mer', voitures: 'ville' })[q.id], '4 ans paysages : ' + q.id + ' → ' + q.bon); });
M[4][3].questions.forEach(function (q) { dire(q.bon === ({ dauphin: 'mer', poisson: 'mer', marmotte: 'montagne', bouquetin: 'montagne', vache: 'campagne', poule: 'campagne' })[q.id], '4 ans animaux : ' + q.id + ' → ' + q.bon); });

titre('Repères de l’aide, source de la Seine');
Object.keys(R.centres).forEach(function (id) { var p = G.centre(id), r = G.regionIci(p[0], p[1]); dire(!!r, 'le repère de ' + id + ' est en France (' + (r ? r.nom : 'hors de France') + ')'); });
var seine = G.index['fleuve:seine'].pts, src = G.regionIci(seine[0], seine[1]); dire(src && src.id === 'bfc', 'la Seine naît en ' + (src ? src.nom : '?') + ' (attendu : Bourgogne-Franche-Comté)');

titre('Typographie française');
// tous les textes montrés à l'enfant : espaces insécables avant ? ! : ; et dans les guillemets, apostrophes courbes, points de suspension, pas de double espace
var textes = [];
(function ramasser(o, chemin) { Object.keys(o).forEach(function (k) { if (typeof o[k] === 'string') { if (!/^(id|bon|icone|montre|dessin|lot|fleuve|depart|arrivee|cap|revele|demo|region|voisine|distances|surFleuve|intrus|moitie|type|unite)$/.test(k) && !/^(cibles|ref|parmi|villes|fleuves|lieux)\./.test(chemin + k + '.') && !/(^|\.)(cibles|ref|parmi|villes|fleuves|lieux|suite|regle|etapes|affluent|survol|ecart|heure|avion)\./.test(chemin)) textes.push([chemin + k, o[k]]); } else if (o[k] && typeof o[k] === 'object') ramasser(o[k], chemin + k + '.'); }); })(
  { 3: M[3], 4: M[4], 7: M[7], 9: M[9], AIDE_EAU: M.AIDE_EAU, lieux: R.lieux, bouches: R.bouches, mers: R.mers, NOM_OM: M.NOM_OM, AIDE_OM: M.AIDE_OM, AIDE_VILLE: M.AIDE_VILLE, AIDE_FLEUVE: M.AIDE_FLEUVE, AIDE_MASSIF: M.AIDE_MASSIF, AIDE_REGION: M.AIDE_REGION, AIDE_VOISIN: M.AIDE_VOISIN, TRESORS: M.TRESORS, NOM_MASSIF: M.NOM_MASSIF, NOM_REGION: M.NOM_REGION }, '');
var fautes = 0;
textes.forEach(function (c) {
  var t = c[1], f = [];
  if (/[ ][?!;:»]/.test(t)) f.push('espace ordinaire avant une ponctuation haute');
  if (/[^\u00a0\s(«][?!;]/.test(t.replace(/\u00a0[?!;]/g, ''))) f.push('ponctuation haute collée au mot');
  if (/« /.test(t)) f.push('espace ordinaire après «');
  if (/['"]/.test(t)) f.push('apostrophe ou guillemet droit');
  if (/\.\.\./.test(t)) f.push('trois points au lieu de …');
  if (/  /.test(t)) f.push('double espace');
  if (/\d \d{3}/.test(t)) f.push('nombre sans espace insécable');
  if (/(^|[.!?]\s)[a-zàâçéèêëîïôûùüÿœæ]/.test(t) && /[.!?]$/.test(t) && t.length > 25) f.push('phrase sans majuscule');
  if (f.length) { fautes++; console.log(' RATÉ ' + c[0] + ' : ' + f.join(', ') + ' : « ' + t + ' »'); }
});
dire(fautes === 0, 'typographie : ' + textes.length + ' textes relus, ' + fautes + ' en faute');
dire(textes.length > 400, 'typographie : assez de textes relus (' + textes.length + ')');

require('./outils/preuves-grands.js')(dire, titre, D, M, G, EAUX, Des);

console.log('\n' + total + ' questions, ' + controles + ' contrôles, ' + erreurs + ' écart(s).');
process.exit(erreurs ? 1 : 0);
