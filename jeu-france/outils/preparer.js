// Prépare donnees.js à partir des couches Natural Earth (domaine public). Voir ../SOURCES.md.
//   node outils/preparer.js <dossier des GeoJSON Natural Earth> <chemin de l'exécutable mapshaper>
// mapshaper (https://github.com/mbloch/mapshaper, licence MPL-2.0) n'est utilisé qu'ici, pour fusionner les
// départements en régions et simplifier les contours ; le jeu lui-même ne dépend de rien.
'use strict';
var fs = require('fs'), path = require('path'), os = require('os'), cp = require('child_process');
var SRC = process.argv[2], MS = process.argv[3];
if (!SRC || !MS) { console.error('usage : node preparer.js <dossier NE> <mapshaper>'); process.exit(1); }
var TMP = fs.mkdtempSync(path.join(os.tmpdir(), 'france-'));
function ne(nom) { return path.join(SRC, nom + '.geojson'); }
function ms(args) { cp.execFileSync(MS, args, { stdio: ['ignore', 'ignore', 'inherit'] }); }
function lire(f) { var j = JSON.parse(fs.readFileSync(f, 'utf8')); return j.features || (j.geometries || []).map(function (g) { return { properties: {}, geometry: g }; }); }

// ---- la projection : équirectangulaire resserrée à la latitude du milieu de la France (46,5° N) ----
var OUEST = -6.6, EST = 10.6, NORD = 51.7, SUD = 40.9, K = 100, COS = Math.cos(46.5 * Math.PI / 180);
function X(lon) { return (lon - OUEST) * COS * K; }
function Y(lat) { return (NORD - lat) * K; }
var VUE = [Math.round(X(EST)), Math.round(Y(SUD))];
function r1(v) { return Math.round(v * 10) / 10; }
function anneau(a, fx, fy) {          // un anneau GeoJSON -> [x,y,x,y...] sans le point de fermeture ni les doublons
  var o = [], px, py;
  a.forEach(function (p, i) {
    var x = r1(fx(p[0])), y = r1(fy(p[1]));
    if (i && x === px && y === py) return; o.push(x, y); px = x; py = y;
  });
  var n = o.length; if (n >= 4 && o[0] === o[n - 2] && o[1] === o[n - 1]) o.length = n - 2;
  return o;
}
function aire(o) { var s = 0, n = o.length / 2; for (var i = 0; i < n; i++) { var j = (i + 1) % n; s += o[2 * i] * o[2 * j + 1] - o[2 * j] * o[2 * i + 1]; } return Math.abs(s) / 2; }
function polys(geom, fx, fy, mini) {  // seulement les anneaux extérieurs (pas de trou utile à cette échelle), les plus grands d'abord
  var liste = geom.type === 'Polygon' ? [geom.coordinates] : geom.coordinates, o = [];
  liste.forEach(function (p) { var a = anneau(p[0], fx || X, fy || Y); if (a.length >= 6 && aire(a) >= (mini || 0)) o.push(a); });
  return o.sort(function (a, b) { return aire(b) - aire(a); });
}
function dedans(x, y, o) { var c = false, n = o.length / 2; for (var i = 0, j = n - 1; i < n; j = i++) { var xi = o[2 * i], yi = o[2 * i + 1], xj = o[2 * j], yj = o[2 * j + 1]; if ((yi > y) !== (yj > y) && x < (xj - xi) * (y - yi) / (yj - yi) + xi) c = !c; } return c; }
function centre(o) {                  // le point le plus à l'intérieur (grille grossière) : là où poser un nom
  var x0 = 1e9, x1 = -1e9, y0 = 1e9, y1 = -1e9, i, n = o.length / 2;
  for (i = 0; i < n; i++) { x0 = Math.min(x0, o[2 * i]); x1 = Math.max(x1, o[2 * i]); y0 = Math.min(y0, o[2 * i + 1]); y1 = Math.max(y1, o[2 * i + 1]); }
  var best = null, bd = -1, pas = Math.max(x1 - x0, y1 - y0) / 40;
  for (var x = x0; x <= x1; x += pas) for (var y = y0; y <= y1; y += pas) {
    if (!dedans(x, y, o)) continue;
    var d = 1e9; for (i = 0; i < n; i++) { var j = (i + 1) % n; d = Math.min(d, distSeg(x, y, o[2 * i], o[2 * i + 1], o[2 * j], o[2 * j + 1])); }
    if (d > bd) { bd = d; best = [Math.round(x), Math.round(y)]; }
  }
  return best;
}
function distSeg(px, py, ax, ay, bx, by) { var dx = bx - ax, dy = by - ay, t = dx || dy ? ((px - ax) * dx + (py - ay) * dy) / (dx * dx + dy * dy) : 0; t = Math.max(0, Math.min(1, t)); return Math.hypot(px - ax - t * dx, py - ay - t * dy); }

var BOITE = 'bbox=' + [OUEST - 0.3, SUD - 0.3, EST + 0.3, NORD + 0.3].join(',');

// ---- 1. les 13 régions de métropole : fusion des départements (champ « region » de Natural Earth) ----
var fReg = path.join(TMP, 'regions.json');
ms([ne('ne_10m_admin_1_states_provinces'), '-filter', "admin=='France' && type_en=='Metropolitan department'", '-dissolve', 'region',
  '-simplify', 'dp', 'interval=1500', 'keep-shapes', '-o', 'precision=0.0001', fReg]);
var NOMS = { "Provence-Alpes-Côte-d'Azur": ['paca', 'Provence-Alpes-Côte d’Azur'], 'Hauts-de-France': ['hdf'], 'Grand Est': ['ges'], 'Auvergne-Rhône-Alpes': ['ara'],
  'Nouvelle-Aquitaine': ['naq'], 'Occitanie': ['occ'], 'Bourgogne-Franche-Comté': ['bfc'], 'Pays de la Loire': ['pdl'], 'Bretagne': ['bre'], 'Normandie': ['nor'],
  'Corse': ['cor'], 'Centre-Val de Loire': ['cvl'], 'Île-de-France': ['idf'] };
var regions = lire(fReg).map(function (f) {
  var n = NOMS[f.properties.region]; if (!n) throw new Error('région inconnue : ' + f.properties.region);
  var p = polys(f.geometry, X, Y, 6);
  return { id: n[0], nom: n[1] || f.properties.region, polys: p, centre: centre(p[0]) };
});
if (regions.length !== 13) throw new Error('13 régions attendues, ' + regions.length + ' trouvées');

// ---- 2. les pays voisins ----
var PAYS = { Spain: ['esp', 'Espagne'], Andorra: ['and', 'Andorre'], Italy: ['ita', 'Italie'], Switzerland: ['che', 'Suisse'], Germany: ['deu', 'Allemagne'],
  Belgium: ['bel', 'Belgique'], Luxembourg: ['lux', 'Luxembourg'], 'United Kingdom': ['gbr', 'Royaume-Uni'], Netherlands: ['nld', 'Pays-Bas'], Monaco: ['mco', 'Monaco'],
  Liechtenstein: ['lie', 'Liechtenstein'], Austria: ['aut', 'Autriche'], Jersey: ['jey', 'Jersey'], Guernsey: ['ggy', 'Guernesey'] };
var fPays = path.join(TMP, 'pays.json');
ms([ne('ne_10m_admin_0_countries'), '-filter', "['" + Object.keys(PAYS).join("','") + "'].indexOf(ADMIN) > -1", '-clip', BOITE,
  '-simplify', 'dp', 'interval=1500', 'keep-shapes', '-o', 'precision=0.0001', fPays]);
var pays = lire(fPays).map(function (f) {
  var n = PAYS[f.properties.ADMIN], p = polys(f.geometry, X, Y, n[0] === 'mco' ? 0 : 4);
  return { id: n[0], nom: n[1], polys: p, centre: centre(p[0]) };
});

// ---- 3. les quatre fleuves, de la source à la mer ----
var rivieres = lire(ne('ne_10m_rivers_lake_centerlines'));
function troncons(nom, lac) {
  var t = [];
  rivieres.forEach(function (f) {
    var p = f.properties, ok = p.name === nom || (lac && /Lake Centerline/.test(p.featurecla) && p.name === lac);
    if (!ok || !f.geometry) return;
    (f.geometry.type === 'LineString' ? [f.geometry.coordinates] : f.geometry.coordinates).forEach(function (s) { if (s.length > 1) t.push(s); });
  });
  return t;
}
function chaine(t, depart, sauf) {    // recolle les tronçons bout à bout depuis la source ; « sauf » écarte un bras
  var reste = t.filter(function (s) { return !sauf || !sauf(s); }), ligne = [], fin = depart;
  for (;;) {
    var k = -1, bd = 0.08, inv = false;
    reste.forEach(function (s, i) {
      var d1 = Math.hypot(s[0][0] - fin[0], s[0][1] - fin[1]), d2 = Math.hypot(s[s.length - 1][0] - fin[0], s[s.length - 1][1] - fin[1]);
      if (d1 < bd) { bd = d1; k = i; inv = false; } if (d2 < bd) { bd = d2; k = i; inv = true; }
    });
    if (k < 0) break;
    var s = reste.splice(k, 1)[0]; if (inv) s = s.slice().reverse();
    ligne = ligne.concat(s); fin = s[s.length - 1];
  }
  return ligne;
}
function simplifier(l, tol) {         // Douglas-Peucker sur la ligne projetée
  var pts = l.map(function (p) { return [X(p[0]), Y(p[1])]; }), garde = new Array(pts.length).fill(false); garde[0] = garde[pts.length - 1] = true;
  (function dp(a, b) { var m = -1, md = tol; for (var i = a + 1; i < b; i++) { var d = distSeg(pts[i][0], pts[i][1], pts[a][0], pts[a][1], pts[b][0], pts[b][1]); if (d > md) { md = d; m = i; } } if (m > 0) { garde[m] = true; dp(a, m); dp(m, b); } })(0, pts.length - 1);
  var o = []; pts.forEach(function (p, i) { if (garde[i]) o.push(r1(p[0]), r1(p[1])); }); return o;
}
var fleuves = [
  { id: 'seine', nom: 'la Seine', court: 'Seine', l: chaine(troncons('Seine'), [4.71, 47.51]) },
  { id: 'loire', nom: 'la Loire', court: 'Loire', l: chaine(troncons('Loire'), [4.19, 44.83]) },
  { id: 'garonne', nom: 'la Garonne', court: 'Garonne', l: chaine(troncons('Garonne'), [0.92, 42.65]) },
  // le Rhône traverse le lac Léman ; en Camargue on suit le Grand Rhône (le bras principal), pas le Petit Rhône
  { id: 'rhone', nom: 'le Rhône', court: 'Rhône', l: chaine(troncons('Rhône', 'Rhne'), [8.38, 46.58], function (s) { return Math.abs(s[s.length - 1][0] - 4.40) < 0.02 && Math.abs(s[s.length - 1][1] - 43.45) < 0.02; }) }
];
// Natural Earth arrête le Grand Rhône à Arles-sud (43,58° N) : on le prolonge jusqu'à son embouchure réelle, à Port-Saint-Louis-du-Rhône.
fleuves[3].l.push([4.74, 43.45], [4.85, 43.33]);
fleuves = fleuves.map(function (f) { console.log(f.id, f.l.length, 'points, de', f.l[0], 'à', f.l[f.l.length - 1]); return { id: f.id, nom: f.nom, court: f.court, pts: simplifier(f.l, 0.9) }; });

// ---- 4. les massifs ----
var MASSIFS = { ALPS: ['alpes', 'les Alpes'], PYRENEES: ['pyrenees', 'les Pyrénées'], 'Massif Central': ['central', 'le Massif central'], Vosges: ['vosges', 'les Vosges'], Jura: ['jura', 'le Jura'] };
var fMas = path.join(TMP, 'massifs.json');
ms([ne('ne_10m_geography_regions_polys'), '-filter', "['" + Object.keys(MASSIFS).join("','") + "'].indexOf(NAME) > -1 && REGION=='Europe'", '-clip', BOITE,
  '-simplify', 'dp', 'interval=4000', 'keep-shapes', '-o', 'precision=0.0001', fMas]);
var graine = 7; function alea() { graine = (graine * 16807) % 2147483647; return graine / 2147483647; }
var massifs = lire(fMas).map(function (f) {
  var n = MASSIFS[f.properties.NAME], p = polys(f.geometry, X, Y, 20)[0], monts = [], pas = n[0] === 'vosges' || n[0] === 'jura' ? 24 : 34;
  var bx = [1e9, -1e9, 1e9, -1e9]; for (var i = 0; i < p.length; i += 2) { bx[0] = Math.min(bx[0], p[i]); bx[1] = Math.max(bx[1], p[i]); bx[2] = Math.min(bx[2], p[i + 1]); bx[3] = Math.max(bx[3], p[i + 1]); }
  for (var y = bx[2] + pas / 2, rang = 0; y < bx[3]; y += pas * 0.8, rang++) for (var x = bx[0] + (rang % 2 ? pas / 2 : 0); x < bx[1]; x += pas) {
    var xx = x + (alea() - 0.5) * pas * 0.5, yy = y + (alea() - 0.5) * pas * 0.4;
    if (xx > 6 && yy > 6 && xx < VUE[0] - 6 && yy < VUE[1] - 6 && dedans(xx, yy, p)) monts.push([Math.round(xx), Math.round(yy), Math.round((0.75 + alea() * 0.5) * 100) / 100]);
  }
  return { id: n[0], nom: n[1], poly: p, centre: centre(p), monts: monts };
});
if (massifs.length !== 5) throw new Error('5 massifs attendus, ' + massifs.length);

// ---- 5. les villes (positions de la couche « populated places ») ----
var VILLES = { Paris: ['paris', 'idf'], Marseille: ['marseille', 'paca'], Lyon: ['lyon', 'ara'], Toulouse: ['toulouse', 'occ'], Nice: ['nice', 'paca'], Nantes: ['nantes', 'pdl'],
  Strasbourg: ['strasbourg', 'ges'], Bordeaux: ['bordeaux', 'naq'], Lille: ['lille', 'hdf'], Rennes: ['rennes', 'bre'], Brest: ['brest', 'bre'], 'Clermont-Ferrand': ['clermont', 'ara'],
  Dijon: ['dijon', 'bfc'], 'Orléans': ['orleans', 'cvl'], Rouen: ['rouen', 'nor'], Ajaccio: ['ajaccio', 'cor'], Montpellier: ['montpellier', 'occ'] };
var villes = [];
lire(ne('ne_10m_populated_places_simple')).forEach(function (f) {
  var p = f.properties, v = p.adm0name === 'France' && VILLES[p.name]; if (!v) return;
  villes.push({ id: v[0], nom: p.name, region: v[1], lat: +p.latitude.toFixed(3), lon: +p.longitude.toFixed(3), x: r1(X(p.longitude)), y: r1(Y(p.latitude)) });
});
if (villes.length !== Object.keys(VILLES).length) throw new Error('villes manquantes');

// ---- 6. le monde et l'outre-mer ----
var MO = -100, ME = 80, MN = 62, MS_ = -42, MK = 6;
function MX(lon) { return (lon - MO) * MK; } function MY(lat) { return (MN - lat) * MK; }
var fMonde = path.join(TMP, 'monde.json'), fFr = path.join(TMP, 'fr110.json');
ms([ne('ne_110m_admin_0_countries'), '-clip', 'bbox=' + [MO, MS_, ME, MN].join(','), '-dissolve', '-simplify', 'dp', 'interval=30000', '-o', 'precision=0.01', fMonde]);
ms([ne('ne_110m_admin_0_countries'), '-filter', "ADMIN=='France'", '-o', 'precision=0.01', fFr]);
var terres = []; lire(fMonde).forEach(function (f) { terres = terres.concat(polys(f.geometry, MX, MY, 6)); });
var france110 = polys(lire(fFr)[0].geometry, MX, MY, 0);
var OM = { 'Guadeloupe': ['guadeloupe', 'la Guadeloupe'], 'Martinique': ['martinique', 'la Martinique'], 'Guyane française': ['guyane', 'la Guyane'], 'La Réunion': ['reunion', 'La Réunion'], 'Mayotte': ['mayotte', 'Mayotte'] };
var fOm = path.join(TMP, 'om.json');
ms([ne('ne_10m_admin_1_states_provinces'), '-filter', "admin=='France' && type_en=='Overseas department'", '-simplify', 'dp', 'interval=300', 'keep-shapes', '-o', 'precision=0.0001', fOm]);
var outremer = lire(fOm).map(function (f) {
  var n = OM[f.properties.name]; if (!n) throw new Error('outre-mer inconnu : ' + f.properties.name);
  var b = [1e9, -1e9, 1e9, -1e9];
  (f.geometry.type === 'Polygon' ? [f.geometry.coordinates] : f.geometry.coordinates).forEach(function (p) { p[0].forEach(function (c) { b[0] = Math.min(b[0], c[0]); b[1] = Math.max(b[1], c[0]); b[2] = Math.min(b[2], c[1]); b[3] = Math.max(b[3], c[1]); }); });
  var lat = (b[2] + b[3]) / 2, lon = (b[0] + b[1]) / 2, c = Math.cos(lat * Math.PI / 180), l = (b[1] - b[0]) * c, h = b[3] - b[2], e = 100 / Math.max(l, h);
  var p = polys(f.geometry, function (x) { return (x - b[0]) * c * e + (100 - l * e) / 2; }, function (y) { return (b[3] - y) * e + (100 - h * e) / 2; }, 3);
  return { id: n[0], nom: n[1], polys: p, lat: +lat.toFixed(2), lon: +lon.toFixed(2), x: r1(MX(lon)), y: r1(MY(lat)), largeurKm: Math.round(l * 111) };
});
if (outremer.length !== 5) throw new Error('5 départements d’outre-mer attendus');

var D = { vue: VUE, proj: { ouest: OUEST, nord: NORD, k: K, cos: +COS.toFixed(6) }, regions: regions, pays: pays, fleuves: fleuves, massifs: massifs, villes: villes,
  monde: { vue: [Math.round(MX(ME)), Math.round(MY(MS_))], proj: { ouest: MO, nord: MN, k: MK }, terres: terres, france: france110 }, outremer: outremer };
var txt = '// Fichier fabriqué par outils/preparer.js à partir de Natural Earth (domaine public) : ne pas modifier à la main. Voir SOURCES.md.\n' +
  '(function (r) { var D = ' + JSON.stringify(D) + ';\n  if (typeof module !== "undefined" && module.exports) module.exports = D; else r.DONNEES = D; })(this);\n';
fs.writeFileSync(path.join(__dirname, '..', 'donnees.js'), txt);
var n = 0; regions.concat(pays).forEach(function (r) { r.polys.forEach(function (p) { n += p.length / 2; }); });
console.log('donnees.js :', Math.round(txt.length / 1024), 'ko ;', n, 'points de contours ;', regions.length, 'régions,', pays.length, 'pays,', villes.length, 'villes');
