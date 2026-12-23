// Sort de world-atlas (Natural Earth, domaine public) ce dont textures.py a besoin : les terres au 1:50 000 000
// et les contours de quelques pays. Usage : node extraire.js <dossier node_modules> <dossier de sortie>
const fs = require('fs'), path = require('path');
const nm = process.argv[2], sortie = process.argv[3];
const topo = require(path.join(nm, 'topojson-client'));
const lire = f => JSON.parse(fs.readFileSync(path.join(nm, 'world-atlas', f), 'utf8'));

const terres = lire('land-50m.json');
const multi = topo.feature(terres, terres.objects.land);
const polys = [];
(multi.features || [multi]).forEach(f => {
  const g = f.geometry; (g.type === 'Polygon' ? [g.coordinates] : g.coordinates).forEach(p => polys.push(p));
});
fs.writeFileSync(path.join(sortie, 'terres.json'), JSON.stringify(polys));

// nom Natural Earth -> identifiant du jeu ; cadre = [lonMin, latMin, lonMax, latMax] pour ne garder que la métropole
const PAYS = {
  'France': ['france', [-6, 41, 10, 52]], 'Spain': ['espagne', [-10, 35.5, 5, 44]], 'Italy': ['italie'], 'Germany': ['allemagne'],
  'United Kingdom': ['royaumeuni', [-9, 49, 3, 61]], 'Egypt': ['egypte'], 'Algeria': ['algerie'], 'South Africa': ['afriquesud', [15, -36, 34, -21]],
  'Madagascar': ['madagascar'], 'Brazil': ['bresil'], 'Argentina': ['argentine'], 'United States of America': ['etatsunis', [-170, 24, -65, 72]],
  'Canada': ['canada'], 'Mexico': ['mexique'], 'China': ['chine'], 'India': ['inde'], 'Japan': ['japon'], 'Russia': ['russie'],
  'Australia': ['australie', [112, -44, 155, -10]], 'Greenland': ['groenland'], 'Saudi Arabia': ['arabie'], 'Indonesia': ['indonesie'],
  'New Zealand': ['nouvellezelande', [165, -48, 179, -34]]
};
const pays = lire('countries-50m.json'), res = {};
topo.feature(pays, pays.objects.countries).features.forEach(f => {
  const def = PAYS[f.properties.name]; if (!def) return;
  const g = f.geometry, liste = (g.type === 'Polygon' ? [g.coordinates] : g.coordinates);
  const cadre = def[1];
  res[def[0]] = liste.map(p => p[0]).filter(a => {
    if (!cadre) return true;
    const x = a.reduce((s, q) => s + q[0], 0) / a.length, y = a.reduce((s, q) => s + q[1], 0) / a.length;
    return x >= cadre[0] && x <= cadre[2] && y >= cadre[1] && y <= cadre[3];
  });
});
fs.writeFileSync(path.join(sortie, 'pays.json'), JSON.stringify(res));
console.log(polys.length, 'terres ;', Object.keys(res).length, 'pays');
