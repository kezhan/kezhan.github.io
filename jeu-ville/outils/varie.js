/* No two shops of a kind alike: in each city, every shop of the map gets its personality (varie.js) ; two of the same kind must differ, and the same one never changes. node jeu-ville/outils/varie.js --url http://localhost:8140/jeu-ville/ */
const { chromium } = require('playwright'), fs = require('fs'), path = require('path'), url = process.argv[process.argv.indexOf('--url') + 1];
(async () => {
  const b = await chromium.launch(), p = await b.newPage(); let mal = 0; await p.goto(url + 'index.html?vide');
  for (const f of fs.readdirSync(path.join(__dirname, '../villes')).filter(f => /-boutiques\.json$/.test(f))) {
    const ville = f.replace('-boutiques.json', ''), r = await p.evaluate(async ([base, ville]) => {
      const { varie } = await import(base + 'varie.js?v=2'), l = (await (await fetch(base + 'villes/' + ville + '-boutiques.json')).json()).l.map((q, i) => ({ g: q[0], id: 'b' + i })), par = {}; let change = 0;
      l.forEach(q => { const s = varie(ville + q.id).signe; if (s !== varie(ville + q.id).signe) change++; (par[q.g] = par[q.g] || []).push(s); });
      return { n: l.length, change, pareils: Object.entries(par).map(([g, s]) => [g, s.length - new Set(s).size]).filter(x => x[1]) };
    }, [url, ville]); console.log(ville, JSON.stringify(r)); if (r.change || r.pareils.length || !r.n) mal++;
  }
  await b.close(); process.exit(mal ? 1 : 0);
})();
