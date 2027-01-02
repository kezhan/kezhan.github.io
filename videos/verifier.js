/* node videos/verifier.js : chaque vidéo existe, vient de la chaîne annoncée et accepte d'être lue sur un autre site (réponse oEmbed de YouTube). */
const fs = require('fs'), path = require('path'), { execFile } = require('child_process'), L = require('./liste.js');
const NOMS = { q: '1 jour, 1 question', c: "C'est pas sorcier", r: 'Réseau Canopé' }, mauvais = [], vus = new Set();
const plat = s => s.normalize('NFD').replace(/[^\w ]|_/g, ' ').toLowerCase().split(/ +/).filter(m => m.length > 2 && !/^(est|les|des|quoi|pourquoi|comment|question|jour|une|dans|pour|quels?|quelles|sorcier|pas)$/.test(m));
const voir = v => new Promise(ok => execFile('curl', ['-s', '-m', '20', '-w', '\n%{http_code}', 'https://www.youtube.com/oembed?format=json&url=' + encodeURIComponent('https://www.youtube.com/watch?v=' + v[0])], (e, t) => {
  const i = String(t).lastIndexOf('\n'), code = String(t).slice(i + 1).trim(); let d = {}; try { d = JSON.parse(t.slice(0, i)); } catch (x) { /* refus */ }
  if (code !== '200' || !d.html) mauvais.push(v[1] + ' : réponse ' + code); else {
    if (d.author_name !== NOMS[v[3]]) mauvais.push(v[1] + ' : chaîne ' + d.author_name);
    const a = plat(d.title); if (!plat(v[1]).some(m => a.includes(m))) mauvais.push(v[1] + ' ≠ ' + d.title);
  } ok();
}));
(async () => {
  const jeux = fs.readdirSync(path.join(__dirname, '..')).filter(d => /^jeu-/.test(d)), couverts = new Set();
  L.VIDEOS.forEach(v => { if (vus.has(v[0])) mauvais.push('en double : ' + v[1]); vus.add(v[0]); if (!L.SOURCES[v[3]] || !L.THEMES.some(t => t[0] === v[5])) mauvais.push('thème ou source : ' + v[1]); v[6].split(' ').forEach(j => { couverts.add(j); if (!jeux.includes(j)) mauvais.push(v[1] + ' : jeu inconnu ' + j); }); });
  const nous = L.VIDEOS.filter(v => v[3] === 'm'); nous.forEach(v => { const f = path.join(__dirname, 'films', v[0]); if (!['.mp4', '.jpg', '.json'].every(x => fs.existsSync(f + x))) return mauvais.push('film incomplet : ' + v[0]);
    const d = JSON.parse(fs.readFileSync(f + '.json', 'utf8')); const E = L.ECRITS[v[0]]; if (!E || E[0] !== d.paroles[Math.round(d.paroles.length * .6)][1]) mauvais.push(v[0] + ' : VIDEOS_ECRITS doit porter la phrase de l’image fixe'); if (Math.abs(d.duree - v[2]) > 6) mauvais.push(v[0] + ' dure ' + d.duree + ' s');
    d.paroles.forEach((p, i) => { const suite = d.paroles[i + 1] ? d.paroles[i + 1][0] : d.duree; if (suite - p[0] < p[1].length * 0.06) mauvais.push(v[0] + ' : « ' + p[1] + ' » n’a que ' + (suite - p[0]).toFixed(1) + ' s'); }); });
  const file = L.VIDEOS.filter(v => v[3] !== 'm'); await Promise.all([0, 1, 2, 3, 4, 5].map(async () => { while (file.length) await voir(file.shift()); }));
  console.log(L.VIDEOS.length + ' vidéos, ' + couverts.size + ' jeux couverts sur ' + jeux.length + ' ; sans vidéo : ' + jeux.filter(j => !couverts.has(j)).join(' '));
  mauvais.forEach(m => console.log('RATÉ ' + m)); console.log(mauvais.length ? 'à corriger' : 'tout est bon'); process.exit(mauvais.length ? 1 : 0);
})();
