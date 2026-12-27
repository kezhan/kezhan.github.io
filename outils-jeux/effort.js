// L'effort de chaque mission : combien de touchers entre deux réussites nouvelles, mesurés en laissant jouer le robot du jeu (jeu-…/outils/jouer.js, tel quel).
//   node outils-jeux/effort.js                          tous les jeux qui ont un robot
//   node outils-jeux/effort.js jeu-train jeu-codes      seulement ceux-là      options : --part=1/3   --duree=240 (secondes au plus par jeu)   --ensemble=3   --robot="--age=7" (options pour le robot)
// Une réussite est ce que joueurs.js paierait : un progrès écrit dans la partie, ou un paquet de cartes. Le robot est arrêté dès que les deux niveaux ont huit réussites.
// La médiane par niveau est gardée dans effort.json ; joueurs/verifier.js la compare aux classes de points (EFFORT, dans joueurs/joueurs.js).
// Un toucher de robot n'est pas un temps d'enfant : il réfléchit, il se trompe. La mesure sert à ranger les jeux entre eux.
'use strict';
var fs = require('fs'), path = require('path'), M = require('module'), RACINE = path.join(__dirname, '..');

/* ---------- dans le robot (node -r effort.js) : chaque page compte ses touchers et ses réussites ---------- */
function compter() {
  var n = 0, t = -1e9, dernier = 0, paquet = 0; function un() { n++; t = performance.now(); }
  addEventListener('pointerdown', un, true); addEventListener('keydown', un, true); addEventListener('click', function () { if (performance.now() - t > 1200) un(); }, true);
  function niveau(a, b, ou) {      // le niveau (4 ou 7) où la partie vient d'avancer
    if (!b || typeof b !== 'object') return b && a !== b ? ou : 0; var r = 0;
    Object.keys(b).forEach(function (k) { var x = r > 0 ? r : niveau(a && typeof a === 'object' ? a[k] : undefined, b[k], (k === '4' || k === '7') && !Array.isArray(b) ? +k : ou); r = x || r; }); return r;
  }
  function noter(v) { if (n === dernier) return; if (v !== 4 && v !== 7) v = +document.body.getAttribute('data-age') || (document.querySelector('[data-age].choisi, [data-age][aria-pressed="true"]') || { getAttribute: function () { } }).getAttribute('data-age') || 0; __effort({ niveau: +v, touchers: n - dernier }); dernier = n; }
  var ecrire = Storage.prototype.setItem;
  Storage.prototype.setItem = function (c, v) { var av = null; try { av = this.getItem(c); } catch (e) { /* refusé */ } ecrire.apply(this, arguments); try { if (window.Joueurs && Joueurs._progres(String(c), av, String(v))) noter(niveau(JSON.parse(av), JSON.parse(v), -1)); } catch (e) { /* rien */ } };
  addEventListener('DOMContentLoaded', function () { if (!window.Joueurs) return; var m = Joueurs.mission; Joueurs.mission = function (neuve) { if (neuve) setTimeout(function () { noter(paquet); }, 400); return m.apply(this, arguments); }; var P = window.Paquet, d = P && P.donner; if (d) P.donner = function (age) { paquet = +age; return d.apply(this, arguments); }; });
}
if (process.env.EFFORT) {
  var charger = M._load;
  M._load = function (nom) {
    var r = charger.apply(this, arguments), c = r && r.chromium; if (!/^playwright/.test(nom) || !c || c.__effort) return r; c.__effort = 1; var lancer = c.launch.bind(c);
    c.launch = async function (a) {
      var b = await lancer(a), nc = b.newContext.bind(b);
      b.newContext = async function (x) { var k = await nc(x); await k.exposeBinding('__effort', function (_, m) { try { fs.appendFileSync(process.env.EFFORT, JSON.stringify(m) + '\n'); } catch (e) { /* arrêté */ } }); await k.addInitScript(compter); return k; };
      b.newPage = async function (x) { return (await b.newContext(x)).newPage(); }; return b;
    }; return r;
  };
  return;
}

/* ---------- la mesure ---------- */
// les robots qui attendent l'adresse du site en argument : B, la racine servie ici ; D, un dossier pour leurs captures
var DEMANDES = { 'jeu-lecture': 'B D', 'jeu-solfege': 'B D', 'jeu-matiere': 'B D', 'jeu-logique': 'B D', 'jeu-calendrier': 'B', 'jeu-chinois': 'B/jeu-chinois/ D', 'jeu-ecriture': '--url B/jeu-ecriture/ --out D parties', 'jeu-formes': '--url B/jeu-formes/' }, base = '';
// ceux-ci jouent un seul âge (A) à la fois, les trois premiers avec outils/essai.js ; P : le port ; _ : une espace
var ESSAIS = { 'jeu-3d-chateau': 'A 1024 768 D vite P', 'jeu-3d-fusee': 'A 1024 768', 'jeu-3d-globe': 'A 1024 768', 'jeu-horloge': '--seul A_ans --taille 390x844d,1024x768d,1366x768', 'jeu-marche-noel': '--seul A_ans --taille 390x844d,1024x768d,1366x768', 'jeu-moulin': '--age A --taille 1024x768d --vite 3' };
var C = require('./tous.js'), option = C.option, os = require('os'), lancerProgramme = require('child_process').spawn, FICHIER = path.join(__dirname, 'effort.json');
var liste = process.argv.slice(2).filter(function (x) { return x[0] !== '-'; }).map(function (x) { return x.replace(/\/$/, ''); }); if (!liste.length) liste = C.dossiers();
liste = liste.filter(function (d) { return ESSAIS[d] || fs.existsSync(path.join(RACINE, d, 'outils/jouer.js')); });
var part = option('part').split('/').map(Number); if (part[1]) liste = liste.filter(function (_, i) { return i % part[1] === part[0] - 1; });
var DUREE = +option('duree') || 240, tmp = fs.mkdtempSync(path.join(os.tmpdir(), 'effort-'));
function mediane(l) { l.sort(function (a, b) { return a - b; }); return l[Math.floor(l.length / 2)]; }
function mesurer(jeu, age) {
  return new Promise(function (fini) {
    var f = path.join(tmp, jeu + (age || '')), l = [], options = (DEMANDES[jeu] || (age ? ESSAIS[jeu].replace('A', age).replace('P', base.split(':').pop()) : '')).replace(/B/g, base).replace(/D/g, path.join(tmp, 'captures')), adresse = base.replace('127.0.0.1', 'localhost') + '/' + jeu + '/', p = lancerProgramme(process.execPath, [path.join(RACINE, jeu, /^jeu-3d/.test(jeu) && age ? 'outils/essai.js' : 'outils/jouer.js')].concat(options.split(' ').map(function (x) { return x.replace('_', ' '); }), option('robot').split(' ')).filter(Boolean), { cwd: RACINE, stdio: 'ignore', detached: true, env: Object.assign({}, process.env, { EFFORT: f, JEU_URL: base + '/' + jeu + '/', FUSEE_URL: adresse, GLOBE_URL: adresse, NODE_OPTIONS: '-r ' + __filename }) }), debut = Date.now();
    function lire() { try { l = fs.readFileSync(f, 'utf8').trim().split('\n').map(JSON.parse); } catch (e) { /* rien encore */ } return [4, 7].map(function (n) { return l.filter(function (x) { return x.niveau === n; }).map(function (x) { return x.touchers; }); }); }
    function arreter() { try { process.kill(-p.pid, 'SIGTERM'); } catch (e) { /* déjà fini */ } }      // le robot et son navigateur, lancés par nous
    var g = setInterval(function () { var r = lire(); if ((age === 7 || r[0].length >= 8) && (age === 4 || r[1].length >= 8) || Date.now() - debut > DUREE * 1000) arreter(); }, 1500);
    p.on('exit', function () { clearInterval(g); arreter(); var r = lire(), m = {}; [4, 7].forEach(function (n, i) { if (r[i].length) m[n] = { touchers: mediane(r[i]), reussites: r[i].length }; }); fini({ m: m, l: l }); });
  });
}
(async function () {
  var file = liste.slice(), manque = [], s = await C.serveur(); base = 'http://127.0.0.1:' + s.address().port;
  await Promise.all(Array.from({ length: Math.min(+option('ensemble') || 3, file.length) }, async function () {
    while (file.length) {
      var j = file.shift(), r = await mesurer(j, ESSAIS[j] && 4), tout = {}, b; if (ESSAIS[j]) { b = await mesurer(j, 7); Object.assign(r.m, b.m); r.l = r.l.concat(b.l); } try { tout = JSON.parse(fs.readFileSync(FICHIER, 'utf8')); } catch (e) { /* première mesure */ }
      if (Object.keys(r.m).length) { tout[j] = Object.assign(tout[j] || {}, r.m); fs.writeFileSync(FICHIER, '{\n' + Object.keys(tout).sort().map(function (k) { return ' ' + JSON.stringify(k) + ': ' + JSON.stringify(tout[k]); }).join(',\n') + '\n}\n'); }
      if (!r.m[4] || !r.m[7]) manque.push(j); console.log(j + ' : ' + [4, 7].map(function (n) { return 'niveau ' + n + ' ' + (r.m[n] ? r.m[n].touchers + ' touchers (' + r.m[n].reussites + ' réussites)' : 'non mesuré'); }).join(', ') + (r.l.some(function (x) { return x.niveau !== 4 && x.niveau !== 7; }) ? ', niveau inconnu ' + r.l.filter(function (x) { return x.niveau !== 4 && x.niveau !== 7; }).length : ''));
    }
  }));
  s.close(); fs.rmSync(tmp, { recursive: true, force: true }); console.log('\n' + liste.length + ' jeux' + (manque.length ? ', mesure incomplète : ' + manque.join(', ') : '') + '.');
})();
