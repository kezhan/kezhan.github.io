// Chaque ligne citée se trouve-t-elle, mot pour mot, dans le texte officiel ? Le PDF n'est pas gardé sur le site : le télécharger à l'adresse « source.url », puis
//   pdftotext -raw programme.pdf programme.txt && node jeu-programme/outils/lignes.js fr-cp-maths programme.txt
'use strict';
var fs = require('fs'), path = require('path'), window = {}, id = process.argv[2];
new Function('window', fs.readFileSync(path.join(__dirname, '../programmes/' + id + '.js'), 'utf8'))(window);
var net = function (t) { return t.replace(/-\s*\n/g, '-').replace(/[’‘]/g, '\'').replace(/[−–]/g, '-').replace(/[\s\u00a0\u202f]+/g, '').toLowerCase(); }, texte = net(fs.readFileSync(process.argv[3], 'utf8')), n = 0, rates = 0;
// la mise en page coupe parfois une ligne en deux : les deux moitiés doivent alors s'y trouver
function trouve(t) { if (texte.indexOf(t) >= 0) return true; for (var i = 15; i < t.length - 15; i++) if (texte.indexOf(t.slice(0, i)) >= 0 && texte.indexOf(t.slice(i)) >= 0) return true; return false; }
window.Programmes[0].parties.forEach(function (p) { p.lignes.forEach(function (l) { n++; if (!trouve(net(l[2]).replace(/\.$/, ''))) { rates++; console.log('  introuvable : ' + l[2]); } }); });
console.log(n + ' lignes, ' + rates + ' introuvables'); process.exit(rates ? 1 : 0);
