#!/usr/bin/env node
// node outils-jeux/poids.js [--fichiers] : le poids du site publié. GitHub Pages s'arrête à 1 Go (mesures et suites : poids.md).
// Compte ce que git suit (tout est publié, sauf .github), en Mo d'un million d'octets. Dit le total, les dix plus gros dossiers ; --fichiers : aussi les vingt plus gros fichiers.
// Échec (code 1) : plus de 900 Mo, ou un dossier de captures de robot suivi par git. Une image trop lourde se refait avec outils-jeux/webp.py.
// Pour l'essayer ailleurs : RACINE=autre/dépôt node outils-jeux/poids.js
'use strict';
const fs = require('fs'), path = require('path'), { execFileSync } = require('child_process'), R = process.env.RACINE || path.join(__dirname, '..');
const MAX = 900, IMAGE = /\.(png|jpe?g|webp)$/i, mo = o => (o / 1e6).toFixed(1).padStart(6) + ' Mo';
// un nom que les robots reçoivent en argument (« - » compris) ; les captures des cours de l'auteur, dans assets/captures, sont des illustrations
const NOM = /^(-.*|(captures?|screenshots?)([-_.].*)?)$/i, COURS = /(^|\/)assets\/captures(\/|$)/;
// les tailles d'écran des robots : un gros tas d'images à ces tailles, quel que soit le nom du dossier ; les aperçus de l'accueil ont exprès l'une d'elles
const ECRANS = new Set(['390x844', '844x390', '360x640', '640x360', '412x800', '412x915', '667x375', '375x667', '768x1024', '1024x768', '1180x820', '820x1180', '1280x800', '800x1280', '1280x720', '1440x900', '1366x768']), VOULUS = ['jeux/apercus'], TAS = 25;

function taille(f) {   // largeur et hauteur d'un PNG ou d'un JPEG, sans rien installer
  const d = fs.openSync(f, 'r'), b = Buffer.alloc(65536), n = fs.readSync(d, b, 0, b.length, 0); fs.closeSync(d);
  if (n > 24 && b.readUInt32BE(0) === 0x89504e47) return b.readUInt32BE(16) + 'x' + b.readUInt32BE(20);
  if (b[0] === 0xff && b[1] === 0xd8) for (let p = 2; p + 9 < n && b[p] === 0xff; p += 2 + b.readUInt16BE(p + 2)) if (b[p + 1] >= 0xc0 && b[p + 1] <= 0xc3) return b.readUInt16BE(p + 7) + 'x' + b.readUInt16BE(p + 5);
  return '';
}
const double = t => t.split('x').map(x => x / 2).join('x');

const tous = execFileSync('git', ['ls-files', '-z'], { cwd: R, maxBuffer: 1 << 28 }).toString().split('\0').filter(f => f && !f.startsWith('.github/') && fs.existsSync(path.join(R, f)));
const poids = new Map(), dossiers = {}, tas = {}, nommes = {}; let total = 0;
for (const f of tous) {
  const o = fs.statSync(path.join(R, f)).size, d = f.includes('/') ? f.split('/')[0] : '(la racine)'; total += o; poids.set(f, o); dossiers[d] = (dossiers[d] || 0) + o;
  if (!IMAGE.test(f)) continue;
  const parts = f.split('/').slice(0, -1), dir = parts.join('/'), i = parts.findIndex(x => NOM.test(x));
  if (i >= 0 && !COURS.test(dir)) { const c = parts.slice(0, i + 1).join('/'); nommes[c] = (nommes[c] || 0) + 1; }
  else if (!VOULUS.includes(dir) && !COURS.test(dir) && !/\.webp$/i.test(f)) { const t = taille(path.join(R, f)); if (ECRANS.has(t) || ECRANS.has(double(t))) tas[dir] = (tas[dir] || 0) + 1; }
}
const gros = l => l.sort((a, b) => b[1] - a[1]);
console.log('Site publié : ' + mo(total).trim() + ', ' + tous.length + ' fichiers (au plus ' + MAX + ' ici, 1 000 chez GitHub).');
gros(Object.entries(dossiers)).slice(0, 10).forEach(([d, o]) => console.log(mo(o) + '  ' + d));
if (process.argv.includes('--fichiers')) { console.log('Les plus gros fichiers :'); gros([...poids]).slice(0, 20).forEach(([f, o]) => console.log(mo(o) + '  ' + f)); }
const fautes = [];
if (total > MAX * 1e6) fautes.push('le site dépasse ' + MAX + ' Mo : alléger avant de publier (outils-jeux/poids.md dit où).');
for (const [d, n] of Object.entries(nommes)) fautes.push('« ' + d + ' » : ' + n + ' capture(s) de robot. git rm -r --cached -- "./' + d + '", et donner au robot un dossier hors du dépôt.');
for (const [d, n] of Object.entries(tas)) if (n >= TAS) fautes.push('« ' + d + ' » : ' + n + ' images à la taille d’un écran de robot. Des captures ? Les sortir du dépôt ; voulues, les ajouter à VOULUS.');
fautes.forEach(x => console.log('✗ ' + x)); console.log(fautes.length ? 'Trop lourd.' : 'Le poids va.'); process.exit(fautes.length ? 1 : 0);
