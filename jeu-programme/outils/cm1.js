#!/usr/bin/env node
/* node jeu-programme/outils/cm1.js [--part=1/3] [--lignes=…] [--tailles=…] [--captures=DOSSIER] : le CM1, avec le robot du CE1 (ce1.js), ses gestes et ses contrôles.
 * Sans --part, trois parties indépendantes tournent en même temps. Chaque ligne est jouée dans les deux écrans les plus serrés, et chaque question est mesurée aussi dans les trois autres. */
'use strict';
const a = process.argv.slice(2); if (a.some(x => x.startsWith('--part='))) { process.argv.push('--classe=fr-cm1-maths'); if (!a.some(x => x.startsWith('--tailles='))) process.argv.push('--tailles=360x640,667x375', '--aussi=390x844,1024x768,844x390'); require('./ce1.js'); } else {
  let reste = 3, n = 0, ko = 0; [1, 2, 3].forEach(i => { const e = require('child_process').spawn(process.execPath, [__filename, '--part=' + i + '/3', ...a], { stdio: ['ignore', 'pipe', 'inherit'] }); let s = ''; e.stdout.on('data', d => { s += d; }); e.on('close', c => { const m = /(\d+) contrôles, (\d+) échec/.exec(s); n += m ? +m[1] : 0; ko += m ? +m[2] : 1; if (c) process.stdout.write(s.replace(/\d+ contrôles, .*\n$/, '')); if (!--reste) { console.log(n + ' contrôles, ' + ko + ' échec(s).'); process.exit(ko ? 1 : 0); } }); });
}
