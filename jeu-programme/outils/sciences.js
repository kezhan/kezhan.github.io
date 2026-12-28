#!/usr/bin/env node
/* node jeu-programme/outils/sciences.js [--classe=ce1] [--matiere=histgeo] [--part=1/6] [--lignes=…] [--captures=DOSSIER] : les sciences et l'histoire-géographie, avec le robot du CE1 (ce1.js), ses gestes et ses contrôles.
 * Sans --classe ni --part, chaque classe passe l'une après l'autre, en trois parts à la fois. Chaque ligne est jouée dans les deux écrans les plus serrés, et chaque question est mesurée aussi dans les trois autres. */
'use strict';
const a = process.argv.slice(2), lu = n => (a.find(x => x.startsWith('--' + n + '=')) || '').slice(n.length + 3), autres = a.filter(x => !/^--(classe|matiere|part)=/.test(x));
const LISTE = require('../liste.js').programmes.filter(p => /-(sciences|histgeo)$/.test(p) && p.endsWith(lu('matiere')) && (!lu('classe') || p.split('-')[1] === lu('classe')));
let T = LISTE.flatMap(p => [1, 2, 3].map(i => [p, '--part=' + i + '/3'])), n = 0, ko = 0, reste = 0; if (lu('part')) { const [i, sur] = lu('part').split('/').map(Number); T = T.filter((x, j) => j % sur === i - 1); }
const tailles = autres.some(x => x.startsWith('--tailles=')) ? [] : ['--tailles=360x640,667x375', '--aussi=390x844,1024x768,844x390'];
const suivant = () => { const t = T.shift(); if (!t) { if (!reste) { console.log(n + ' contrôles, ' + ko + ' échec(s).'); process.exit(ko ? 1 : 0); } return; } reste++; const e = require('child_process').spawn(process.execPath, [require.resolve('./ce1.js'), '--classe=' + t[0], t[1], ...tailles, ...autres], { stdio: ['ignore', 'pipe', 'inherit'] }); let s = ''; e.stdout.on('data', d => { s += d; }); e.on('close', c => { const m = /(\d+) contrôles, (\d+) échec/.exec(s); n += m ? +m[1] : 0; ko += m ? +m[2] : 1; if (c) process.stdout.write(t[0] + '\n' + s.replace(/\d+ contrôles, .*\n$/, '')); reste--; suivant(); }); };
for (let i = 0; i < (lu('part') ? 1 : 3); i++) suivant();
