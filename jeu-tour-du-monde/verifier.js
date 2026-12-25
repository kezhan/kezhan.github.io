#!/usr/bin/env node
// node jeu-tour-du-monde/verifier.js : les réponses de grands.js (outils/preuves.js) et les noms étrangers des cartes (langue, sens, ce que lit la voix), sans navigateur.
// Le jeu n'a qu'une voix, la française : chaque nom étranger doit être dans NOMS_ETRANGERS (jeu.js), lu dans une écriture qui la guide,
// et la voix doit prévenir que c'est à peu près. Un nouveau nom étranger se relit ici, avec sa source dans outils-jeux/sources.md.
'use strict';
const fs = require('fs'), path = require('path');
const lireFichier = f => fs.readFileSync(path.join(__dirname, f), 'utf8'), code = lireFichier('jeu.js');
let faits = 0, soucis = 0;
const dit = (ok, quoi) => { faits++; if (!ok) { soucis++; console.log('  ✗ ' + quoi); } };

// étape | nom | langue | ce que la carte en dit (le sens) | ce que lit la voix
const TABLE = [
  'bresil|Papai Noel|portugais du Brésil|le Père Noël s\'appelle Papai Noel|Papaï Noël',
  'ethiopie|Genna|amharique|Noël s\'appelle Genna et se fête le 7 janvier|Guénna',
  'philippines|Simbang Gabi|tagalog|la messe avant le lever du jour : c\'est Simbang Gabi|Simmbang Gabi',
  'philippines|parols|tagalog|lanternes en forme d\'étoile, les parols|parol',
  'egypte|fanous|arabe d\'Égypte|des lanternes appelées fanous|fanousse',
  'inde|Diwali|hindi|la grande fête des lumières s\'appelle Diwali|Diwali',
  'inde|diyas|hindi|des petites lampes à huile, les diyas|diya',
  'mexique|Las Posadas|espagnol du Mexique|du 16 au 24 décembre, on fête Las Posadas|Lass Possadass',
  'mexique|piñata|espagnol du Mexique|une piñata en forme d\'étoile à sept pointes|pignata'
].map(l => l.split('|'));

// le vrai code du jeu, sorti du fichier
const bloc = /const NOMS_ETRANGERS = \[.*\];\n\s*const pourLaVoix = .*;\n/.exec(code);
dit(!!bloc, 'NOMS_ETRANGERS et pourLaVoix introuvables dans jeu.js');
const pourLaVoix = bloc ? new Function(bloc[0] + 'return pourLaVoix;')() : t => t;
const recits = {};
for (const m of code.matchAll(/\{ id: '([^']+)', (?:pays|animal): [\s\S]*?recit: (?:"([^"]*)"|'([^']*)')/g)) recits[m[1]] = m[2] || m[3];
const G = require('./grands.js'); G.VOYAGE9.concat(G.VOYAGE3).forEach(s => { recits[s.id] = s.recit; });      // les voyages de grands.js
dit(Object.keys(recits).length >= 38, 'récits trouvés : ' + Object.keys(recits).length);

const PREVIENT = 'Ma voix dit les mots étrangers à peu près.';
for (const [id, nom, langue, sens, lu] of TABLE) {
  const r = recits[id] || '', v = pourLaVoix(r);
  dit(r.includes(sens), `${id} : « ${sens} » n'est plus dans le récit (${nom}, ${langue})`);
  dit(v.includes(lu), `${id} : ${nom} devrait être lu « ${lu} »`);
  dit(nom === lu || !v.split(lu).join('').includes(nom), `${id} : ${nom} est encore lu tel quel`);
  dit(v.endsWith(PREVIENT) && v.split(PREVIENT).length === 2, `${id} : la voix ne prévient pas, une seule fois, pour ${nom}`);
}
// aucune autre carte ne prévient pour rien, ni ne cache un nom étranger non relu (lettres qu'un mot français n'a pas)
const connus = TABLE.map(l => l[1]);
for (const id in recits) {
  const a = connus.some(n => recits[id].includes(n));
  dit(pourLaVoix(recits[id]).includes(PREVIENT) === a, `${id} : avertissement ${a ? 'absent' : 'de trop'}`);
  let reste = recits[id]; connus.forEach(n => { reste = reste.split(n).join(''); });
  dit(!/[ñãõāēīōūßøåäö¡¿]/i.test(reste), `${id} : un nom étranger n'est pas dans la table`);
}
dit(/u\.lang = 'fr-FR'/.test(code) && (code.match(/new SpeechSynthesisUtterance/g) || []).length === 1 && /SpeechSynthesisUtterance\(pourLaVoix\(/.test(code), 'toute la voix doit passer par pourLaVoix, en français');

// le grand tour et les premiers pas : les réponses, les calculs, les tracés
global.window = {}; require('./dessins.js'); require('./monde.js');
const questions = require('./outils/preuves.js')(dit, G, window.MONDE, window.DESSINS);

console.log(`${questions} questions du grand tour, ${TABLE.length} noms étrangers, ${Object.keys(recits).length} récits, ${faits} contrôles, ${soucis ? soucis + ' écart(s).' : 'tout est en ordre.'}`);
process.exit(soucis ? 1 : 0);
