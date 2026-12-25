// De vraies phrases luxembourgeoises : node jeu-langues/outils/phrases_lod.js  (ffmpeg, et lod.lu joignable)
// Les exemples du Lëtzebuerger Online Dictionnaire (lod.lu, CC0), lus par ses propres voix, choisis et traduits un à un dans phrases_lod.json :
// [nom, mot du cours, la phrase, sa traduction (ou le calcul), l'enregistrement]. Écrit vraies.js et audio/lod/.
'use strict';
const fs = require('fs'), path = require('path'), cp = require('child_process'), ICI = path.join(__dirname, '..') + '/', l = JSON.parse(fs.readFileSync(__dirname + '/phrases_lod.json', 'utf8'));
fs.mkdirSync(ICI + 'audio/lod', { recursive: true }); const voulus = new Set(l.map(x => x[0] + '.mp3')); fs.readdirSync(ICI + 'audio/lod').forEach(f => { if (!voulus.has(f)) fs.unlinkSync(ICI + 'audio/lod/' + f); });
for (const [id, , t, , url] of l) {
  const f = ICI + 'audio/lod/' + id + '.mp3'; if (fs.existsSync(f)) continue;
  const son = cp.spawnSync('curl', ['-sfL', '--retry', '3', url], { maxBuffer: 1 << 25 }).stdout; if (!son || son.length < 2000) { console.log('sans son : ' + t); process.exitCode = 1; continue; }
  const tmp = f + '.m4a'; fs.writeFileSync(tmp, son); const r = cp.spawnSync('ffmpeg', ['-y', '-loglevel', 'error', '-i', tmp, '-af', 'aresample=24000,aformat=channel_layouts=mono,silenceremove=start_periods=1:start_threshold=-45dB,loudnorm=I=-17:TP=-1.5', '-ar', '24000', '-c:a', 'libmp3lame', '-b:a', '48k', f], { encoding: 'utf8' }); fs.unlinkSync(tmp); if (r.status) { console.log(t, r.stderr); process.exitCode = 1; }
}
fs.writeFileSync(ICI + 'vraies.js', '// De vraies phrases de lod.lu, dites par ses voix : [mot du cours, la phrase, son sens]. Écrit par outils/phrases_lod.js : ne pas modifier à la main.\n(function (r) {\n  \'use strict\';\n  var D = typeof module !== \'undefined\' && module.exports ? require(\'./donnees.js\') : r.Cours;\n  D.VRAIES = {\n' + l.map(x => '    ' + JSON.stringify(x[0]) + ': ' + JSON.stringify(x.slice(1, 4))).join(',\n') + '\n  };\n})(typeof window !== \'undefined\' ? window : globalThis);\n');
console.log(l.length + ' phrases');
