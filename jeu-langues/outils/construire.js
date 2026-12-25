// Fabrique donnees.js, audio/ et images/ du cours : node jeu-langues/outils/construire.js  (ffmpeg et python3 avec Pillow)
// Les sons viennent du site : luxembourgeois = enregistrements de lod.lu (CC0) déjà dans academia/ et ile-aux-mots/ ; allemand et anglais = voix enregistrées des mêmes jeux.
// Un mot sans son dans l'une des trois langues arrête tout : le cours ne montre rien qu'il ne sache dire.
'use strict';
const fs = require('fs'), path = require('path'), cp = require('child_process'), R = path.join(__dirname, '../..') + '/', ICI = path.join(__dirname, '..') + '/';
const lire = f => fs.readFileSync(R + f, 'utf8'), json = f => JSON.parse(lire(f));
const lex = json('academia/donnees/lexique_lb.json').mots, voix = json('academia/donnees/voix_etrangeres.json');
const V = lire('ile-aux-mots/js/voix_lecture.js'), voixId = new Function('const voixNorm=t=>String(t).replace(/\\s+/g," ").trim();' + V.slice(V.indexOf('function voixId'), V.indexOf('const VOIX_SETS')) + 'return voixId')();
const D = lire('ile-aux-mots/js/donnees.js'), THEMES = new Function(D.slice(D.indexOf('const THEMES'), D.indexOf('\n};', D.indexOf('const THEMES')) + 3).replace('const THEMES', 'var THEMES') + ';return THEMES')();
const phrases = new Function(lire('ile-aux-mots/js/contenus/phrases.js').replace('const phrasesData', 'var phrasesData') + ';return phrasesData')().items;
const LOD = {}; Object.values(THEMES).forEach(t => t.words.forEach(w => { if (w.lb && w.lod) LOD[w.lb] = w.lod.toLowerCase(); }));
const nu = s => s.replace(/’/g, "'").toLowerCase().replace(/[!?.…]+$/, '').trim();
function son(l, t) {
  t = t.replace(/’/g, "'");
  if (l === 'lb') {
    const f = LOD[t] && 'ile-aux-mots/audio/lb/' + LOD[t] + '.m4a'; if (f && fs.existsSync(R + f)) return [f];
    const cle = nu(t).replace(/,/g, ''), e = lex[cle] || lex[cle.replace(/^(d'|den |de )/, '')]; if (e) return ['academia/' + e.audio];
    const l2 = cle.split(' ').map(m => lex[m]); return l2.length > 1 && l2.every(Boolean) ? l2.map(x => 'academia/' + x.audio) : null;
  }
  // le chinois : enregistrements de L'Île aux Mots, sinon la voix libre rangée dans outils/voix_zh/
  if (l === 'zh') { for (const s of [t, t + '。', t + '！', t + '？']) { const f = 'ile-aux-mots/audio/zh/' + voixId(s) + '.webm'; if (fs.existsSync(R + f)) return [f]; } return null; }
  for (const s of [t, nu(t), t.replace(/[.!?]+$/, ''), t + '.', t + '!']) { const f = 'ile-aux-mots/audio/' + l + '/' + voixId(s) + '.webm'; if (fs.existsSync(R + f)) return [f]; }
  const a = voix[l][nu(t)] || voix[l][nu(t).replace(/’/g, "'")]; return a ? ['academia/assets/audio/' + l + '/' + a] : null;
}
// ---- les mots : image | français | luxembourgeois | allemand | anglais ; « = » : le mot anglais du lexique de L'Île aux Mots, avec son français
const C = require('./chapitres.js'), Z = require('./chinois.js'), VZ = ICI + 'outils/voix_zh/', mots = {}, manque = [], sons = [];
function pose(ch, x) {
  const p = x.split('|'); let o;
  if (p[0] === '=') { const w = Object.values(THEMES).flatMap(t => t.words).find(w => w.en === p[1]); if (!w) return manque.push('lexique : ' + p[1]); o = { e: w.e, fr: p[2], lb: w.lb, de: w.de, en: w.en }; }
  else o = { e: p[0], fr: p[1], lb: p[2], de: p[3], en: p[4] };
  const id = o.en.toLowerCase().replace(/[^a-z]+/g, '-').replace(/^-|-$/g, '') || 'x'; if (mots[id]) return manque.push('deux fois : ' + id);
  if (!Z.MOTS[id]) return manque.push('chinois : ' + id); [o.zh, o.p] = Z.MOTS[id].split('|');
  mots[id] = o; ch.mots.push(id); for (const l of ['lb', 'de', 'en', 'zh']) { const s = son(l, o[l]) || (l === 'zh' && fs.existsSync(VZ + id + '.mp3') ? ['jeu-langues/outils/voix_zh/' + id + '.mp3'] : null); if (s) sons.push([l, id, s]); else manque.push(l + ' : ' + o[l]); }
}
const chapitres = C.CHAPITRES.map(c => { const ch = { id: c.id, e: c.e, nom: c.nom, mots: [], astuce: Object.assign({}, c.astuce, { zh: Z.ASTUCES[c.id] }), phrases: [] }; (c.mots || []).forEach(x => pose(ch, x)); if (c.verbe) ch.verbe = Object.assign({}, c.verbe, { zh: Z.VERBES[c.id] }); if (c.phrases) ch.genre = 'phrases'; ch.niveauPhrases = c.phrases; return ch; });
const PH = []; phrases.forEach((p, i) => {
  if (!C.PHRASES[p.en]) return manque.push('phrase sans français : ' + p.en); const o = { e: p.e, fr: C.PHRASES[p.en], x: null, son: 0 };
  ['lb', 'de', 'en', 'zh'].forEach(l => { o[l] = [p[l]].concat(p.alt && p.alt[l] ? [].concat(p.alt[l]) : []); }); if (p.x) { const x = p.x.split('|'); o.x = { en: x[0], de: x[1], lb: x[2], zh: x[3] }; } o.p = Z.PINYIN[p.zh]; if (!o.p) manque.push('pinyin : ' + p.zh);
  o.id = 'p' + i; const s = ['de', 'en'].map(l => [l, son(l, p[l].replace(/_/g, ' '))]); if (s.every(z => z[1])) { o.son = 1; s.forEach(z => sons.push([z[0], o.id, z[1]])); }
  const sz = son('zh', p.zh.replace(/[ _]/g, '')) || son('zh', p.zh) || (fs.existsSync(VZ + o.id + '.mp3') ? ['jeu-langues/outils/voix_zh/' + o.id + '.mp3'] : null); if (sz) sons.push(['zh', o.id, sz]); else manque.push('zh : ' + p.zh);
  PH.push(o); chapitres.filter(c => c.niveauPhrases === p.l).forEach(c => c.phrases.push(o.id));
});
if (manque.length) { console.log(manque.join('\n')); process.exit(1); }
chapitres.forEach(c => delete c.niveauPhrases);
const phr = {}; PH.forEach(p => { phr[p.id] = p; delete p.id; });
fs.writeFileSync(ICI + 'donnees.js', '// Le cours : chapitres, mots et phrases dans les quatre langues. Écrit par outils/construire.js à partir de outils/chapitres.js : ne pas modifier à la main.\n(function (r) {\n  \'use strict\';\n  var D = {\n    CHAPITRES: [\n' +
  chapitres.map(c => '      ' + JSON.stringify(c)).join(',\n') + '],\n    MOTS: {\n' + Object.keys(mots).map(k => '      ' + JSON.stringify(k) + ': ' + JSON.stringify(mots[k])).join(',\n') + '},\n    PHRASES: {\n' + Object.keys(phr).map(k => '      ' + k + ': ' + JSON.stringify(phr[k])).join(',\n') +
  '}\n  };\n  if (typeof module !== \'undefined\' && module.exports) module.exports = D; else r.Cours = D;\n})(typeof window !== \'undefined\' ? window : globalThis);\n');
// ---- les sons, en mp3 (toutes les tablettes), au même volume, sans blanc au début
if (!process.argv.includes('--sans-sons')) {
  ['lb', 'de', 'en', 'zh'].forEach(l => { fs.rmSync(ICI + 'audio/' + l, { recursive: true, force: true }); fs.mkdirSync(ICI + 'audio/' + l, { recursive: true }); });
  const file = sons.slice(), un = () => new Promise(ok => { const x = file.pop(); if (!x) return ok(false); const e = []; x[2].forEach(f => e.push('-i', R + f));
    const n = x[2].length, f = (n > 1 ? x[2].map((_, i) => '[' + i + ':a]aresample=24000,aformat=channel_layouts=mono[a' + i + '];').join('') + x[2].map((_, i) => '[a' + i + ']').join('') + 'concat=n=' + n + ':v=0:a=1,' : '[0:a]aresample=24000,aformat=channel_layouts=mono,') + 'silenceremove=start_periods=1:start_threshold=-50dB:start_silence=0.05,speechnorm=e=4:p=0.85[o]';
    const q = cp.spawn('ffmpeg', ['-y', '-loglevel', 'error', ...e, '-filter_complex', f, '-map', '[o]', '-c:a', 'libmp3lame', '-b:a', '48k', ICI + 'audio/' + x[0] + '/' + x[1] + '.mp3']); let er = ''; q.stderr.on('data', d => { er += d; }); q.on('close', c => { if (c) { console.log('ÉCHEC', x[0], x[1], er.slice(0, 200)); process.exitCode = 1; } ok(true); }); });
  Promise.all([0, 1, 2, 3, 4, 5].map(async () => { while (await un()); })).then(() => console.log(sons.length + ' sons'));
}
console.log(chapitres.length + ' chapitres, ' + Object.keys(mots).length + ' mots, ' + PH.length + ' phrases');
