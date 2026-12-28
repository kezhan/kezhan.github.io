// Reconstruit caracteres.js (les 60 premiers) et caracteres-grands.js (les 74 des grandes missions) et caracteres-pinceau.js (永) à partir du paquet npm hanzi-writer-data (rien n'est inventé ni retouché).
//   npm pack hanzi-writer-data && tar xzf hanzi-writer-data-*.tgz
//   node construire.js chemin/vers/package
var fs = require('fs'), path = require('path');
var src = process.argv[2];
if (!src) { console.error('usage : node construire.js dossier-du-paquet'); process.exit(1); }
var liste = '一二三四五六七八九十人口日月山水火木土天大小上下中女子手目耳马牛羊鱼鸟门米云雨田你好国朋友谢妈爸王白心石竹虫车花我爱熊猫';
var grands = Array.from('林森明休男力从众尖河海湖草打推说话她吃喝想百星期电脑影飞机冰箱太犬午入本末未青清晴请情吗方房放蚂买卖糖汤是不有没只张条个两书纸的谁什么也今在家看茶来');
// Les traits de la clé (champ radStrokes), pour ceux dont le jeu peint la clé en rouge. Relus un par un.
var cles = Array.from('海花推话喝妈河草打想清蚂');
function lire(c) { return JSON.parse(fs.readFileSync(path.join(src, c + '.json'), 'utf8')); }
function ligne(c) { var d = lire(c); return JSON.stringify(c) + ':' + JSON.stringify({ strokes: d.strokes, medians: d.medians }); }
var version = JSON.parse(fs.readFileSync(path.join(src, 'package.json'), 'utf8')).version;
var entete = '// Tracés et médianes des traits, dans l\'ordre : paquet npm hanzi-writer-data ' + version + ' (David Chanin), issu de Make Me a Hanzi\n' +
  '// (Shaunak Kishore), lui-même dérivé des polices Arphic. Licence : Arphic Public License, voir LICENCE-ARPHICPL.TXT et SOURCE.md.\n' +
  '// Fichier produit par construire.js : les données sont recopiées telles quelles (strokes, medians), un caractère par ligne.\n';
fs.writeFileSync(path.join(__dirname, 'caracteres.js'), entete + 'window.HANZI = {\n' + Array.from(liste).map(ligne).join(',\n') + '\n};\n');
fs.writeFileSync(path.join(__dirname, 'caracteres-grands.js'), entete + '(function (plus) { for (var c in plus) window.HANZI[c] = plus[c]; })({\n' + grands.map(ligne).join(',\n') + '\n});\n' +
  '// Les traits qui forment la clé (radStrokes), numérotés à partir de 0.\nwindow.HANZI_CLES = ' + JSON.stringify(cles.reduce(function (o, c) { o[c] = lire(c).radStrokes; return o; }, {})) + ';\n');
// 永, pour la page des huit traits du cahier de belle écriture : à part, le jeu lui-même ne l'enseigne pas.
fs.writeFileSync(path.join(__dirname, 'caracteres-pinceau.js'), entete + '(function (plus) { window.HANZI = window.HANZI || {}; for (var c in plus) window.HANZI[c] = plus[c]; })({\n' + ligne('永') + '\n});\n');
console.log(Array.from(liste).length + ' et ' + grands.length + ' caractères, version ' + version);
