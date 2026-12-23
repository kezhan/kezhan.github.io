// Reconstruit caracteres.js à partir du paquet npm hanzi-writer-data (rien n'est inventé ni retouché).
//   npm pack hanzi-writer-data && tar xzf hanzi-writer-data-*.tgz
//   node construire.js chemin/vers/package
var fs = require('fs'), path = require('path');
var src = process.argv[2];
if (!src) { console.error('usage : node construire.js dossier-du-paquet'); process.exit(1); }
var liste = '一二三四五六七八九十人口日月山水火木土天大小上下中女子手目耳马牛羊鱼鸟门米云雨田你好国朋友谢妈爸王白心石竹虫车花我爱熊猫';
var lignes = Array.from(liste).map(function (c) {
  var d = JSON.parse(fs.readFileSync(path.join(src, c + '.json'), 'utf8'));
  return JSON.stringify(c) + ':' + JSON.stringify({ strokes: d.strokes, medians: d.medians });
});
var version = JSON.parse(fs.readFileSync(path.join(src, 'package.json'), 'utf8')).version;
fs.writeFileSync(path.join(__dirname, 'caracteres.js'),
  '// Tracés et médianes des traits, dans l\'ordre : paquet npm hanzi-writer-data ' + version + ' (David Chanin), issu de Make Me a Hanzi\n' +
  '// (Shaunak Kishore), lui-même dérivé des polices Arphic. Licence : Arphic Public License, voir LICENCE-ARPHICPL.TXT et SOURCE.md.\n' +
  '// Fichier produit par construire.js : les données sont recopiées telles quelles (strokes, medians), un caractère par ligne.\n' +
  'window.HANZI = {\n' + lignes.join(',\n') + '\n};\n');
console.log(lignes.length + ' caractères, version ' + version);
