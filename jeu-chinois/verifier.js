// node verifier.js : pour chacun des caractères du jeu, vérifie que les données de tracé sont là, que le nombre de traits
// des données est bien celui de la table écrite à la main ci-dessous, et que pinyin, ton, sens et aide sont renseignés.
// Vérifie aussi les mots, les gestes, les règles et les étapes. Sort avec le code 1 au moindre souci.
'use strict';
var fs = require('fs'), path = require('path');
global.window = {};
require('./donnees/caracteres.js');
var H = global.window.HANZI, L = require('./lecons.js');
var soucis = 0;
function dit(ok, texte) { if (!ok) { soucis++; console.log('  ECHEC ' + texte); } return ok; }

// Table des nombres de traits, écrite à la main (dictionnaire), indépendante de lecons.js et des données.
var TRAITS = {
  '一': 1, '二': 2, '三': 3, '四': 5, '五': 4, '六': 4, '七': 2, '八': 2, '九': 2, '十': 2,
  '人': 2, '口': 3, '日': 4, '月': 4, '山': 3, '水': 4, '火': 4, '木': 4, '土': 3, '天': 4,
  '大': 3, '小': 3, '上': 3, '下': 3, '中': 4, '女': 3, '子': 3, '手': 4, '目': 5, '耳': 6,
  '马': 3, '牛': 4, '羊': 6, '鱼': 8, '鸟': 5, '门': 3, '米': 6, '云': 4, '雨': 8, '田': 5,
  '你': 7, '好': 6, '国': 8, '朋': 8, '友': 4, '谢': 12, '妈': 6, '爸': 8,
  '王': 4, '白': 5, '心': 4, '石': 5, '竹': 6, '虫': 6, '车': 4, '花': 7, '我': 7, '爱': 10, '熊': 14, '猫': 11
};
// Le ton se lit sur l'accent du pinyin.
var ACCENTS = { 'āēīōūǖ': 1, 'áéíóúǘ': 2, 'ǎěǐǒǔǚ': 3, 'àèìòùǜ': 4 };
function tonDe(p) { var t = 0; Array.from(p).forEach(function (l) { for (var k in ACCENTS) if (k.indexOf(l) >= 0) t = ACCENTS[k]; }); return t; }

var vus = {};
L.CARACTERES.forEach(function (k) {
  var d = H[k.c], ok = true;
  ok = dit(!vus[k.c], k.c + ' : en double') && ok; vus[k.c] = 1;
  ok = dit(!!d && Array.isArray(d.strokes) && Array.isArray(d.medians), k.c + ' : données absentes') && ok;
  if (d) {
    ok = dit(d.strokes.length === d.medians.length, k.c + ' : autant de médianes que de traits') && ok;
    ok = dit(d.strokes.length === TRAITS[k.c], k.c + ' : ' + d.strokes.length + ' traits dans les données, ' + TRAITS[k.c] + ' attendus') && ok;
    ok = dit(d.medians.every(function (m) { return m.length >= 2 && m.every(function (q) { return q.length === 2 && isFinite(q[0]) && isFinite(q[1]); }); }), k.c + ' : médiane incomplète') && ok;
    ok = dit(d.strokes.every(function (s) { return /^M[\d\s.\-MLQCZ]+Z?\s*$/i.test(s); }), k.c + ' : tracé illisible') && ok;
  }
  ok = dit(k.n === TRAITS[k.c], k.c + ' : n=' + k.n + ' dans lecons.js, ' + TRAITS[k.c] + ' attendus') && ok;
  ok = dit(!!k.p && tonDe(k.p) === k.t && k.t >= 1 && k.t <= 4, k.c + ' : pinyin « ' + k.p + ' » et ton ' + k.t + ' ne vont pas ensemble') && ok;
  ok = dit(!!k.s && !!k.le && !!k.aide, k.c + ' : sens, article ou aide manquant') && ok;
  ok = dit(!k.img || !!L.DESSINS[k.img], k.c + ' : dessin ' + k.img + ' absent') && ok;
  if (ok) console.log('  ok   ' + k.c + '  ' + k.p + ' (ton ' + k.t + ')  ' + k.n + ' traits  ' + k.s);
});
dit(Object.keys(TRAITS).length === L.CARACTERES.length && Object.keys(H).length === L.CARACTERES.length,
  'la table (' + Object.keys(TRAITS).length + '), lecons.js (' + L.CARACTERES.length + ') et les données (' + Object.keys(H).length + ') n’ont pas les mêmes caractères');

Object.keys(L.MOTS).forEach(function (m) {
  var w = L.MOTS[m], syl = w.p.toLowerCase().replace(/\s/g, '');
  dit(Array.from(m).every(function (c) { return L.CAR[c]; }), 'mot ' + m + ' : caractère inconnu');
  dit(!!w.p && !!w.s && !!w.de && !!w.aide, 'mot ' + m + ' : champ manquant');
  // chaque syllabe du mot est celle du caractère, avec son ton ou au ton neutre
  var reste = syl, bon = Array.from(m).every(function (c) {
    var p = L.CAR[c] ? L.CAR[c].p : '?', nu = p.normalize('NFD').replace(/[\u0300\u0301\u0304\u030c]/g, '').normalize('NFC');
    if (reste.indexOf(p) === 0) { reste = reste.slice(p.length); return true; }
    if (reste.indexOf(nu) === 0) { reste = reste.slice(nu.length); return true; }
    return false;
  });
  // deux troisièmes tons de suite : le premier se dit au deuxième ton, il faut l'annoncer (et seulement dans ce cas)
  var tons = Array.from(m).map(function (c) { return L.CAR[c] ? L.CAR[c].t : 0; }), creux = tons.some(function (t, i) { return t === 3 && tons[i + 1] === 3; });
  dit(creux === !!w.oral, 'mot ' + m + (creux ? ' : deux tons creux de suite, « oral » manque' : ' : « oral » de trop'));
  if (w.oral) dit(w.oral.split(' ').map(tonDe).join('') === tons.map(function (t, i) { return t === 3 && tons[i + 1] === 3 ? 2 : t; }).join(''), 'mot ' + m + ' : « ' + w.oral + ' » ne suit pas le changement de ton');
  // la recette doit suffire pour choisir les tuiles, étiquetées avec le sens court : chaque caractère y est cité, par son sens ou lui-même
  Array.from(m).forEach(function (c, i, cs) {
    var k = L.CAR[c], jumeau = cs.some(function (d) { return d !== c && L.CAR[d].s === k.s; });
    dit(w.de.indexOf(c) >= 0 || !jumeau && k.s.split(', ').some(function (s) { return w.de.indexOf(s) >= 0; }), 'mot ' + m + ' : « ' + w.de + ' » ne permet pas de trouver ' + c + ' (' + k.s + ')');
  });
  dit(bon && !reste, 'mot ' + m + ' : le pinyin « ' + w.p + ' » ne correspond pas à ses caractères');
});
// Pinyin et sens relus un par un (pinyin et tons : dictionnaire CC-CEDICT) : la moindre retouche dans lecons.js doit être refaite ici en connaissance de cause.
var RELU = ('一 yī un|二 èr deux|三 sān trois|四 sì quatre|五 wǔ cinq|六 liù six|七 qī sept|八 bā huit|九 jiǔ neuf|十 shí dix|人 rén personne|口 kǒu bouche|日 rì soleil|月 yuè lune|' +
  '山 shān montagne|水 shuǐ eau|火 huǒ feu|木 mù arbre|土 tǔ terre|天 tiān ciel|大 dà grand|小 xiǎo petit|上 shàng dessus|下 xià dessous|中 zhōng milieu|女 nǚ femme|子 zǐ enfant|' +
  '手 shǒu main|目 mù œil|耳 ěr oreille|马 mǎ cheval|牛 niú vache|羊 yáng mouton|鱼 yú poisson|鸟 niǎo oiseau|门 mén porte|米 mǐ riz|云 yún nuage|雨 yǔ pluie|田 tián champ|' +
  '你 nǐ toi|好 hǎo bon, bien|国 guó pays|朋 péng ami|友 yǒu ami|谢 xiè remercier|妈 mā maman|爸 bà papa|王 wáng roi|白 bái blanc|心 xīn cœur|石 shí pierre|竹 zhú bambou|虫 chóng insecte|' +
  '车 chē voiture|花 huā fleur|我 wǒ moi, je|爱 ài aimer|熊 xióng ours|猫 māo chat').split('|');
var RELU_MOTS = ('火山 huǒshān le volcan|山水 shānshuǐ le paysage|大人 dàren l’adulte|大小 dàxiǎo la taille|水牛 shuǐniú le buffle|小鸟 xiǎoniǎo le petit oiseau|木马 mùmǎ le cheval de bois|大米 dàmǐ le riz|' +
  '水田 shuǐtián la rizière|白云 báiyún le nuage blanc|竹子 zhúzi le bambou|小心 xiǎoxīn attention !|你好 nǐ hǎo bonjour|朋友 péngyou l’ami, l’amie|谢谢 xièxie merci|妈妈 māma maman|爸爸 bàba papa|' +
  '我爱你 wǒ ài nǐ je t’aime|中国 Zhōngguó la Chine|火车 huǒchē le train|国王 guówáng le roi|熊猫 xióngmāo le panda').split('|');
dit(RELU.join('|') === L.CARACTERES.map(function (k) { return k.c + ' ' + k.p + ' ' + k.s; }).join('|'), 'caractères : pinyin ou sens différents de la table relue');
dit(RELU_MOTS.join('|') === Object.keys(L.MOTS).map(function (m) { return m + ' ' + L.MOTS[m].p + ' ' + L.MOTS[m].s; }).join('|'), 'mots : pinyin ou sens différents de la table relue');
// L'aide « à la française » suit une seule règle, du pinyin vers le français : début de syllabe, puis fin de syllabe.
var DEBUTS = { zh: 'dj', ch: 'tch', sh: 'ch', b: 'b', p: 'p', m: 'm', f: 'f', d: 'd', t: 't', n: 'n', l: 'l', g: 'g', k: 'k', h: 'h', j: 'dj', q: 'tch', x: 's', r: 'j', z: 'dz', s: 's' };
var FINS = { a: 'a', o: 'ouo', e: 'eu', i: 'i', u: 'ou', 'ü': 'u', ai: 'aï', ei: 'eï', ao: 'ao', ou: 'o-ou', an: 'ane', en: 'enn', ang: 'ang', eng: 'eung', ong: 'ong', ia: 'ia', ie: 'ié', iao: 'iao', iu: 'iou', ian: 'iène',
  'in': 'ine', iong: 'iong', ua: 'oua', uo: 'ouo', ui: 'ouei' };
var ENTIERS = { yi: 'i', er: 'eur', wu: 'ou', yu: 'yu', yue: 'yué', yun: 'yunn', yang: 'yang', you: 'yo-ou', wang: 'ouang', wo: 'ouo', ai: 'aï' };
function aideDe(p) {
  var nu = p.normalize('NFD').replace(/[\u0300\u0301\u0304\u030c]/g, '').normalize('NFC'), m = /^(zh|ch|sh|[bpmfdtnlgkhjqxrzs])(.+)$/.exec(nu);
  if (ENTIERS[nu]) return ENTIERS[nu];
  if (!m) return '?';
  if (m[2] === 'i' && /^(zh|ch|sh|r|z|s)$/.test(m[1])) return (m[1] === 's' ? 'ss' : DEBUTS[m[1]]) + 'eu';     // zi, si, shi, ri : un « i » qui ne se dit pas « i »
  return DEBUTS[m[1]] + (FINS[m[2]] || '?');
}
L.CARACTERES.forEach(function (k) { dit(aideDe(k.p) === k.aide, k.c + ' : aide « ' + k.aide + ' », la règle donne « ' + aideDe(k.p) + ' » pour ' + k.p); });
Object.keys(L.MOTS).forEach(function (m) {
  var attendue = Array.from(m).map(function (c) { return L.CAR[c].aide; }).join('-');
  dit(L.MOTS[m].aide.replace(/ /g, '-') === attendue, 'mot ' + m + ' : aide « ' + L.MOTS[m].aide + ' », attendue « ' + attendue + ' »');
});
Object.keys(L.GESTES).forEach(function (g) { var de = L.GESTES[g].de; dit(H[de[0]] && H[de[0]].medians[de[1]], 'geste ' + g + ' : trait introuvable'); });
Object.keys(L.REGLES).forEach(function (r) { var R = L.REGLES[r]; dit(H[R.c] && R.a < R.b && R.b < H[R.c].strokes.length, 'règle ' + r + ' : traits introuvables ou ordre faux'); });

var appris = { '4': {}, '7': {} };
['4', '7'].forEach(function (age) {
  var E = L.ETAPES[age], ids = {};
  dit(E.length >= 10, age + ' ans : ' + E.length + ' étapes, il en faut 10');
  E.forEach(function (e) {
    dit(!ids[e.id], age + ' ans, ' + e.id + ' : identifiant en double'); ids[e.id] = 1;
    dit(!!e.titre && !!H[e.signe], age + ' ans, ' + e.id + ' : titre ou signe manquant');
    (e.gestes || []).forEach(function (g) { dit(!!L.GESTES[g], e.id + ' : geste ' + g); });
    (e.neufs || []).forEach(function (c) { dit(!!L.CAR[c], e.id + ' : caractère ' + c); dit(!appris[age][c], e.id + ' : ' + c + ' déjà appris'); appris[age][c] = 1; });
    (e.revus || []).forEach(function (c) { dit(!!appris[age][c], e.id + ' : ' + c + ' revu sans avoir été appris'); });
    Object.keys(e.regles || {}).forEach(function (c) { var R = L.REGLES[e.regles[c]]; dit(R && R.c === c && e.neufs.indexOf(c) >= 0, e.id + ' : règle sur ' + c); });
    (e.mots || []).forEach(function (m) { dit(!!L.MOTS[m] && Array.from(m).every(function (c) { return appris[age][c]; }), e.id + ' : le mot ' + m + ' utilise un caractère pas encore appris'); });
  });
});
dit(Object.keys(appris['7']).length === L.CARACTERES.length, '7 ans : ' + Object.keys(appris['7']).length + ' caractères appris sur ' + L.CARACTERES.length);
dit(fs.existsSync(path.join(__dirname, 'donnees', 'LICENCE-ARPHICPL.TXT')) && fs.existsSync(path.join(__dirname, 'donnees', 'SOURCE.md')), 'licence ou mention de la source absente');

console.log(L.CARACTERES.length + ' caractères, ' + Object.keys(L.MOTS).length + ' mots, ' + L.ETAPES['4'].length + ' étapes à 4 ans (' + Object.keys(appris['4']).length +
  ' caractères), ' + L.ETAPES['7'].length + ' étapes à 7 ans (' + Object.keys(appris['7']).length + ' caractères).');
console.log(soucis ? soucis + ' souci(s).' : 'Tout est en ordre.');
process.exit(soucis ? 1 : 0);
