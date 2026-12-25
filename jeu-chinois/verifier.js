// node verifier.js : pour chacun des caractères du jeu, vérifie que les données de tracé sont là, que le nombre de traits
// des données est bien celui de la table écrite à la main ci-dessous, et que pinyin, ton, sens et aide sont renseignés.
// Vérifie aussi les mots, les gestes, les règles et les étapes. Sort avec le code 1 au moindre souci.
'use strict';
var fs = require('fs'), path = require('path');
global.window = {};
require('./donnees/caracteres.js');
require('./donnees/caracteres-grands.js');
var H = global.window.HANZI, CLES = global.window.HANZI_CLES, L = require('./grands.js'); require('./petits.js');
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
dit(Object.keys(TRAITS).length === L.CARACTERES.length && Object.keys(H).length === L.CARACTERES.length + L.GRANDS.length,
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


/* ---------- les grandes missions (grands.js) : 74 caractères de plus, douze missions ---------- */
// Table écrite à la main : caractère, pinyin, nombre de traits (dictionnaire ; comparée aussi à CC-CEDICT et pypinyin au moment de l'écrire).
var RELU_GRANDS = '林lín8 森sēn12 明míng8 休xiū6 男nán7 力lì2 从cóng4 众zhòng6 尖jiān6 河hé8 海hǎi10 湖hú12 草cǎo9 打dǎ5 推tuī11 说shuō9 话huà8 她tā6 吃chī6 喝hē12 想xiǎng13 百bǎi6 星xīng9 期qī12 电diàn5 脑nǎo10 影yǐng15 飞fēi3 机jī6 冰bīng6 箱xiāng15 ' +
  '太tài4 犬quǎn4 午wǔ4 入rù2 本běn5 末mò5 未wèi5 青qīng8 清qīng11 晴qíng12 请qǐng10 情qíng11 吗ma6 方fāng4 房fáng8 放fàng8 蚂mǎ9 买mǎi6 卖mài8 糖táng16 汤tāng6 是shì9 不bù4 有yǒu6 没méi7 只zhī5 张zhāng7 条tiáo7 个gè3 两liǎng7 书shū4 纸zhǐ7 ' +
  '的de8 谁shéi10 什shén4 么me3 也yě3 今jīn4 在zài6 家jiā10 看kàn9 茶chá9 来lái7';
dit(RELU_GRANDS === L.GRANDS.map(function (k) { return k.c + k.p + k.n; }).join(' '), 'grands : pinyin ou nombre de traits différents de la table relue');
FINS.iang = 'iang'; FINS.ing = 'ing'; FINS.uan = 'uène'; ENTIERS.ying = 'ying'; ENTIERS.wei = 'oueï'; ENTIERS.ye = 'yé'; DEBUTS.c = 'ts';
L.GRANDS.forEach(function (k) {
  var d = H[k.c]; dit(!vus[k.c], k.c + ' : en double'); vus[k.c] = 1;
  dit(d && d.strokes.length === k.n && d.medians.length === k.n && d.medians.every(function (m) { return m.length >= 2; }), k.c + ' : tracé absent ou nombre de traits faux');
  dit(tonDe(k.p) === k.t, k.c + ' : ton ' + k.t + ' et pinyin ' + k.p); dit(L.CARACTERES.every(function (x) { return x.s !== k.s; }) && L.GRANDS.every(function (x) { return x === k || x.s !== k.s; }), k.c + ' : même sens qu’un autre, « ' + k.s + ' »');
  var nu = k.p.normalize('NFD').replace(/[\u0300\u0301\u0304\u030c]/g, ''), attendue = /^c[^h]/.test(nu) ? 'ts' + FINS[nu.slice(1)] : nu === 'ge' ? 'gueu' : aideDe(k.p); dit(attendue === k.aide, k.c + ' : aide « ' + k.aide + ' », la règle donne « ' + attendue + ' »');
});
// Les mots : chaque syllabe est celle de son caractère, avec son ton ou au ton neutre.
function lireMot(m, p) { var reste = p.toLowerCase().replace(/[ ’]/g, ''); return Array.from(m).every(function (c) { var q = L.CAR[c].p, nu = q.normalize('NFD').replace(/[\u0300\u0301\u0304\u030c]/g, '').normalize('NFC'); var pris = [q, nu].filter(function (x) { return reste.indexOf(x) === 0; })[0]; if (!pris) return false; reste = reste.slice(pris.length); return true; }) && !reste; }
var RELU_SENS = '明天=demain 电脑=l’ordinateur 电话=le téléphone 电影=le film 飞机=l’avion 手机=le téléphone portable 冰箱=le réfrigérateur 电车=le tramway 海马=l’hippocampe 河马=l’hippopotame 星期=la semaine 三月=mars 五月=mai 十二月=décembre 星期一=lundi 星期三=mercredi 星期四=jeudi 没有=ne pas avoir 什么=quoi 今天=aujourd’hui 青草=l’herbe verte 看书=lire un livre 下雨=il pleut';
dit(RELU_SENS === Object.keys(L.MOTS_GRANDS).map(function (m) { return m + '=' + L.MOTS_GRANDS[m].s; }).join(' '), 'grands mots : sens différents de la table relue');
Object.keys(L.MOTS_GRANDS).forEach(function (m) { dit(lireMot(m, L.MOTS_GRANDS[m].p), 'mot ' + m + ' : pinyin ' + L.MOTS_GRANDS[m].p); });

// Les morceaux des caractères composés, relus à la main : une question de composition ou de clé doit y correspondre.
var COMPOSES = { '明': '日月', '男': '田力' }, CLE_DE = { '河': 'eau', '海': 'eau', '湖': 'eau', '清': 'eau', '草': 'plante', '花': 'plante', '打': 'main', '推': 'main', '说': 'parole', '话': 'parole', '请': 'parole', '喝': 'bouche', '吃': 'bouche', '妈': 'femme', '她': 'femme', '想': 'cœur', '蚂': 'insecte' };
var NB_CLE = { eau: 3, plante: 3, main: 3, parole: 2, bouche: 3, femme: 3, 'cœur': 4, insecte: 6 };
Object.keys(CLES).forEach(function (c) { dit(CLE_DE[c] && CLES[c].length === NB_CLE[CLE_DE[c]] && CLES[c].every(function (i) { return H[c].strokes[i]; }), c + ' : clé peinte en rouge'); });

// La bonne réponse de chaque question, écrite à la main une deuxième fois, dans l'ordre de grands.js.
var BONNES = {
  additions: 'un petit bois|森|日 月|elle se repose|田 力|pointu|suivre|la foule', cles: 'la rivière|l’herbe|frapper|湖|吃|说|话|她|penser', nombres: '二十二|六十三|mai|十 二 月|jeudi|星期五',
  devinettes: 'l’ordinateur|le téléphone|le film|飞 机|冰 箱|le téléphone portable|l’hippopotame|海马|电 车', pieges: '犬|午|白|cent|本|末|入|trois', sons: 'limpide|晴|请|情|{fáng}|方|la fourmi|马',
  tons: 'monte {2}|{mài}|{hǎo}|{liù}|{ní hǎo}|海马 {hǎimǎ}|plat, puis montant {1} {2}', phrases: '我 爱 妈妈|Le chat mange le poisson.|鱼 不 吃 猫|你 喝 水 吗|Je ne suis pas le roi.|我 没 有 猫|As-tu un cheval ?|我 不 喝 汤',
  compteurs: '本|张|条|个|两只猫|五 只 鸟|书|我 有 两 本 书', questions: '我 的 猫|le livre de maman|谁 吃 鱼|你 吃 什么|我 喝 水|我 也 爱 妈妈|à toi|À qui est le chat ?', histoire: 'Il pleut.|à la maison|Il lit un livre.|le panda|du thé|Non, il a de l’eau.|水|熊猫 喝 水'
};
function connu(w) { return L.CAR[w] || L.MOTS[w] || L.MOTS_GRANDS[w]; }
function dessinable(t, ou) { Array.from(String(t)).forEach(function (c) { if (/[\u2e80-\u9fff\uf900-\ufaff\uff00-\uffef]/.test(c)) dit(!!H[c] && !!L.CAR[c], ou + ' : ' + c + ' n’a pas de dessin (aucune police chinoise n’est supposée)'); }); }
// un pinyin entre accolades juste après un mot chinois doit être le sien ; seul, il doit exister
function pinyins(t, ou) {
  String(t).replace(/([\u4e00-\u9fff]+) \{([^}]+)\}/g, function (_, z, p) { dit(lireMot(z, p), ou + ' : ' + z + ' ne se lit pas ' + p); return ''; });
}
function verifieQuestion(q, ou) {
  dit(!!q.d && !!q.a && !!q.r, ou + ' : consigne, aide ou explication manquante');
  [q.d, q.m, q.a, q.r, q.res].concat(q.c || [], q.o || [], q.l || []).forEach(function (t) { if (t) { dessinable(t, ou); pinyins(t, ou); dit(!/[47] ans/.test(t), ou + ' : un âge est écrit'); } });
  (q.lex ? q.lex.split(' ') : []).forEach(function (w) { dit(!!connu(w), ou + ' : lexique, ' + w); dit(q.m.replace(/ /g, '').indexOf(w) >= 0, ou + ' : ' + w + ' est au lexique mais pas dans la phrase'); });
  if (q.c) {
    dit(q.c.length >= 2 && new Set(q.c).size === q.c.length, ou + ' : réponses en double'); dit(q.a.indexOf(q.c[0]) < 0 || q.c[0].length < 3, ou + ' : l’aide donne la réponse');
    if (q.cle) dit(!!CLES[q.m], ou + ' : clé inconnue');
  } else {
    dit(q.o.concat(q.l).every(connu), ou + ' : pièce inconnue'); dit(q.l.length && q.l.every(function (w) { return q.o.indexOf(w) < 0; }) && new Set(q.l).size === q.l.length, ou + ' : une pièce en trop est aussi une bonne pièce');
    if (q.res) dit(COMPOSES[q.res] === q.o.join(''), ou + ' : ' + q.res + ' ne se fait pas ainsi'); else dit(!q.libre, ou + ' : ordre libre sans résultat');
  }
}
var nbQ = 0, ids9 = {}, G9 = L.ETAPES['9'], sus = {};
L.CARACTERES.forEach(function (k) { sus[k.c] = 1; });
dit(G9.length >= 8, 'il faut au moins huit grandes missions'); G9.forEach(function (e, i) { dit(!i || e.age > G9[i - 1].age, e.id + ' : les missions vont du plus simple au plus difficile'); });
G9.forEach(function (e) {
  dit(!ids9[e.id] && !!e.titre && !!H[e.signe], e.id + ' : identifiant, titre ou signe'); ids9[e.id] = 1; dessinable(e.titre + e.sous + (e.ditLecon || ''), e.id);
  (e.neufs || []).forEach(function (c) { dit(L.CAR[c] && !sus[c], e.id + ' : ' + c + ' déjà vu ou inconnu'); sus[c] = 1; });
  (e.lecon || []).forEach(function (w) { w = Array.isArray(w) ? w[0] : w; dit(!!connu(w), e.id + ' : leçon ' + w); if (e.cles) dit(!!CLES[w], e.id + ' : clé de ' + w); });
  (e.mots || []).forEach(function (w) { dit(!!connu(w), e.id + ' : mot ' + w); }); (e.ecrireMots || []).forEach(function (w) { dit(!!L.MOTS_GRANDS[w] && Array.from(w).every(function (c) { return L.CARACTERES.indexOf(L.CAR[c]) >= 0 || G9.some(function (x) { return x.ecrire && x.ecrire.indexOf(c) >= 0; }); }), e.id + ' : ' + w + ' demande un caractère jamais écrit'); });
  if (e.examen) { dit(e.examen.length === 2 * e.ecrireMots.length && e.examen.every(function (x) { return ids9[x] && x !== e.id; }), e.id + ' : missions à revoir'); return; }
  dit(e.ecrire.every(function (c) { return L.CAR[c]; }), e.id + ' : à écrire');
  var b = BONNES[e.id].split('|'); dit(b.length === e.q.length, e.id + ' : ' + e.q.length + ' questions, ' + b.length + ' réponses relues');
  e.q.forEach(function (q, i) { nbQ++; verifieQuestion(q, e.id + ' ' + (i + 1)); dit((q.c ? q.c[0] : q.o.join(' ')) === b[i], e.id + ' ' + (i + 1) + ' : la réponse relue est « ' + b[i] + ' »');
    // rien d'inconnu : chaque caractère montré est déjà appris, ou neuf dans cette mission
    Array.from([q.m, q.lex].concat(q.c || [], q.o || [], q.l || []).join('')).forEach(function (c) { if (L.CAR[c]) dit(sus[c], e.id + ' ' + (i + 1) + ' : ' + c + ' n’est pas encore appris'); }); });
});
// les nombres : relus par un petit calcul indépendant (du chinois vers le nombre), pour tous ceux que le jeu peut tirer
var CHIF = '一二三四五六七八九';
function valeur(t) { var n = 0, x = 0; Array.from(t).forEach(function (c) { var i = CHIF.indexOf(c); if (i >= 0) x = i + 1; else { n += (x || 1) * (c === '百' ? 100 : 10); x = 0; } }); return n + x; }
for (var n = 22; n < 999; n++) if (/^[2-9]{2,3}$/.test(n) && new Set(String(n)).size === String(n).length) {
  var ql = L.calcul('lire', n), qe = L.calcul('ecrire', n); verifieQuestion(ql, 'lire ' + n); verifieQuestion(qe, 'écrire ' + n);
  dit(valeur(ql.m) === n && ql.c[0] === String(n) && valeur(qe.o.join('')) === n && qe.o.length === (n > 99 ? 5 : 3), 'nombre ' + n + ' : ' + ql.m);
}
dit(valeur('十五') + valeur('七') === valeur('二十二') && valeur('七十') - valeur('七') === valeur('六十三'), 'calculs des nombres');
// dérouler cent fois chaque mission : des activités entières, une longueur raisonnable, jamais deux fois la même question
G9.forEach(function (e) { for (var t = 0; t < 100; t++) { var A = L.deroulerGrand(e, function () { return ['一']; }), cs = A.filter(function (a) { return a.t === 'q'; }).map(function (a) { return a.m + a.i; }); if (!dit(A.length >= 12 && A.length <= 20 && A.every(function (a) { return a && a.t && (a.t !== 'q' && a.t !== 'calcul' || L.question(a)); }) && new Set(cs).size === cs.length, e.id + ' : mission de ' + A.length + ' activités')) break; } });

/* ---------- les toutes petites étapes (petits.js) ---------- */
L.ETAPES['3'].forEach(function (e) {
  dit(!!e.titre && !!H[e.signe] && e.a.length >= 3 && e.a.length <= 4, e.id + ' : trois ou quatre petites activités');
  e.a.forEach(function (a) {
    if (a.t === 'geste') dit(!!L.GESTES[a.g], e.id + ' : geste ' + a.g); else if (a.t === 'trace') dit(L.CAR[a.c].n === 1, e.id + ' : un seul trait à tracer');
    else dit(L.CAR[a.c] && L.CAR[a.autre] && a.c !== a.autre && (a.t === 'pareil' || a.t === 'image' && L.DESSINS[L.CAR[a.c].img] && L.DESSINS[L.CAR[a.autre].img]), e.id + ' : ' + a.t + ' ' + a.c);
  });
});
console.log(L.GRANDS.length + ' caractères de plus, ' + G9.length + ' grandes missions, ' + nbQ + ' questions relues ; ' + L.ETAPES['3'].length + ' toutes petites étapes.');
console.log(L.CARACTERES.length + ' caractères, ' + Object.keys(L.MOTS).length + ' mots, ' + L.ETAPES['4'].length + ' étapes à 4 ans (' + Object.keys(appris['4']).length +
  ' caractères), ' + L.ETAPES['7'].length + ' étapes à 7 ans (' + Object.keys(appris['7']).length + ' caractères).');
console.log(soucis ? soucis + ' souci(s).' : 'Tout est en ordre.');
process.exit(soucis ? 1 : 0);
