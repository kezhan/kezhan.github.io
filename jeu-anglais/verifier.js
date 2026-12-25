#!/usr/bin/env node
// node jeu-anglais/verifier.js : contrôle les mots de mots.js, sans navigateur. Code de sortie 1 au moindre écart.
//   1. chaque mot, son article, son pluriel, son sens et sa prononciation sont comparés à la table relue ci-dessous ;
//      la phonétique vient du paquet npm ipa-dict (en_UK), complétée par le Cambridge Dictionary (voir outils-jeux/sources.md) ;
//   2. la règle des prononciations écrites : « ç » si et seulement si le mot a le son /θ/ (langue entre les dents) ;
//   3. deux mots qui ne se prononcent pas pareil ne s'écrivent jamais pareil (mouth et mouse) ;
//   4. les grandes escales (grands.js) : chaque phrase juste respecte les règles de grammaire ci-dessous, chaque phrase fausse en viole une ;
//      une seule bonne réponse partout, chaque erreur est expliquée ; heures, nombres, scènes, comparaisons et calculs sont refaits ici, par un autre chemin.
'use strict';
var path = require('path'), fs = require('fs');
var window = {}; new Function('window', fs.readFileSync(path.join(__dirname, 'mots.js'), 'utf8'))(window);
var M = window.Anglais.MOTS, soucis = 0, faits = 0;
function dit(ok, texte) { faits++; if (!ok) { soucis++; console.log('  ECHEC ' + texte); } }

// identifiant | anglais | article | pluriel | français | phonétique | prononciation écrite
var TABLE = [
  'mother|mother|a|mothers|la mère|ˈmʌðɐ|meu-zeu',
  'father|father|a|fathers|le père|fˈɑːðɐ|fa-zeu',
  'sister|sister|a|sisters|la sœur|sˈɪstɐ|sis-teu',
  'brother|brother|a|brothers|le frère|bɹˈʌðɐ|breu-zeu',
  'baby|baby|a|babies|le bébé|bˈeɪbi|bèï-bi',
  'grandma|grandma|a|grandmas|mamie|ɡɹˈændmɑː|grann-ma',
  'grandpa|grandpa|a|grandpas|papi|ɡɹˈændpɑː|grann-pa',
  'red|red|||rouge|ɹˈɛd|rèd',
  'blue|blue|||bleu|blˈuː|blou',
  'yellow|yellow|||jaune|jˈɛləʊ|yè-lô',
  'green|green|||vert|ɡɹˈiːn|grine',
  'orange|orange|||orange|ˈɒɹɪndʒ|o-rinndj',
  'pink|pink|||rose|pˈɪŋk|pinnk',
  'purple|purple|||violet|pˈɜːpəl|peu-peul',
  'black|black|||noir|blˈæk|blak',
  'white|white|||blanc|wˈaɪt|ouaïtt',
  'brown|brown|||marron|bɹˈaʊn|braoune',
  'n1|one|||un|wˈɒn|ouane',
  'n2|two|||deux|tˈuː|tou',
  'n3|three|||trois|θɹˈiː|çrii',
  'n4|four|||quatre|fˈɔː|fô',
  'n5|five|||cinq|fˈaɪv|faïv',
  'n6|six|||six|sˈɪks|siks',
  'n7|seven|||sept|sˈɛvən|sè-veune',
  'n8|eight|||huit|ˈeɪt|èïtt',
  'n9|nine|||neuf|nˈaɪn|naïne',
  'n10|ten|||dix|tˈɛn|tène',
  'n11|eleven|||onze|ɪlˈɛvən|i-lè-veune',
  'n12|twelve|||douze|twˈɛlv|touèlv',
  'n13|thirteen|||treize|θɜːtˈiːn|çeu-tine',
  'n14|fourteen|||quatorze|fɔːtˈiːn|fô-tine',
  'n15|fifteen|||quinze|fɪftˈiːn|fif-tine',
  'n16|sixteen|||seize|sɪkstˈiːn|siks-tine',
  'n17|seventeen|||dix-sept|sˌɛvəntˈiːn|sè-veune-tine',
  'n18|eighteen|||dix-huit|eɪtˈiːn|èï-tine',
  'n19|nineteen|||dix-neuf|naɪntˈiːn|naïne-tine',
  'n20|twenty|||vingt|twˈɛnti|touènn-ti',
  'lion|lion|a|lions|un lion|lˈaɪən|laï-eune',
  'elephant|elephant|an|elephants|un éléphant|ˈɛlɪfənt|è-li-feunnte',
  'monkey|monkey|a|monkeys|un singe|mˈʌnki|meunn-ki',
  'giraffe|giraffe|a|giraffes|une girafe|dʒɪɹˈɑːf|dji-raf',
  'zebra|zebra|a|zebras|un zèbre|zˈɛbɹɐ|zè-bra',
  'tiger|tiger|a|tigers|un tigre|tˈaɪɡɐ|taï-gueu',
  'bear|bear|a|bears|un ours|bˈeə|bè-eu',
  'snake|snake|a|snakes|un serpent|snˈeɪk|snèïk',
  'penguin|penguin|a|penguins|un manchot|pˈɛŋɡwɪn|pènn-gouine',
  'crocodile|crocodile|a|crocodiles|un crocodile|kɹˈɒkədˌaɪl|cro-co-daïl',
  'cow|cow|a|cows|une vache|kˈaʊ|kaou',
  'pig|pig|a|pigs|un cochon|pˈɪɡ|pig',
  'horse|horse|a|horses|un cheval|hˈɔːs|hôss',
  'sheep|sheep|a|sheep|un mouton|ʃˈiːp|chiip',
  'hen|hen|a|hens|une poule|hˈɛn|hène',
  'duck|duck|a|ducks|un canard|dˈʌk|deuk',
  'dog|dog|a|dogs|un chien|dˈɒɡ|dog',
  'cat|cat|a|cats|un chat|kˈæt|katt',
  'rabbit|rabbit|a|rabbits|un lapin|ɹˈæbɪt|ra-bitt',
  'mouse|mouse|a|mice|une souris|mˈaʊs|maouss',
  'apple|apple|an|apples|une pomme|ˈæpəl|a-peul',
  'banana|banana|a|bananas|une banane|bɐnˈɑːnɐ|beu-na-na',
  'orange_f|orange|an|oranges|une orange|ˈɒɹɪndʒ|o-rinndj',
  'strawberry|strawberry|a|strawberries|une fraise|stɹˈɔːbəɹi|strô-beu-ri',
  'pear|pear|a|pears|une poire|pˈeə|pè-eu',
  'grapes|grapes||grapes|du raisin|ɡɹˈeɪps|grèïps',
  'lemon|lemon|a|lemons|un citron|lˈɛmən|lè-meune',
  'cherries|cherries||cherries|des cerises|tʃˈɛɹɪz|tchè-rize',
  'carrot|carrot|a|carrots|une carotte|kˈæɹət|ka-reutt',
  'tomato|tomato|a|tomatoes|une tomate|təmˈɑːtəʊ|teu-ma-tô',
  'bread|bread||bread|du pain|bɹˈɛd|brèd',
  'cheese|cheese||cheese|du fromage|tʃˈiːz|tchiiz',
  'milk|milk||milk|du lait|mˈɪlk|milk',
  'egg|egg|an|eggs|un œuf|ˈɛɡ|èg',
  'cake|cake|a|cakes|un gâteau|kˈeɪk|kèïk',
  'fish|fish|a|fish|un poisson|fˈɪʃ|fich',
  'head|head|a|heads|la tête|hˈɛd|hèd',
  'eye|eye|an|eyes|l’œil|ˈaɪ|aï',
  'nose|nose|a|noses|le nez|nˈəʊz|nôze',
  'mouth|mouth|a|mouths|la bouche|mˈaʊθ|maouç',
  'ear|ear|an|ears|l’oreille|ˈiə|i-eu',
  'hand|hand|a|hands|la main|hˈænd|hannd',
  'foot|foot|a|feet|le pied|fˈʊt|foutt',
  'arm|arm|an|arms|le bras|ˈɑːm|âm',
  'leg|leg|a|legs|la jambe|lˈɛɡ|lèg',
  'hair|hair||hair|les cheveux|hˈeə|hè-eu',
  'sun|sun|||le soleil|sˈʌn|seune',
  'cloud|cloud|a|clouds|le nuage|klˈaʊd|klaoud',
  'rain|rain|||la pluie|ɹˈeɪn|rèïne',
  'snow|snow|||la neige|snˈəʊ|snô',
  'wind|wind|||le vent|wˈɪnd|ouinnd',
  'storm|storm|a|storms|l’orage|stˈɔːm|stôm',
  'rainbow|rainbow|a|rainbows|l’arc-en-ciel|ɹˈeɪnbəʊ|rèïne-bô',
  'hat|hat|a|hats|un chapeau|hˈæt|hatt',
  'tshirt|T-shirt|a|T-shirts|un tee-shirt|tˈiːʃɜːt|ti-cheutt',
  'dress|dress|a|dresses|une robe|dɹˈɛs|drèss',
  'trousers|trousers||trousers|un pantalon|tɹˈaʊzəz|traou-zeuz',
  'shoes|shoes||shoes|des chaussures|ʃˈuːz|chouze',
  'socks|socks||socks|des chaussettes|sˈɒks|soks',
  'coat|coat|a|coats|un manteau|kˈəʊt|kôtt',
  'scarf|scarf|a|scarves|une écharpe|skˈɑːf|skâf',
  'skirt|skirt|a|skirts|une jupe|skˈɜːt|skeutt',
  'gloves|gloves||gloves|des gants|ɡlˈʌvz|gleuvz',
  'hello|hello|||bonjour|həlˈəʊ|hè-lô',
  'goodbye|goodbye|||au revoir|ɡʊdbˈaɪ|goud-baï',
  'goodnight|good night|||bonne nuit|ɡˈʊd nˈaɪt|goud naïtt',
  'thanks|thank you|||merci|θˈæŋk jˈuː|çannk iou'
];
var vus = {}, parPron = {};
TABLE.forEach(function (l) {
  var c = l.split('|'), m = M[c[0]]; vus[c[0]] = 1;
  if (!m) { dit(false, c[0] + ' : absent de mots.js'); return; }
  [['en', c[1]], ['art', c[2]], ['pl', c[3]], ['fr', c[4]], ['pron', c[6]]].forEach(function (x) { dit(m[x[0]] === x[1], c[0] + ', ' + x[0] + ' : « ' + m[x[0]] + ' » au lieu de « ' + x[1] + ' »'); });
  dit(/ç/.test(m.pron) === /θ/.test(c[5]), c[0] + ' : « ' + m.pron + ' » ne suit pas la règle du « ç » (/' + c[5] + '/)');
  if (/ð/.test(c[5])) dit(/z/.test(m.pron), c[0] + ' : « ' + m.pron + ' », le « th » qui vibre s’écrit « z »');
  // « a » ou « an » : d'après le premier son, pas la première lettre
  if (m.art) dit(m.art === (/^[ˈˌ]?[aæɑɐeəɛɜiɪɔɒouʊʌ]/.test(c[5]) ? 'an' : 'a'), c[0] + ' : article « ' + m.art + ' » devant /' + c[5] + '/');
  var son = c[5].replace(/[ˈˌ]/g, ''); if (parPron[m.pron]) dit(parPron[m.pron].son === son, c[0] + ' et ' + parPron[m.pron].id + ' s’écrivent tous deux « ' + m.pron + ' »'); else parPron[m.pron] = { id: c[0], son: son };
});
Object.keys(M).forEach(function (id) { dit(vus[id], id + ' : pas encore relu (absent de la table)'); });
// ───────── les grandes escales ─────────
var G = require('./grands.js'), i, j;
// ce que l'anglais n'écrit jamais : [le motif, sauf si ce motif-là est aussi présent]
var FAUTES = [
  /(?<!and )\bI (is|are|has|does|gets|hasn’t|isn’t|wasn’t see|have nine)\b/, /\b(Tom|brother|He|he|She|she|This girl|the man|king) (am|are|have|don’t)\b/, /\b(Tom and Ben|My sister and I|The trains|trains|two girls|knights) (is|am|was|do)\b/, /\bWhat (are the man|does the man doing)\b/, /(?<!(Does|Can|Did) (my |your )?)\b(Tom|Lily|Anna|brother) (play|watch|do|go)\b/,
  /\b(friends|we|We) (goes|has|plays)\b/, /^(?!.*\b(is|are|am|was|were|not|What|she) (going|having|doing|playing|speaking|swimming)).*\b(Tom|friends|Anna|We|we) (playing|going|doing|having)\b/, /\bwatchs|goed|haved|gooder|seed\b/, /^(Does|Is) you\b/, /^Do your sister\b/, /^Is your (sister play|brother ride)\b/, /^Does your brother ride a bike\? — Yes, he can/,
  /\bHe hasn’t like\b/, /\bDoes she (speaks|speaking)\b/, /\bDid you (saw|sees|went)\b/, /\bcan (swims|swimming|rides)\b/, /\bthey (can|aren’t) fly\b/, /\b(is|are) (sleeps?|wears?)\b/, /\bis (a )?got\b/, /\ba orange\b|\ban (bread|eggs|day|clock)\b|\ba (bread|eggs)\b|\btwo orange\b/, /\bHow old (is the cake|apples|books)\b/, /\bmany is\b|\bmuch (apples|books)\b/, /\bI isn’t|I (does|has) like\b/,
  /\b(big|biggest|fast) than\b/, /\bslower than Tom\b/, /\bthe (big|bigger) of all\b/, /\b(most|many) interesting than\b/, /10 points, you have got 8 points\. My score is worse/, /\bThere are ___|\bThere are an?\b/, /\bhalf (to|at)\b/, /4:45 .* to (four|three)\b/, /4:15 .* (half|fifty)\b/, /thirty, (fourteen|four),/,
  /\bYesterday, I (were|am)\b/, /\bLast night, .* (was|are)\b/, /\bLast week, we (play|playing)\b/, /\b(sees|has) .*yesterday\b/, /\bWe go .* last\b/, /\bI don’t see .* was\b/, /\bthere (were|is) a king\b/, /\bboy is Ben\. (Her|He) bag\b/, /\bgirl is Lily\. (His|She) hat\b/, /\bgirl is my friend\. (He|They) is\b/, /\bhouse (in|on) the trees\b/, /\bcan’t see the dog: it is (next|on) the door\b/,
  /^(When|Who) .*— It is on the table/, /^(Where|When) .*— He is my brother/, /^(Where|Who) .*— It is in June/, /^(Where|Who) .*— Because/, /^(Why|When) .*— By bus/, /^(Who|Where) .*— A hat/, /^(Who|Why) book\b/ ];
function viole(t) { return FAUTES.some(function (f) { return f.test(t); }); }
function sansCrochets(t) { return t.replace(/\[[^\]]*\]/g, ''); }
function francais(t, ou, max) {
  dit(t.split('[').length === t.split(']').length && t.length <= (max || 90), ou + ' : texte trop long ou crochet oublié « ' + t + ' »'); dit(!/(^|\D)[47][ \u00a0]ans|'/.test(t), ou + ' : âge interdit ou apostrophe droite « ' + t + ' »');
  dit(!/[^\s][?!:;»]|«[^ ]/.test(sansCrochets(t).replace(/\d:\d/g, '').replace(/^[?!]/, '')), ou + ' : espace oubliée « ' + t + ' »');
}
function anglais(t, ou) { dit(!/['\[\]]/.test(t) && /^[\x20-\x7e’—éÉ]+$/.test(t), ou + ' : caractère étranger « ' + t + ' »'); }
function troisChoix(q, bon, faux, ou) { var l = [bon].concat(faux.map(function (x) { return x[0]; })); dit(faux.length === 2 && l.every(function (x, n) { return x && l.indexOf(x) === n; }), ou + ' : il faut trois réponses différentes'); faux.forEach(function (x) { francais(x[1], ou); }); }
var phrases = 0, tout = {};
G.ESCALES.forEach(function (x, n) {
  dit(!n || x.age > G.ESCALES[n - 1].age, x.id + ' : les escales vont du plus facile au plus difficile'); dit(/<path|<rect/.test(G.lieu(x.id)) && !/undefined|NaN/.test(G.lieu(x.id)), x.id + ' : dessin du lieu'); francais(x.regle, x.id + ', la règle', 150);
  x.lecon.forEach(function (q) { anglais(q[0], x.id + ', leçon'); francais(q[1], x.id + ', leçon'); dit(!viole(q[0]), x.id + ', leçon fautive : ' + q[0]); });
  x.plan.forEach(function (q) { dit(['scenes', 'rangs', 'horloges', 'nombres'].indexOf(q[0]) >= 0 || x[q[0]] && x[q[0]].length > q[1], x.id + ' : pas assez de ' + q[0] + ' pour que rejouer change'); });
  G.LISTES.forEach(function (l) { (x[l] || []).forEach(function (q, k) {
    var ou = x.id + '.' + l + '.' + k; phrases++; anglais(q[0], ou); dit(!tout[q[0]], ou + ' : déjà posée'); tout[q[0]] = 1;
    if (l === 'ordres') { var p = q[0].split(' '); francais(q[1], ou); francais(q[3], ou); dit(p.length >= 4 && p.length <= 9 && p.map(function (m) { return m.replace(/[?.!,]/g, ''); }).indexOf(q[2]) < 0, ou + ' : longueur, ou mot en trop déjà dans la phrase'); dit(/[.?!]$/.test(q[0]) && /^[A-Z]/.test(q[0]) && !viole(q[0]), ou + ' : phrase fautive ' + q[0]); return; }
    if (l === 'ecoutes') { francais(q[1], ou); francais(q[2], ou); troisChoix(q, q[2], q[3], ou); francais(q[4], ou); dit(!viole(q[0]), ou + ' : texte fautif');
      // l'anglais cité dans une explication vient bien du texte (ou en est la traduction, d'un ou deux mots)
      [q[4]].concat(q[3].map(function (z) { return z[1]; })).join(' ').replace(/\[([^\]]{12,})\]/g, function (m, t) { dit(q[0].toLowerCase().indexOf(t.replace(/\.$/, '').toLowerCase()) >= 0, ou + ' : « ' + t + ' » n’est pas dans le texte'); }); return; }
    troisChoix(q, q[1], q[2], ou); francais(q[3], ou, 110);
    if (l === 'trous') { dit(q[0].split('___').length === 2, ou + ' : un seul trou'); dit(!viole(q[0].replace('___', q[1])), ou + ' : la bonne phrase viole une règle : ' + q[0].replace('___', q[1])); q[2].forEach(function (z) { dit(viole(q[0].replace('___', z[0])), ou + ' : rien ne prouve que ceci est faux : ' + q[0].replace('___', z[0])); }); }
    else { anglais(q[1], ou); q[2].concat([[q[0]], [q[1]]]).forEach(function (z) { dit(!viole(z[0]), ou + ' : réponse mal écrite : ' + z[0]); }); }
    if (l === 'questions') { var mot = { chair: 'Where', Because: 'Why', past: 'When', teacher: 'Who', fine: 'How is' }; Object.keys(mot).forEach(function (m) { if (q[0].indexOf(m) >= 0) dit([q[1]].concat(q[2].map(function (z) { return z[0]; })).filter(function (z) { return z.indexOf(mot[m]) === 0; }).join() === q[1], ou + ' : le mot interrogatif « ' + mot[m] + ' »'); }); }
  }); });
});
// les nombres, relus à partir des mots
var MOTSN = { twenty: 20, thirty: 30, forty: 40, fifty: 50, sixty: 60, seventy: 70, eighty: 80, ninety: 90 }; 'one two three four five six seven eight nine ten eleven twelve thirteen fourteen fifteen sixteen seventeen eighteen nineteen'.split(' ').forEach(function (m, k) { MOTSN[m] = k + 1; });
function lis(t) { return t === 'one hundred' ? 100 : t.split('-').reduce(function (s, m) { return s + MOTSN[m]; }, 0); }
for (i = 1; i <= 100; i++) dit(lis(G.enNombre(i)) === i, 'nombre ' + i + ' : ' + G.enNombre(i));
for (i = 1; i <= 20; i++) dit(G.enNombre(i) === M['n' + i].en, 'nombre ' + i + ' : autrement que dans mots.js');
G.NOMBRES.forEach(function (n) { var v = [n].concat(G.voisins(n)); dit(v.length === 3 && v.every(function (x, k) { return v.indexOf(x) === k && x >= 10 && x < 100; }), 'nombre ' + n + ' et ses voisins ' + v); });
// l'heure, relue à partir de la phrase, en minutes
var FRN = 'une deux trois quatre cinq six sept huit neuf dix onze douze'.split(' ');
function minutes(t) { var p = t.split(' '), h = lis(p[p[1] === 'o’clock' ? 0 : 2]) * 60; return ((p[1] === 'o’clock' ? h : p[0] === 'half' ? h + 30 : p[1] === 'past' ? h + 15 : h - 15) + 720) % 720; }
function minutesFr(t) { var h = (FRN.indexOf(t.split(' ')[0]) + 1) * 60; return (h + (/et quart/.test(t) ? 15 : /et demie/.test(t) ? 30 : /moins le quart/.test(t) ? -15 : 0) + 720) % 720; }
for (i = 1; i <= 12; i++) [0, 15, 30, 45].forEach(function (m) {
  var l = [[i, m]].concat(G.horloge(i, m)), vues = {};
  l.forEach(function (q) { var t = (q[0] * 60 + q[1]) % 720; dit(!vues[t], 'horloge ' + i + ':' + m + ' : deux images pareilles'); vues[t] = 1; dit(minutes(G.enHeure(q[0], q[1])) === t && minutesFr(G.frHeure(q[0], q[1])) === t, 'horloge ' + q + ' : ' + G.enHeure(q[0], q[1]) + ', ' + G.frHeure(q[0], q[1])); dit(!/NaN|undefined/.test(G.dessinHorloge(q[0], q[1])), 'horloge ' + q + ' : dessin'); });
});
// les scènes : quatre images différentes, une seule vraie
Object.keys(G.OU).forEach(function (ou) { var l = G.scenes('cat', ou, 'dog'), t = l.map(String); dit(t.every(function (x, k) { return t.indexOf(x) === k; }) && G.PROCHES[ou].every(function (x) { return G.OU[x] && x !== ou; }), 'scène ' + ou); dit(!(ou === 'entre' && G.PROCHES[ou].indexOf('cote') >= 0) && !(ou === 'cote' && G.PROCHES[ou].indexOf('entre') >= 0), 'scène ' + ou + ' : « entre » est aussi « à côté »'); });
Object.keys(G.BETES).forEach(function (b) { dit(M[b].en === G.BETES[b][0] && M[b].fr.split(' ')[1] === G.BETES[b][1].split(' ')[1], 'scène, animal ' + b); });
// les comparaisons, résolues : « A is taller than B » met A avant B
function ordre(t) { var d = {}, noms = [], n = 0; t.replace(/(Tom|Ben|Lily|Anna|Sam) is (\w+) than (Tom|Ben|Lily|Anna|Sam)/g, function (m, a, c, b) { if (c === 'younger') { m = a; a = b; b = m; } (d[a] = d[a] || []).push(b); [a, b].forEach(function (x) { if (noms.indexOf(x) < 0) noms.push(x); }); n++; });
  function sous(x) { return (d[x] || []).reduce(function (s, y) { return s + 1 + sous(y); }, 0); } dit(n === 2 && noms.length === 3, 'comparaison mal lue : ' + t); return noms.sort(function (a, b) { return sous(b) - sous(a); }); }
G.ESCALES[5].ecoutes.forEach(function (q) { if (/than/.test(q[0])) { var o = ordre(q[0]); dit(q[2] === (/petit/.test(q[1]) ? o[2] : o[0]) && q[4].indexOf(o.join(', ')) > 0, 'comparaison : ' + q[1] + ' ' + o); } });
// les petits problèmes, recalculés
function ecoute(e, debut) { return G.ESCALES.filter(function (x) { return x.id === e; })[0].ecoutes.filter(function (q) { return q[0].indexOf(debut) === 0; })[0]; }
[['cafe', 'A cake is two', (1 * 2 + 2 * 1) + ' livres'], ['port', 'There are fifty', String(50 - 20 + 10)], ['port', 'The film starts', 'à ' + Math.floor((150 + 60) / 60) + ' h ' + (150 + 60) % 60], ['port', 'The boat leaves', minutes('quarter past ten') - minutes('ten o’clock') === 15 ? 'dans un quart d’heure' : '?'],
  ['port', 'It is quarter to eight', minutes('quarter to eight') + 30 > minutes('eight o’clock') ? 'non, il sera en retard' : '?'], ['chateau', 'Once upon', ['', 'un', 'deux'][3 - 1]]].forEach(function (q) { var e = ecoute(q[0], q[1]); dit(e && e[2] === q[2], 'problème « ' + q[1] + ' » : ' + (e && e[2]) + ' au lieu de ' + q[2]); });
console.log(phrases + ' questions de grandes escales relues.');
console.log(Object.keys(M).length + ' mots, ' + faits + ' contrôles, ' + (soucis ? soucis + ' écart(s).' : 'tout est en ordre.'));
process.exit(soucis ? 1 : 0);
