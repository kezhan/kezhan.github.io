#!/usr/bin/env node
// node jeu-anglais/verifier.js : contrôle les mots de mots.js, sans navigateur. Code de sortie 1 au moindre écart.
//   1. chaque mot, son article, son pluriel, son sens et sa prononciation sont comparés à la table relue ci-dessous ;
//      la phonétique vient du paquet npm ipa-dict (en_UK), complétée par le Cambridge Dictionary (voir outils-jeux/sources.md) ;
//   2. la règle des prononciations écrites : « ç » si et seulement si le mot a le son /θ/ (langue entre les dents) ;
//   3. deux mots qui ne se prononcent pas pareil ne s'écrivent jamais pareil (mouth et mouse).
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
console.log(Object.keys(M).length + ' mots, ' + faits + ' contrôles, ' + (soucis ? soucis + ' écart(s).' : 'tout est en ordre.'));
process.exit(soucis ? 1 : 0);
