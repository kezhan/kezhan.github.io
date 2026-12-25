#!/usr/bin/env node
// node verifier.js : contrôle les mots, les gares et des milliers de questions tirées au sort, sans navigateur.
//   – chaque nom a son article (der, die, das) et sa majuscule ; les autres mots n'en ont pas ; pluriels et ß relus sur une liste écrite à part ;
//   – une seule bonne réponse par question (et jamais deux réponses qui pourraient convenir) ;
//   – aucun mot demandé ou proposé en allemand avant d'avoir été présenté ;
//   – chaque erreur possible a une aide ; français et allemand ne se mélangent pas ; chaque mot a son dessin et sa prononciation.
// Code de sortie 1 au moindre échec.
'use strict';
var A = require('./donnees.js'); globalThis.Allemand = A; var D = require('./dessins.js'), M = A.MOTS;
var echecs = {}, faits = 0, nbEchecs = 0;
function ok(v, quoi) { faits++; if (!v) { nbEchecs++; if (!echecs[quoi]) { echecs[quoi] = 1; if (Object.keys(echecs).length < 50) console.log('  ✗ ' + quoi); } } return v; }

/* ───── 1. les noms : genre et pluriel, recopiés du dictionnaire indépendamment de donnees.js ───── */
var NOMS = ('der Fuchs/Füchse, der Hase/Hasen, der Igel/Igel, der Bär/Bären, die Eule/Eulen, der Frosch/Frösche, die Maus/Mäuse, das Eichhörnchen/Eichhörnchen, das Reh/Rehe, die Biene/Bienen, ' +
  'der Hund/Hunde, die Katze/Katzen, die Kuh/Kühe, das Pferd/Pferde, das Schwein/Schweine, das Schaf/Schafe, die Ente/Enten, das Huhn/Hühner, ' +
  'der Apfel/Äpfel, die Banane/Bananen, die Birne/Birnen, die Kirsche/Kirschen, die Erdbeere/Erdbeeren, die Zitrone/Zitronen, die Orange/Orangen, die Pflaume/Pflaumen, ' +
  'die Nase/Nasen, der Mund/Münder, das Auge/Augen, das Ohr/Ohren, die Hand/Hände, der Fuß/Füße, der Kopf/Köpfe, der Bauch/Bäuche, ' +
  'der Zug/Züge, das Boot/Boote, der Kuchen/Kuchen, das Geschenk/Geschenke, die Sonne/Sonnen, der Fisch/Fische, ' +
  'die Mutter/Mütter, der Vater/Väter, die Schwester/Schwestern, der Bruder/Brüder, die Oma/Omas, der Opa/Opas, das Baby/Babys, ' +
  'das Eis/, das Feuer/Feuer, die Milch/, das Buch/Bücher, die Tür/Türen, der Löwe/Löwen, der Käse/Käse, ' +
  'der Montag/Montage, der Dienstag/Dienstage, der Mittwoch/Mittwoche, der Donnerstag/Donnerstage, der Freitag/Freitage, der Samstag/Samstage, der Sonntag/Sonntage, ' +
  'der Schuh/Schuhe, der Regen/, der Schirm/Schirme, der Saft/Säfte, der Schnee/, der Mann/Männer, das Haus/Häuser, der Baum/Bäume, der Ball/Bälle, der Zahn/Zähne, die Bürste/Bürsten, die Tasche/Taschen, ' +
  'der Handschuh/Handschuhe, der Regenschirm/Regenschirme, der Apfelsaft/Apfelsäfte, der Schneemann/Schneemänner, die Haustür/Haustüren, der Eisbär/Eisbären, das Baumhaus/Baumhäuser, der Fußball/Fußbälle, die Zahnbürste/Zahnbürsten, die Handtasche/Handtaschen').split(', ');
var lex = {}; NOMS.forEach(function (x) { var m = /^(der|die|das) ([^/]+)\/(.*)$/.exec(x); lex[m[2]] = { art: m[1], pl: m[3] }; });
Object.keys(M).forEach(function (id) {
  var m = M[id]; ok(m.fr && m.pr, id + ' : français ou prononciation manquant'); ok(!/[{}]/.test(m.de + m.fr), id + ' : accolade égarée');
  if (m.nom) {
    ok(/^(der|die|das)$/.test(m.art), id + ' : article manquant'); ok(/^[A-ZÄÖÜ][a-zäöüß]+$/.test(m.de), id + ' : « ' + m.de + ' » doit prendre une seule majuscule'); ok(!m.pl || /^[A-ZÄÖÜ]/.test(m.pl), id + ' : pluriel sans majuscule'); ok(/^(le |la |l’)/.test(m.fr) || m.th === 'jours', id + ' : article français manquant');
    ok(lex[m.de], id + ' : « ' + m.de + ' » absent de la liste relue'); if (lex[m.de]) { ok(lex[m.de].art === m.art, m.de + ' : ' + lex[m.de].art + ', pas ' + m.art); ok(lex[m.de].pl === m.pl, m.de + ' : pluriel « ' + lex[m.de].pl + ' », pas « ' + m.pl + ' »'); }
    if (m.th !== 'jours') ok(D.dessin(id).length > 60, id + ' : pas de dessin');
  } else if (m.phrase) {
    ok(/^[A-ZÄÖÜ]/.test(m.de) && /[.!?]$/.test(m.de), id + ' : majuscule au début et ponctuation à la fin'); ok(!/ [!?]/.test(m.de), id + ' : pas d’espace avant ! ou ? en allemand');
    // au milieu d'une phrase, une majuscule = un nom ou un nom propre, et tout nom connu a sa majuscule
    m.de.replace(/[.,!?]/g, '').split(' ').slice(1).forEach(function (w) { var maj = /^[A-ZÄÖÜ]/.test(w), propre = /^(Alex|Frankreich|Paris)$/.test(w), autre = /^(Tag|Nacht|Jahre|Euro|Wald|Wetter)$/.test(w); ok(maj === !!(lex[w] || propre || autre), id + ' : majuscule de « ' + w + ' »'); });
  } else ok(m.de === m.de.toLowerCase(), id + ' : pas de majuscule attendue');
  if (m.couleur) ok(/^#/.test(m.hex), id + ' : teinte manquante'); if (m.th === 'salut' || m.th === 'meteo') ok(D.dessin(id).length > 60, id + ' : pas de dessin');
});
NOMS.forEach(function (x) { var w = x.replace(/^\S+ /, '').split('/')[0]; ok(Object.keys(M).some(function (k) { return M[k].de === w; }), w + ' : dans la liste relue mais pas dans le jeu'); });
// ß : seulement après une voyelle longue ou une diphtongue, et ces mots-là en ont besoin
var ESZETT = ['weiß', 'Fuß', 'Füße', 'Fußball', 'Fußbälle', 'dreißig', 'heißt', 'heiße'], tous = JSON.stringify([Object.keys(M).map(function (k) { return [M[k].de, M[k].pl || '']; }), Object.keys(A.CARTES).map(function (k) { return A.CARTES[k].texte || ''; })]).match(/[A-Za-zÄÖÜäöüß]+/g);
tous.forEach(function (w) { if (/ß/.test(w)) ok(ESZETT.indexOf(w) >= 0 || /dreißig$/.test(w), w + ' : ß inattendu'); ok(!/^(weiss|Fuss|Fussball|dreissig|heisst|heisse|Tschüß)$/.test(w), w + ' : mauvais ß'); });
Object.keys(A.COMPOSE).forEach(function (k) { var s = A.COMPOSE[k]; ok(M[s[0]].de + M[s[1]].de.toLowerCase() === M[k].de, k + ' : les morceaux ne font pas le mot'); ok(M[s[1]].art === M[k].art, k + ' : le dernier morceau donne l’article'); ok(!M[k].pl || M[k].pl === M[s[0]].de + M[s[1]].pl.toLowerCase(), k + ' : pluriel'); });

// le sens et la prononciation écrite de chaque mot, relus avec le Duden, le DWDS et le Wiktionnaire allemand (voir outils-jeux/sources.md)
var RELU = {}; ('hallo=Salut !=HA-lo|gutentag=Bonjour !=GOU-tenn TÂK|danke=Merci !=DANN-ke|tschuess=Au revoir !=TCHUSS|bitte=S’il te plaît !=BIT-te|gutenacht=Bonne nuit !=GOU-te NAKHT|ja=Oui !=YÂ|' +
  'nein=Non !=NAÏNN|fuchs=le renard=FOUKS|hase=le lièvre=HÂ-ze|igel=le hérisson=I-guel|baer=l’ours=BÈR|eule=la chouette=OÏ-le|frosch=la grenouille=FROCH|maus=la souris=MAOUSS|' +
  'eichhoernchen=l’écureuil=AÏÇH-heurn-çhenn|reh=le chevreuil=RÉ|biene=l’abeille=BI-ne|hund=le chien=HOUNNT|katze=le chat=KAT-se|kuh=la vache=KOU|pferd=le cheval=PFÉRT|schwein=le cochon=CHVAÏNN|' +
  'schaf=le mouton=CHÂF|ente=le canard=ÈNN-te|huhn=la poule=HOUNN|apfel=la pomme=AP-fel|banane=la banane=ba-NÂ-ne|birne=la poire=BIR-ne|kirsche=la cerise=KIR-che|erdbeere=la fraise=ÉRT-bé-re|' +
  'zitrone=le citron=tsi-TRÔ-ne|orange=l’orange=o-RAN-je|pflaume=la prune=PFLAOU-me|nase=le nez=NÂ-ze|mund=la bouche=MOUNNT|auge=l’œil=AOU-gue|ohr=l’oreille=ÔR|hand=la main=HANNT|' +
  'fuss=le pied=FOUSS|kopf=la tête=KOPF|bauch=le ventre=BAOUKH|rot=rouge=RÔT|blau=bleu=BLAOU|gelb=jaune=GUÈLP|gruen=vert=GRUNN|weiss=blanc=VAÏSS|schwarz=noir=CHVARTS|braun=marron=BRAOUNN|' +
  'rosa=rose=RÔ-za|zug=le train=TSOUK|boot=le bateau=BÔT|kuchen=le gâteau=KOU-khenn|geschenk=le cadeau=gue-CHÈNNK|sonne=le soleil=ZO-ne|fisch=le poisson=FICH|mutter=la mère=MOU-ta|' +
  'vater=le père=FÂ-ta|schwester=la sœur=CHVÈSS-ta|bruder=le frère=BROU-da|oma=la mamie=Ô-ma|opa=le papi=Ô-pa|baby=le bébé=BÉ-bi|eis=la glace=AÏSS|feuer=le feu=FOÏ-a|milch=le lait=MILÇH|' +
  'buch=le livre=BOUKH|tuer=la porte=TUR|loewe=le lion=LEU-ve|kaese=le fromage=KÈ-ze|montag=lundi=MÔNN-tâk|dienstag=mardi=DINNS-tâk|mittwoch=mercredi=MIT-vokh|donnerstag=jeudi=DO-nass-tâk|' +
  'freitag=vendredi=FRAÏ-tâk|samstag=samedi=ZAMSS-tâk|sonntag=dimanche=ZONN-tâk|heute=aujourd’hui=HOÏ-te|morgen=demain=MOR-guenn|sonnescheint=Le soleil brille.=di ZO-ne CHAÏNNT|' +
  'regnet=Il pleut.=èss RÉG-net|schneit=Il neige.=èss CHNAÏT|windig=Il y a du vent.=èss ist VINN-diçh|kalt=Il fait froid.=èss ist KALT|warm=Il fait chaud.=èss ist VARM|' +
  'bewoelkt=Le ciel est nuageux.=èss ist be-VEULKT|wieheisst=Comment t’appelles-tu ?=vi HAÏSST dou|ichheisse=Je m’appelle Alex.=içh HAÏ-sse A-lèks|wiealt=Quel âge as-tu ?=vi ALT bist dou|' +
  'ichbin=J’ai sept ans.=içh binn ZI-benn YÂ-re alt|woher=D’où viens-tu ?=vo-HÉR KOMMST dou|ichkomme=Je viens de France.=içh KO-me aouss FRANNK-raïçh|wiegehts=Comment vas-tu ?=vi GUÉT èss dir|' +
  'gutdanke=Bien, merci !=GOUT, DANN-ke|wasmoechtest=Que voudrais-tu ?=vass MEUÇH-test dou|moechteapfel=Je voudrais une pomme, s’il vous plaît.=içh MEUÇH-te AÏ-nenn AP-fel, BIT-te|' +
  'moechtebirne=Je voudrais une poire, s’il vous plaît.=içh MEUÇH-te AÏ-ne BIR-ne, BIT-te|waskostet=Combien ça coûte ?=vass KOSS-tet dass|' +
  'kostetzwei=Ça coûte deux euros.=dass KOSS-tet tsvaï OÏ-ro|hierbitte=Tenez, voilà !=HIR, BIT-te|wer=qui=VÉR|was=quoi=VASS|wo=où=VÔ|wie=comment=VI|wann=quand=VANN|' +
  'weristdas=Qui est-ce ?=vér ist DASS|dasistoma=C’est ma mamie.=dass ist MAÏ-ne Ô-ma|wasistdas=Qu’est-ce que c’est ?=vass ist DASS|dasistfuchs=C’est un renard.=dass ist aïnn FOUKS|' +
  'woistzug=Où est le train ?=vô ist dér TSOUK|zugwald=Le train est dans la forêt.=dér TSOUK ist imm VALT|wannzug=Quand arrive le train ?=vann KOMMT dér TSOUK|ammontag=Lundi.=amm MÔNN-tâk|' +
  'wowohnst=Où habites-tu ?=vô VÔNNST dou|ichwohne=J’habite à Paris.=içh VÔ-ne inn pa-RISS|wiewetter=Quel temps fait-il ?=vi ist dass VÈ-ta|schuh=la chaussure=CHOU|regen=la pluie=RÉ-guenn|' +
  'schirm=le parasol, le parapluie=CHIRM|saft=le jus=ZAFT|schnee=la neige=CHNÉ|mann=l’homme=MANN|haus=la maison=HAOUSS|baum=l’arbre=BAOUM|ball=le ballon=BAL|zahn=la dent=TSÂNN|' +
  'buerste=la brosse=BURSS-te|tasche=le sac=TA-che|handschuh=le gant=HANNT-chou|regenschirm=le parapluie=RÉ-guenn-chirm|apfelsaft=le jus de pomme=AP-fel-zaft|' +
  'schneemann=le bonhomme de neige=CHNÉ-mann|haustuer=la porte de la maison=HAOUSS-tur|eisbaer=l’ours polaire=AÏSS-bèr|baumhaus=la cabane dans l’arbre=BAOUM-haouss|' +
  'fussball=le ballon de foot=FOUSS-bal|zahnbuerste=la brosse à dents=TSÂNN-burss-te|handtasche=le sac à main=HANNT-ta-che|n1=un=AÏNSS|n2=deux=TSVAÏ|n3=trois=DRAÏ|n4=quatre=FIR|n5=cinq=FUNNF|' +
  'n6=six=ZÈKS|n7=sept=ZI-benn|n8=huit=AKHT|n9=neuf=NOÏNN|n10=dix=TSÉNN|n11=onze=ÈLF|n12=douze=TSVEULF|n13=treize=DRAÏ-tsénn|n14=quatorze=FIR-tsénn|n15=quinze=FUNNF-tsénn|n16=seize=ZÈÇH-tsénn|' +
  'n17=dix-sept=ZIP-tsénn|n18=dix-huit=AKHT-tsénn|n19=dix-neuf=NOÏNN-tsénn|n20=vingt=TSVANN-tsiçh|n30=trente=DRAÏ-ssiçh|n40=quarante=FIR-tsiçh|n50=cinquante=FUNNF-tsiçh|n60=soixante=ZÈÇH-tsiçh|' +
  'n70=soixante-dix=ZIP-tsiçh|n80=quatre-vingts=AKHT-tsiçh|n90=quatre-vingt-dix=NOÏNN-tsiçh|n100=cent=HOUNN-dat|ein=un, devant un autre mot=AÏNN|und=et=OUNNT').split('|').forEach(function (x) { x = x.split('='); RELU[x[0]] = x; });
Object.keys(M).forEach(function (id) {
  var m = M[id], x = RELU[id]; if (!ok(x, id + ' : sens et prononciation pas encore relus')) return;
  ok(m.fr === x[1], id + ' : « ' + m.de + ' » traduit « ' + m.fr + ' », sens relu « ' + x[1] + ' »'); ok(m.pr === x[2], id + ' : « ' + m.de + ' » écrit « ' + m.pr + ' », prononciation relue « ' + x[2] + ' »');
  // les règles de lecture : ce que chaque suite de lettres doit donner dans la prononciation
  var l = m.de.toLowerCase(), pr = m.pr.toLowerCase().replace(/-/g, ''); if (m.phrase) return;
  [[/w/, /v/], [/ei/, /aï/], [/eu|äu/, /oï/], [/sch/, /ch/], [/z/, /ts/], [/[aou]ch(?!s)/, /kh/], [/([ielrnö]|ei|eu)ch(?!s)/, /çh/], [/ü/, /u/], [/ö/, /eu/], [/^s[aeiouäöü]/, /^z/], [/au/, /aou/], [/v/, /f/], [/[^i]er$/, /(a|ér)$/]].forEach(function (r) {
    if (r[0].test(l)) ok(r[1].test(pr), id + ' : « ' + m.de + ' », « ' + m.pr + ' » ne suit pas la règle ' + r[0] + ' → ' + r[1]);
  });
});

/* ───── 2. les nombres ───── */
var EX = { 1: 'eins', 6: 'sechs', 7: 'sieben', 11: 'elf', 12: 'zwölf', 13: 'dreizehn', 16: 'sechzehn', 17: 'siebzehn', 20: 'zwanzig', 21: 'einundzwanzig', 30: 'dreißig', 31: 'einunddreißig', 35: 'fünfunddreißig', 46: 'sechsundvierzig', 60: 'sechzig', 66: 'sechsundsechzig', 70: 'siebzig', 77: 'siebenundsiebzig', 82: 'zweiundachtzig', 99: 'neunundneunzig', 100: 'hundert' };
Object.keys(EX).forEach(function (n) { ok(A.nombre(+n) === EX[n], n + ' : ' + A.nombre(+n) + ' au lieu de ' + EX[n]); });
var deja = {}, n; for (n = 1; n <= 100; n++) { var w = A.nombre(n); ok(!deja[w], n + ' : nom en double'); deja[w] = 1; if (n > 20 && n < 100 && n % 10) ok(w === (n % 10 === 1 ? 'ein' : A.nombre(n % 10)) + 'und' + A.nombre(n - n % 10), n + ' : unité, und, dizaine'); ok(!/undefined/.test(w + A.nombrePr(n)), n + ' : undefined'); }

/* ───── 3. les textes ───── */
function sain(t, ou) {      // accolades équilibrées, rien d'indéfini, et aucun mot allemand hors des accolades dans un texte lu par la voix française
  ok(typeof t === 'string' && t.length > 3, ou + ' : texte vide'); t = String(t); ok(!/undefined|NaN|null|\[object/.test(t), ou + ' : « ' + t + ' »'); ok(!/\{[^}]*\{|\}[^{]*\}/.test(t) && (t.match(/\{/g) || []).length === (t.match(/\}/g) || []).length, ou + ' : accolades dans « ' + t + ' »');
  var fr = t.replace(/\{[^}]*\}/g, ' '); ok(!/\b(der|die|das|und|ist|ich|Sie|wir|nicht|bitte|danke|ein|eine|einen|mein|meine|auf|dem|mit)\b/.test(fr) || /un E|die,/.test(fr), ou + ' : allemand lu par la voix française « ' + t + ' »');
  Object.keys(lex).forEach(function (w) { if (w.length > 4 && w !== 'Orange' && w !== 'Banane') ok(!new RegExp('(^|[^A-Za-zÀ-ÿ])' + w + '([^A-Za-zÀ-ÿ]|$)').test(fr), ou + ' : « ' + w + ' » hors accolades'); });
}
Object.keys(A.CARTES).forEach(function (k) { var c = A.CARTES[k]; if (c.texte) sain(c.texte, 'carte ' + k); ok(c.montre && c.montre.length, k + ' ne présente rien'); c.montre.forEach(function (x) { ok(M[x] || A.CARTES[x], k + ' : mot inconnu ' + x); }); if (c.liste) c.liste.forEach(function (x) { ok(M[x], k + ' : ' + x); }); });
Object.keys(A.SONS).forEach(function (k) { var s = A.SONS[k]; s.trous.forEach(function (t) { ok(M[t[0]].de.substr(t[1], s.gr.length).toLowerCase() === s.gr, k + ' : pas de « ' + s.gr + ' » à cette place dans ' + M[t[0]].de); }); });

/* ───── 4. les questions ───── */
// deux images ou deux répliques qui pourraient convenir l'une pour l'autre (liste écrite à part de celle du jeu)
var PROCHES = 'hallo gutentag, danke bitte, ja danke, ja bitte, ja hallo, ja gutentag, nein tschuess, kalt schneit, warm sonnescheint, bewoelkt regnet, bewoelkt schneit, bewoelkt windig, oma mutter, regen regenschirm, schirm regenschirm'.split(', ');
function proches(a, b) { return PROCHES.indexOf(a + ' ' + b) >= 0 || PROCHES.indexOf(b + ' ' + a) >= 0; }
var parReplique = {}, phrases = {}; A.REPLIQUES.forEach(function (r) { parReplique[r.q] = r; });
function phraseUnique(q) {     // la phrase doit être la seule suite de wagons correcte : majuscule au début, ponctuation à la fin, verbe en deuxième place, article collé à son nom
  var VERBE = /^(heißt|heiße|bist|bin|kommst|komme|geht|möchtest|möchte|kostet|ist|wohnst|wohne|scheint|kommt)[.?]?$/, ART = /^(der|die|das|ein|eine|einen|meine|im|in|aus|sieben|zwei)$/i, bons = {};
  function nu(x) { return x.replace(/[.,?!]/g, ''); }
  (function perm(l, r) {
    if (r.length) { r.forEach(function (x, i) { perm(l.concat(x), r.slice(0, i).concat(r.slice(i + 1))); }); return; }
    var i, blocs = []; if (l[0] !== q.suite[0] || !/[.?!]$/.test(l[l.length - 1]) || l.slice(0, -1).some(function (x) { return /[.?!]$/.test(x); })) return;
    for (i = 0; i < l.length; i++) { if (blocs.length && (ART.test(nu(l[i - 1])) && !VERBE.test(l[i]) && !(l[i - 1] === 'Das' && q.suite[1] === 'ist') || nu(l[i]) === 'alt')) blocs[blocs.length - 1] += ' ' + l[i]; else blocs.push(l[i]); }
    if (!blocs[1] || !VERBE.test(blocs[1])) return;
    for (i = 0; i < l.length; i++) { if (/^(Der|Die|zwei|ein|eine|einen|meine|im|in|aus)$/.test(l[i]) && !/^[A-ZÄÖÜ]/.test(l[i + 1] || '')) return; if (nu(l[i]) === 'alt' && !/^(Wie|Jahre)$/.test(l[i - 1])) return; if (l[i] === 'Jahre' && !/^sieben$/.test(l[i - 1])) return; if (l[i] === 'einen' && VERBE.test(l[i - 1]) === false) return; }
    bons[l.join(' ')] = 1;
  })([], q.suite);
  return Object.keys(bons);
}
function controle(q, vus, ou) {
  function vu(id) { return vus.indexOf(id) >= 0; } sain(q.consigne, ou); if (q.apres) sain(q.apres, ou + ' (après)');
  q.mots.forEach(function (id) { ok(vu(id), ou + ' : « ' + id + ' » demandé sans avoir été présenté'); });
  if (q.bulle) { ok(q.bulle.de && q.bulle.pr, ou + ' : bulle sans prononciation'); ok(!/undefined/.test(q.bulle.de + q.bulle.pr), ou + ' : bulle « ' + q.bulle.de + ' / ' + q.bulle.pr + ' »'); }
  if (q.opts) {
    var ids = q.opts.map(function (o) { return String(o.id); }), affiche = q.opts.map(function (o) { return o.nb != null ? String(o.nb) : o.de || o.fr || o.id; });
    ok(q.opts.length >= 2 && q.opts.length <= 4, ou + ' : ' + q.opts.length + ' choix'); ok(ids.filter(function (x) { return x === String(q.bonne); }).length === 1, ou + ' : la bonne réponse doit être là une fois'); ok(new Set(ids).size === ids.length && new Set(affiche).size === affiche.length, ou + ' : deux choix pareils (' + affiche.join(', ') + ')');
    q.opts.forEach(function (o) {
      if (M[o.id]) ok(vu(o.id), ou + ' : « ' + o.id + ' » proposé avant d’être présenté'); if (q.type === 'sontrou') ok(vu('s_' + o.id), ou + ' : son ' + o.id); if (String(o.id) === String(q.bonne)) return;
      ok(!proches(o.id, q.bonne), ou + ' : « ' + o.id + ' » pourrait aussi convenir pour ' + q.bonne); if (M[o.id] && M[q.bonne]) ok(M[o.id].de !== M[q.bonne].de && M[o.id].fr !== M[q.bonne].fr, ou + ' : deux fois le même sens'); sain(A.aide(q, o.id), ou + ' (aide pour ' + o.id + ')');
    });
  }
  switch (q.type) {
    case 'tunnel': ok(q.montre.indexOf(q.bonne) >= 0 && q.opts.filter(function (o) { return q.montre.indexOf(o.id) >= 0; }).length === 1, ou + ' : un seul choix était dans le train'); q.montre.forEach(function (x) { ok(vu(x), ou + ' : ' + x); }); break;
    case 'reponse': var r = parReplique[q.question]; ok(r.r === q.bonne, ou + ' : réplique'); q.opts.forEach(function (o) { ok(r.sauf.indexOf(o.id) < 0, ou + ' : ' + o.id + ' répond aussi à ' + q.question); }); break;
    case 'question': q.opts.forEach(function (o) { if (o.id === q.bonne) return; var x = parReplique[o.id]; ok(x.sauf.indexOf(parReplique[q.bonne].r) < 0, ou + ' : ' + o.id + ' va aussi avec la réponse'); }); break;
    case 'interro': ok(q.opts.map(function (o) { return o.id; }).filter(function (x) { return x === 'wer' || x === 'was'; }).length < 2, ou + ' : wer et was ensemble'); ok(M[q.qid].de.toLowerCase().indexOf(M[q.bonne].de + ' ') === 0, ou + ' : le mot ne va pas dans la question'); break;
    case 'nblire': case 'nbecoute': case 'prix': ok(q.bulle.de.replace(/^Das kostet | Euro\.$/g, '') === A.nombre(q.bonne), ou + ' : nombre'); break;
    case 'pluriel': var f = q.opts.filter(function (o) { return o.id === q.bonne; })[0]; ok(f.de === A.nombre(q.compte[0]) + ' ' + lex[M[q.compte[1]].de].pl, ou + ' : ' + f.de); break;
    case 'demain': var j = A.THEMES.jours, h = j.filter(function (x) { return q.bulle.de.indexOf('Heute ist ' + M[x].de) === 0; })[0]; ok(j[(j.indexOf(h) + 1) % 7] === q.bonne, ou + ' : demain'); break;
    case 'sontrou': ok(q.debut + (q.debut || q.bonne === 'ss' ? A.SONS[q.bonne].gr : A.maj(A.SONS[q.bonne].gr)) + q.fin === M[q.mot].de, ou + ' : mot à trou ' + q.debut + '_' + q.fin); break;
    case 'compter': ok(q.total > q.n && q.total <= 12, ou + ' : réserve'); ok(vu(q.objet) || q.objet === 'apfel', ou + ' : ' + q.objet); sain(A.aide(q, q.n + 1), ou); sain(A.aide(q, 1), ou); break;
    case 'pantin': ok(new Set(q.ordre).size === q.ordre.length && q.ordre.length >= 3 && q.ordre.every(function (x) { return q.pieces.indexOf(x) >= 0 && D.PLACES[x]; }), ou + ' : pièces'); q.ordre.forEach(function (x, i) { q.pieces.forEach(function (y) { if (y !== x) sain(A.aide(q, y, x), ou); }); }); break;
    case 'panier': var lu = q.bulle.de, L = Object.keys(q.commande); ok(L.length === 2, ou + ' : deux fruits'); L.forEach(function (x) { var k = q.commande[x], a = lex[M[x].de].art; ok(lu.indexOf(k === 1 ? (a === 'der' ? 'einen ' : a === 'die' ? 'eine ' : 'ein ') + M[x].de : A.nombre(k) + ' ' + lex[M[x].de].pl) > 0, ou + ' : « ' + lu + ' »'); ok(q.rayon.indexOf(x) >= 0, ou); }); q.rayon.forEach(function (x) { ok(vu(x), ou + ' : ' + x); }); var z = {}; z[q.rayon[0]] = 9; sain(A.aide(q, z), ou); break;
    case 'trier': case 'mein': ok(q.objets.length >= 3, ou); q.objets.forEach(function (o) { ok(q.bacs.filter(function (b) { return b === o.bac; }).length === 1, ou); ok(q.type === 'trier' ? o.bac === lex[M[o.id].de].art : o.bac === (lex[M[o.id].de].art === 'die' ? 'meine' : 'mein'), ou + ' : wagon de ' + o.id); sain(A.aide(q, o.id), ou); }); break;
    case 'etiquettes': ok(q.objets.slice().sort().join() === q.cibles.slice().sort().join() && new Set(q.objets).size === q.objets.length, ou); q.objets.forEach(function (a) { q.objets.forEach(function (b) { if (a !== b) ok(!proches(a, b), ou + ' : ' + a + ' et ' + b + ' se confondent'); }); sain(A.aide(q, a), ou); }); break;
    case 'majuscule': q.tokens.forEach(function (t, i) { var nu = t.replace(/[.?]/, ''), estNom = !!lex[nu.charAt(0).toUpperCase() + nu.slice(1)]; ok((i === q.bonne) === (estNom && /^[a-zäöü]/.test(nu)), ou + ' : un seul nom sans majuscule (« ' + q.tokens.join(' ') + ' »)'); if (i !== q.bonne) sain(A.aide(q, i), ou); }); ok(/^[A-ZÄÖÜ]/.test(q.tokens[0]), ou + ' : début de phrase'); break;
    case 'dialogue': q.lignes.forEach(function (x, i) { if (x.qui !== 'e') return; ok(x.opts.length === 3 && x.opts.filter(function (o) { return o.id === x.id; }).length === 1 && new Set(x.opts.map(function (o) { return o.id; })).size === 3, ou + ' : choix du dialogue'); var h = q.lignes[i - 1], r2 = h && parReplique[h.id]; x.opts.forEach(function (o) { ok(vu(o.id), ou + ' : ' + o.id); if (o.id !== x.id) { sain(A.aide(q, o.id), ou); if (r2 && r2.r === x.id) ok(r2.sauf.indexOf(o.id) < 0, ou + ' : ' + o.id + ' répond aussi à ' + h.id); } }); }); break;
  }
  if (q.suite) {
    var t = q.tuiles.slice(); q.suite.forEach(function (x) { var i = t.indexOf(x); ok(i >= 0, ou + ' : wagon manquant ' + x); t.splice(i, 1); }); ok(q.tuiles.slice(0, q.suite.length).join() !== q.suite.join() || q.tuiles.length > q.suite.length, ou + ' : déjà dans l’ordre'); q.suite.forEach(function (x, i) { q.tuiles.forEach(function (y) { if (y !== x) sain(A.aide(q, y, q.type === 'ordre' ? x : i), ou + ' (aide)'); }); });
    if (q.type === 'phrase') { var ex1 = A.aide(q, q.suite[2], 1); if (/verbe/.test(ex1)) ok(/^(heißt|heiße|bist|bin|kommst|komme|geht|möchtest|möchte|kostet|ist|wohnst|wohne|kommt)$/.test(q.suite[1]), ou + ' : « ' + q.suite[1] + ' » n’est pas un verbe'); ok(q.suite.join(' ') === M[q.phrase].de, ou); var pu = phrases[q.phrase] || (phrases[q.phrase] = phraseUnique(q)); ok(pu.length === 1 && pu[0] === q.suite.join(' '), 'phrase « ' + q.suite.join(' ') + ' » : ordres trouvés ' + pu.join(' / ')); } if (q.type === 'nbassembler') { ok(q.suite.join('') === A.nombre(q.n), ou); ok(t.every(function (x) { return q.suite.indexOf(x) < 0; }), ou + ' : wagon en trop identique'); }
    if (q.type === 'composer') { ok(M[q.suite[0]].de + M[q.suite[1]].de.toLowerCase() === M[q.compose].de, ou); t.forEach(function (x) { ok(vu(x), ou + ' : ' + x); }); } if (q.type === 'semaine') { var d = A.THEMES.jours.indexOf(q.suite[0]); q.suite.forEach(function (x, i) { ok(A.THEMES.jours[d + i] === x, ou + ' : ordre des jours'); }); } if (q.type === 'ordre') q.suite.forEach(function (x, i) { ok(!i || M[x].n === M[q.suite[i - 1]].n + 1, ou + ' : suite'); });
  }
}
// un hasard qu'on peut rejouer
var graine = 7; A.J.rand = function () { graine = (graine * 1103515245 + 12345) & 0x7fffffff; return graine / 0x7fffffff; };
var TOURS = 160, compte = {}, vusType = {};
[4, 7].forEach(function (age) {
  ok(A.GARES[age].length >= 8, age + ' ans : au moins huit gares');
  for (var tour = 0; tour < TOURS; tour++) {
    var vus = [], mem = {}; A.GARES[age].forEach(function (g, i) {
      var L = A.lots(age, i), avant = null; ok(L.length === 2 && L[0].length && L[1].length, g.id + ' : deux découvertes');
      L.forEach(function (cartes, p) {
        var lot = A.montres(cartes); lot.forEach(function (x) { if (vus.indexOf(x) < 0) vus.push(x); });
        var n = A.QUESTIONS[age][p], c = { age: age, lot: lot.slice(), avant: avant, vus: vus.slice(), poids: function (x) { return mem[x] || (mem[x] = tour % 2 ? 1 + Math.floor(A.J.rand() * 12) : 1); } }, Q = A.fabrique(g, p, n, c);
        ok(Q.length === n, age + ' ans, ' + g.id + ' ' + p + ' : ' + Q.length + ' questions au lieu de ' + n); ok(new Set(Q.map(function (q) { return q.type; })).size >= Math.min(2, new Set(g.jeux[p]).size), age + ' ' + g.id + ' : activités variées');
        Q.forEach(function (q) { compte[q.type] = (compte[q.type] || 0) + 1; vusType[age + q.type] = 1; controle(q, vus, age + ' ans, ' + g.id + ', ' + q.type); }); avant = lot;
      });
    });
  }
  // chaque activité annoncée sort vraiment
  A.GARES[age].forEach(function (g) { g.jeux[0].concat(g.jeux[1]).forEach(function (t) { ok(A.TYPES[t], g.id + ' : activité inconnue ' + t); ok(vusType[age + t], age + ' ans : ' + t + ' ne sort jamais'); }); });
});
/* ───── 5. les petites et les grandes gares (petits.js, grands.js) ───── */
require('./petits.js'); require('./grands.js'); var GR = A.GRANDS;
ok(A.ECHELLE.length === 36 && A.ECHELLE.every(function (x, i) { return !i || x > A.ECHELLE[i - 1]; }), 'échelle : 36 niveaux qui montent'); ok(A.ECHELLE[27] === 8.8 && A.ECHELLE[9] === 4 && A.ECHELLE[0] === 3, 'échelle : débuts des séries');
A.SERIES.forEach(function (s) { ok(A.GARES[s].length === 9, s + ' : neuf gares'); A.GARES[s].forEach(function (g, i) { ok(g.id === A.GARES[7][i].id, s + ' : ordre des gares'); }); });
for (var t3 = 0; t3 < TOURS; t3++) { var vus3 = []; A.GARES[3].forEach(function (g, i) { var avant = null; A.lots(3, i).forEach(function (cartes, p) {      // deux images, jamais plus, et rien d'inconnu
  var lot = A.montres(cartes); lot.forEach(function (x) { if (vus3.indexOf(x) < 0) vus3.push(x); });
  // d'abord comme un joueur qui a tout suivi, puis comme un enfant qui ouvre cette gare en premier
  [vus3.slice(), A.montres([].concat.apply([], A.lots(3, i).slice(0, p + 1)))].forEach(function (vus) { var Q = A.fabrique(g, p, 2, { age: 3, lot: lot.slice(), avant: avant, vus: vus, poids: function () { return 1; } }); ok(Q.length === 2, '3, ' + g.id + ' ' + p + ' : ' + Q.length + ' questions'); Q.forEach(function (q) { ok(!q.opts || q.opts.length === 2, '3, ' + g.id + ', ' + q.type + ' : ' + (q.opts || []).length + ' choix'); controle(q, vus, '3, ' + g.id + ', ' + q.type); }); }); avant = lot; }); }); }
// les gares de 4 et 7 ouvertes en avance par un joueur : assez de questions même sans rien avoir vu avant
[4, 7].forEach(function (age) { for (var t = 0; t < 40; t++) A.GARES[age].forEach(function (g, i) { var vus = [], avant = null; A.appoint(age, i, []).forEach(function (cartes, p) { var lot = A.montres(cartes); lot.forEach(function (x) { if (vus.indexOf(x) < 0) vus.push(x); }); var Q = A.fabrique(g, p, A.QUESTIONS[age][p], { age: age, lot: lot.slice(), avant: avant, vus: vus.slice(), poids: function () { return 1; } }); ok(Q.length === A.QUESTIONS[age][p], 'en avance, ' + age + ' ' + g.id + ' ' + p + ' : ' + Q.length + ' questions'); Q.forEach(function (q) { controle(q, vus, 'en avance, ' + age + ' ' + g.id + ', ' + q.type); }); avant = lot; }); }); });

// conjugaisons recopiées à part : ich, du, er, wir, ihr, sie
var CONJ = {}; ('spielen=spiele spielst spielt spielen spielt spielen|lernen=lerne lernst lernt lernen lernt lernen|kaufen=kaufe kaufst kauft kaufen kauft kaufen|trinken=trinke trinkst trinkt trinken trinkt trinken|hören=höre hörst hört hören hört hören|machen=mache machst macht machen macht machen|wohnen=wohne wohnst wohnt wohnen wohnt wohnen|' +
  'sein=bin bist ist sind seid sind|haben=habe hast hat haben habt haben|fahren=fahre fährst fährt fahren fahrt fahren|schlafen=schlafe schläfst schläft schlafen schlaft schlafen|lesen=lese liest liest lesen lest lesen|essen=esse isst isst essen esst essen|sehen=sehe siehst sieht sehen seht sehen|sprechen=spreche sprichst spricht sprechen sprecht sprechen|' +
  'können=kann kannst kann können könnt können|müssen=muss musst muss müssen müsst müssen|wollen=will willst will wollen wollt wollen|stehen=stehe stehst steht stehen steht stehen|rufen=rufe rufst ruft rufen ruft rufen|räumen=räume räumst räumt räumen räumt räumen|kommen=komme kommst kommt kommen kommt kommen').split('|').forEach(function (x) { x = x.split('='); CONJ[x[0]] = x[1].split(' '); });
var PERSONNE = { ich: 0, du: 1, er: 2, es: 2, Tom: 2, Anna: 2, wir: 3, ihr: 4, 'Anna und Tom': 5 }, DETS = { ein: ['der das', 'das'], eine: ['die', 'die'], einen: ['', 'der'], kein: ['der das', 'das'], keine: ['die', 'die'], keinen: ['', 'der'], der: ['der', ''], die: ['die', 'die'], das: ['das', 'das'], den: ['', 'der'] };
function net(x) { return x.replace(/[.,?!]/g, ''); }
function accord(det, nom, acc) { var d = DETS[net(det).toLowerCase()], l = lex[net(nom)]; return !!d && !!l && d[acc ? 1 : 0].split(' ').indexOf(l.art) >= 0; }
function conjugue(suj, v) { var p = PERSONNE[suj]; if (p == null) p = PERSONNE[suj.charAt(0).toLowerCase() + suj.slice(1)]; return p != null && Object.keys(CONJ).some(function (k) { return CONJ[k][p] === v.toLowerCase(); }); }
function seul(q, juste, ou) { q.opts.forEach(function (o) { var t = o.de || o.fr; ok(!!juste(t) === (o.id === q.bonne), ou + ' : « ' + t + ' » dans « ' + q.lignes.map(function (l) { return l[1]; }).join(' / ') + ' » ' + (q.bulle ? q.bulle.de : '')); }); }
var CHIF = {}; for (var c0 = 1; c0 <= 60; c0++) CHIF[c0 === 1 ? 'ein' : A.nombre(c0)] = c0; CHIF.eins = 1; ['eine', 'einen'].forEach(function (x) { CHIF[x] = 1; });
function lisHeure(t) {      // l'heure allemande relue en minutes, sur un cadran de douze heures
  var w = t.split(' '), n; if (w[1] === 'Uhr') n = CHIF[w[0]] * 60; else if (w[0] === 'halb') n = CHIF[w[1]] * 60 - 30; else n = CHIF[w[2]] * 60 + (w[1] === 'nach' ? 1 : -1) * (w[0] === 'Viertel' ? 15 : CHIF[w[0]]); ok(n > 0 && (w[1] !== 'Uhr' || w[0] !== 'eins'), 'heure illisible « ' + t + ' »'); return n % 720; }
function cadran(id) { var m = /^h(\d+)_(\d+)$/.exec(id); return (+m[1] % 12) * 60 + +m[2]; }
function nomFr(w) { var k = Object.keys(M).filter(function (x) { return M[x].de === w; })[0]; return RELU[k][1]; }
function ordres(q, juste) { var bons = {}; (function perm(l, r) { if (l.length === q.suite.length) { if (/^[A-ZÄÖÜ]/.test(l[0]) && /[.?]$/.test(l[l.length - 1]) && !l.slice(0, -1).some(function (x) { return /[.?]$/.test(x); }) && juste(l)) bons[l.join(' ')] = 1; return; } r.forEach(function (x, i) { perm(l.concat(x), r.slice(0, i).concat(r.slice(i + 1))); }); })([], q.tuiles); return Object.keys(bons); }
function uneFaute(q, juges, ou) { var f = juges.filter(function (x) { return !x[1]; }); ok(f.length === 1 && f[0][0] === q.bonne, ou + ' : une seule faute dans « ' + q.tokens.join(' ') + ' »'); ok(net(q.tokens[q.bonne]) !== q.corrige, ou + ' : correction'); }
function dets(t, acc) { var l = []; t.forEach(function (x, i) { if (DETS[x] && lex[net(t[i + 1] || '')]) l.push([i, accord(x, t[i + 1], acc)]); }); return l; }
function verbes(t) { var l = []; t.forEach(function (x, i) { if (/^(Tom|ich|du|er|wir)$/i.test(x)) l.push([i + 1, conjugue(x, net(t[i + 1]))]); }); return l; }
// les réponses des histoires, dialogues et phrases fixes, refaites à la main à partir de l'allemand seul
var CLE = { 'Anna hat keinen': 'Le frère d’Anna', 'Tom steht um': '7 h', 'Heute ist Mittwoch.': 'Jeudi', 'Ein Apfel kostet': '5 €', 'Es regnet, und': 'Parce qu’il pleut', 'Zuerst lerne ich': 'Il joue au foot', 'Tom ist elf': 'Neuf ans', 'Die Katze ist': 'Le hérisson', 'Anna kann heute': 'Elle apprend ses leçons', 'Den Kuchen isst': 'Le renard', 'Der Zug kommt': '9 h 15', 'Der Ball ist': 'Sous l’arbre' };
var CLED = ['Nein, ich muss lernen.', 'Wann kommt der Zug?', 'Ich möchte Milch, bitte.', 'Ja, eine Schwester.', 'Nein, ich habe einen Hund.', 'Es ist zehn nach fünf.', 'Weil ich nicht schlafen kann.', 'Ja, aber ich kann nicht. Ich muss lernen.', 'Ich will zu Hause ein Buch lesen.'];
var SORTE = { 'In Berlin.': 'Wo', 'Aus Frankreich.': 'Woher', 'Nach Berlin.': 'Wohin', 'Um acht Uhr.': 'Wann', 'Am Montag.': 'Wann', 'Weil ich nach Berlin fahre.': 'Warum', 'Weil es spät ist.': 'Warum', 'Das ist mein Bruder.': 'Wer', 'Milch.': 'Was', 'Zwei.': 'Wie viele' };
var INF = { 'liest': 'lesen', 'fährt': 'fahren', 'spricht': 'sprechen', 'schläft': 'schlafen', 'isst': 'essen', 'sieht fern': 'fernsehen', 'stehe auf': 'aufstehen', 'stehst auf': 'aufstehen', 'kaufen ein': 'einkaufen', 'Kommst mit': 'mitkommen', 'kommt mit': 'mitkommen', 'ruft an': 'anrufen', 'räume auf': 'aufräumen' };
var MODFR = { 'können': /^(peux|peut|pouvons)$/, 'müssen': /^(dois|doit|devons)$/, wollen: /^(veux|veut|voulons)$/ };
function trouve(q, o) { return q.lignes.map(function (l) { return l[1]; }).join(' ').replace('___', o); }
var JUGE = {
  ein: function (q, ou) { var w = q.lignes[0][1].split(' '); ok(w[0] === lex[w[1]].art, ou); seul(q, function (o) { return accord(o, w[1]); }, ou); ok(q.fr.indexOf(nomFr(w[1])) === 0, ou + ' : français'); },
  die: function (q, ou) { var N = q.lignes[1][1].split(' ')[1]; ok(accord('eine', N), ou); seul(q, function (o) { return o === lex[N].art; }, ou); },
  er: function (q, ou) { var N = net(q.lignes[0][1].split(' ')[3]); seul(q, function (o) { return { Er: 'der', Sie: 'die', Es: 'das' }[o] === lex[N].art; }, ou); },
  tri: function (q, ou) { q.objets.forEach(function (o) { ok({ er: 'der', sie: 'die', es: 'das' }[o.bac] === lex[M[o.id].de].art, ou + ' : ' + o.id); sain(A.aide(q, o.id), ou); }); ok(q.objets.length >= 3, ou + ' : trop peu de noms'); },
  qui: function (q, ou) { var m = /^(?:Der|Die|Das) (\S+) und (?:der|die|das) (\S+) sind im Garten\. (Er|Sie|Es) (ist|sind) (\S+)\.$/.exec(q.bulle.de), g = { Er: 'der', Sie: 'die', Es: 'das' }[m[3]], l = [m[1], m[2]]; ok(lex[l[0]].art !== lex[l[1]].art, ou + ' : deux noms du même genre'); var bon = m[4] === 'sind' ? 'les deux' : nomFr(l.filter(function (x) { return lex[x].art === g; })[0]); seul(q, function (o) { return o.toLowerCase() === bon; }, ou); },
  fauteein: function (q, ou) { uneFaute(q, dets(q.tokens, false), ou); ok(accord(q.corrige, q.tokens[q.bonne + 1]), ou); }, fauteacc: function (q, ou) { uneFaute(q, dets(q.tokens, true), ou); ok(accord(q.corrige, q.tokens[q.bonne + 1], true), ou); },
  fauteverbe: function (q, ou) { uneFaute(q, verbes(q.tokens), ou); ok(conjugue(q.tokens[q.bonne - 1], q.corrige), ou); }, fautevoy: function (q, ou) { uneFaute(q, verbes(q.tokens), ou); ok(conjugue(q.tokens[q.bonne - 1], q.corrige), ou); },
  pluriel: function (q, ou) { var N = q.lignes[0][1].split(' '); ok(accord(N[0], N[1]), ou); seul(q, function (o) { return o === lex[N[1]].pl; }, ou); }, diepl: function (q, ou) { ok(lex[q.lignes[0][1].split(' ')[1]].pl === q.lignes[1][1].split(' ')[1], ou); seul(q, function (o) { return o === 'die'; }, ou); },
  istsind: function (q, ou) { var w = q.lignes[0][1].split(' '), s = lex[w[1]] && accord(w[0], w[1]) && !(w[0] === 'Die' && lex[w[1]].pl === w[1]), p = w[0] === 'Die' && Object.keys(lex).some(function (x) { return lex[x].pl === w[1]; }); ok(s !== p, ou + ' : nombre ambigu'); seul(q, function (o) { return o === (p ? 'sind' : 'ist'); }, ou); },
  entend: function (q, ou) { seul(q, function (o) { return o === q.bulle.de; }, ou); q.opts.forEach(function (o) { var w = net(o.de).split(' '); ok(w[1] === 'ist' ? accord(w[2], w[3]) : Object.keys(lex).some(function (x) { return lex[x].pl === w[3]; }), ou + ' : ' + o.de); }); },
  somme: function (q, ou) { var s = 0; q.bulle.de.replace(/^Im Garten sind |\.$/g, '').split(/, | und /).forEach(function (x) { x = x.split(' '); var n = CHIF[x[0]]; s += n; ok(n === 1 ? accord(x[0], x[1]) : Object.keys(lex).some(function (y) { return lex[y].pl === x[1]; }), ou + ' : ' + x.join(' ')); }); seul(q, function (o) { return +o === s; }, ou); },
  fin: function (q, ou) { var s = q.lignes[0][1].split(' ___')[0]; seul(q, function (o) { return conjugue(s, o); }, ou); }, pronom: function (q, ou) { var v = q.lignes[0][1].split(' ')[1]; seul(q, function (o) { return conjugue(o, v); }, ou); },
  etre: function (q, ou) { var m = /^(.*) ___ (.*)$/.exec(q.lignes[0][1]), v = /müde|alt/.test(m[2]) ? 'sein' : 'haben', p = PERSONNE[m[1]]; if (p == null) p = PERSONNE[m[1].toLowerCase()]; seul(q, function (o) { return CONJ[v][p] === o; }, ou); },
  miroir: function (q, ou) { var pl = / ihr /.test(q.lignes[0][1]), v = q.lignes[0][1].split(' ')[0].toLowerCase(); ok(conjugue(pl ? 'ihr' : 'du', v), ou); seul(q, function (o) { o = o.split(' '); return o[0] === (pl ? 'wir' : 'ich') && conjugue(o[0], o[1]); }, ou); },
  heure: function (q, ou) { var h = lisHeure(q.bulle.de.replace(/^Es ist |\.$/g, '')); q.opts.forEach(function (o) { ok((cadran(o.id) === h) === (o.id === q.bonne), ou + ' : ' + q.bulle.de + ' ' + o.id); ok(D.dessin(o.id).length > 60, ou + ' : horloge'); }); }, lireheure: function (q, ou) { seul(q, function (o) { return lisHeure(o.replace(/^Es ist |\.$/g, '')) === cadran(q.horloge); }, ou); },
  attente: function (q, ou) { var m = /^Es ist (.*?)\. .* um (.*)\.$/.exec(q.bulle.de), d = (lisHeure(m[2]) - lisHeure(m[1]) + 720) % 720; seul(q, function (o) { return parseInt(o, 10) === d; }, ou); },
  acc: function (q, ou) { var N = net(q.lignes[0][1].split('___ ')[1]); seul(q, function (o) { return accord(o, N, true); }, ou); }, kein: function (q, ou) { var N = net(q.lignes[1][1].split('___ ')[1]), w = net(q.lignes[0][1]).split(' '); ok(accord(w[2], w[3], true) && w[3] === N, ou); seul(q, function (o) { return accord(o, N, true); }, ou); },
  course: function (q, ou) { seul(q, function (o) { o = o.split(' '); return accord(o[0], o[1], true) && accord(o[3], o[4], true); }, ou); },
  derden: function (q, ou) { var s = /^___/.test(q.lignes[0][1]), N = net(q.lignes[0][1].split('___ ')[1].split(' ')[0]); seul(q, function (o) { return accord(o, N, !s); }, ou); },
  quivoit: function (q, ou) { var w = net(q.bulle.de).split(' '), a = [w[0].toLowerCase(), w[1]], b = [w[3], w[4]], sA = accord(a[0], a[1]) && accord(b[0], b[1], true), sB = accord(b[0], b[1]) && accord(a[0], a[1], true); ok(sA || sB, ou); if (sA && sB) ok(false, ou + ' : phrase ambiguë ' + q.bulle.de); var S = sA ? a[1] : b[1], O = sA ? b[1] : a[1]; seul(q, function (o) { return o.toLowerCase() === nomFr(S) + ' voit ' + nomFr(O); }, ou); },
  verbe2: function (q, ou) { var r = ordres(q, function (l) { return /^(Heute|Morgen|Jetzt|Am|Im)/.test(l[0]) && conjugue(l[2], l[1]); }); ok(r.length === 1 && r[0] === q.suite.join(' '), ou + ' : ' + r.join(' / ')); }, juste: function (q, ou) { seul(q, function (o) { var m = /^(Heute|Morgen|Jetzt|Am Montag|Am Abend|Im Sommer) (\S+) (Anna und Tom|\S+) /.exec(o); return m && conjugue(m[3], m[2]); }, ou); },
  ouinon: function (q, ou) { var r = ordres(q, function (l) { return conjugue(l[1], l[0]); }); ok(r.length === 1 && r[0] === q.suite.join(' '), ou + ' : ' + r.join(' / ')); },
  motq: function (q, ou) { seul(q, function (o) { return o === SORTE[q.lignes[1][1]]; }, ou); },
  voyelle: function (q, ou) { var s = q.lignes[0][1].split(' ')[0]; seul(q, function (o) { return conjugue(s, o); }, ou); }, dico: function (q, ou) { var w = net(q.lignes[0][1]).split(' '), v = /^Kommst/.test(w[0]) ? w[0] : w[1], b = INF[v + ' ' + w[w.length - 1]] || INF[v]; seul(q, function (o) { return o === b; }, ou); },
  coupe: function (q, ou) { var s = q.suite, r = ordres(q, function (l) { return conjugue(l[0], l[1]) && /^(um|am|heute|morgen)/.test(l[2]) && /^(auf|ein|fern|an|mit)\.$/.test(l[3]) && INF[l[1] + ' ' + net(l[3])]; }); ok(r.length === 1 && r[0] === s.join(' '), ou + ' : ' + r.join(' / ')); ok(q.modele.indexOf('(' + INF[s[1] + ' ' + net(s[3])] + ')') > 0, ou); }, bout: function (q, ou) { var v = q.lignes[0][1].split(' ')[1]; seul(q, function (o) { return !!INF[v + ' ' + o]; }, ou); },
  modal: function (q, ou) { var s = q.lignes[0][1].split(' ')[0], f = q.fr.split(' ')[1], p = PERSONNE[s]; if (p == null) p = PERSONNE[s.toLowerCase()]; seul(q, function (o) { return Object.keys(MODFR).some(function (k) { return MODFR[k].test(f) && CONJ[k][p] === o; }); }, ou); },
  aubout: function (q, ou) { var r = ordres(q, function (l) { var t = /^(Heute|Morgen|Jetzt|Am Montag)$/.test(l[0]) ? 1 : 0, s = t ? l[2] : l[0], v = l[1], fin = net(l[l.length - 1]); return Object.keys(MODFR).some(function (k) { return CONJ[k].indexOf(v) >= 0; }) && conjugue(s, v) && !!CONJ[fin] && /^(Deutsch|Fußball|Milch|nach Berlin|Musik|ein Buch)$/.test(l[l.length - 2]); }); ok(r.length === 1 && r[0] === q.suite.join(' '), ou + ' : ' + r.join(' / ')); },
  weil: function (q, ou) { seul(q, function (o) { return /^(sie|er|ich|das Wetter) (müde|Hunger|lernen|schlecht|nach Berlin) (ist|hat|muss|fährt)$/.test(o); }, ou); },
  repli: function (q, ou) { seul(q, function (o) { return CLED.indexOf(o) >= 0; }, ou); }, dialogue: function (q, ou) { seul(q, function (o) { return CLED.indexOf(o) >= 0; }, ou); }, enquete: function (q, ou) { seul(q, function (o) { return o === CLE[q.bulle.de.split(' ').slice(0, 3).join(' ')]; }, ou); }
};
// le vocabulaire des consignes doit exister : chaque mot allemand d'une question a été relu ici
var LUS = ('Eine Minuten Alt Am An Anna Apfelsaft Auf Aus Berlin Bett Brüder Bus Das Dann Danke Den Der Deutsch Die Donnerstag Du Er Es Euro Film Fußball Frankreich Garten Geschwister Hast Heute Hier Hunger Ich Ihr Im In Ja Jahre Jetzt Kannst Kommst Milch Mittwoch Montag Morgen Musik Nach Nein Oh Oma Regenschirm Samstag Schade Seine Sie Sommer Tasche Tiere Tom Um Uhr Und Viertel Wann War Warum Was Weil Wer Wetter Wie Willst Wir Wo Woher Wohin Zeit Zuerst Abend Hause Haus Zwei').split(' ');
function motsLus(t, ou) { net(t).split(/\s+/).forEach(function (w, i) { if (i && /^[A-ZÄÖÜ]/.test(w)) ok(lex[w] || LUS.indexOf(w) >= 0 || Object.keys(lex).some(function (x) { return lex[x].pl === w; }), ou + ' : nom « ' + w + ' » pas relu'); }); }
var sortis = {}; for (var t9 = 0; t9 < TOURS; t9++) { A.GARES[9].forEach(function (g, i) { ok(A.lots(9, i).length === 2, g.id); var c = { age: 9, vus: [], lot: [], poids: function () { return 1; }, audible: t9 % 5 !== 0 }, vues = {}, regles = []; [0, 1].forEach(function (p) {
  regles = regles.concat(A.lots(9, i)[p]); var Q = A.fabrique(g, p, 5, c); ok(Q.length === 5, '9, ' + g.id + ' : cinq questions'); Q.concat(t9 % 2 ? Q.map(function (q) { return q.encore(); }) : []).forEach(function (q, n) {
    var k = q.preuve.k, ou = '9, ' + g.id + ', ' + k; compte[q.type] = (compte[q.type] || 0) + 1; sortis[k] = 1; ok(!!JUGE[k], ou + ' : pas de preuve écrite'); sain(q.consigne, ou); sain(q.apres || (q.type === 'tri' ? 'rien' : ''), ou); ok(typeof q.encore === 'function', ou); ok(!c.audible && q.type === 'trou' || !(q.bulle && q.type === 'trou') || k === 'entend', ou);
    q.mots.forEach(function (x) { ok(regles.indexOf(x) >= 0, ou + ' : la règle ' + x + ' n’a pas encore été montrée'); }); if (t9 % 2 === 0) { var s = JSON.stringify([q.fr, q.lignes, q.modele, q.tokens, q.horloge, q.bulle && q.bulle.de, q.objets]); ok(!vues[s], ou + ' : deux fois la même question'); vues[s] = 1; }
    if (q.opts) { var l = q.opts.map(function (o) { return o.de || o.fr || o.id; }); ok(l.length >= 3 && l.length <= 4 && new Set(l).size === l.length, ou + ' : choix ' + l.join(', ')); q.opts.forEach(function (o) { if (o.id !== q.bonne) sain(A.aide(q, o.id), ou + ' (aide)'); }); }
    if (q.tokens) q.tokens.forEach(function (x, j) { if (j !== q.bonne) sain(A.aide(q, j), ou + ' (aide)'); }); if (q.suite) q.suite.forEach(function (x, j) { q.tuiles.forEach(function (y) { if (y !== x) sain(A.aide(q, y, j), ou + ' (aide)'); }); });
    (q.lignes || []).forEach(function (x) { if (x[0] !== 'q') motsLus(x[1], ou); }); if (q.bulle) motsLus(q.bulle.de, ou); if (JUGE[k]) JUGE[k](q, ou);
  }); }); }); }
Object.keys(JUGE).forEach(function (k) { ok(sortis[k], '9 : ' + k + ' ne sort jamais'); });
ok(GR.TEXTES.length === Object.keys(CLE).length && GR.DIAL.length + GR.REPLI.length === CLED.length + 1, 'histoires et dialogues : une clé pour chacun');
// aucun texte ne donne à l'enfant l'âge d'une série
ok(!/(^|\D)[47][  ]ans/.test(JSON.stringify([A.GARES, A.CARTES, GR.TEXTES, GR.DIAL, GR.REPLI])), 'un âge de série est affiché');
console.log(Object.keys(M).length + ' mots et répliques, ' + Object.keys(compte).length + ' sortes d’activités, ' + Object.keys(compte).reduce(function (s, k) { return s + compte[k]; }, 0) + ' questions tirées, ' + faits + ' contrôles, ' + nbEchecs + ' échec(s).');
process.exit(nbEchecs ? 1 : 0);
