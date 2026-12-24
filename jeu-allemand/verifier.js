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
console.log(Object.keys(M).length + ' mots et répliques, ' + Object.keys(compte).length + ' sortes d’activités, ' + Object.keys(compte).reduce(function (s, k) { return s + compte[k]; }, 0) + ' questions tirées, ' + faits + ' contrôles, ' + nbEchecs + ' échec(s).');
process.exit(nbEchecs ? 1 : 0);
