// Guten Tag ! Le petit train de la forêt : les mots, les gares et la fabrique de questions (sans rien d'affiché ici).
// Ce fichier marche aussi dans Node : verifier.js s'en sert pour tout contrôler.
//
// Prononciation « à la française » (utile surtout quand l'appareil n'a pas de voix allemande) :
//   MAJUSCULES = la syllabe forte ; h = on souffle ; çh = le « ch » doux de ich ; kh = le « ch » gratté de Buch ;
//   un e en fin de mot se prononce, comme dans « le » ; nn = le n s'entend, la voyelle ne passe pas par le nez ;
//   â, ô, é accentués = la voyelle est longue ; -er en fin de mot = un « a » bref (Vater : FÂ-ta). verifier.js garde la table relue.
// Dans les textes français, {accolades} = de l'allemand : écrit en couleur, et lu par la voix allemande.
(function (racine) {
  'use strict';

  // ═════════ les mots ═════════
  // nom : [id, article, mot, pluriel (sans article, '' si le mot n'en a pas d'usuel), français, prononciation]
  var M = {}, TH = {};
  function pose(theme, id, o) { o.id = id; o.th = theme; M[id] = o; (TH[theme] = TH[theme] || []).push(id); }
  function noms(theme, liste) { liste.forEach(function (x) { pose(theme, x[0], { nom: true, art: x[1], de: x[2], pl: x[3], fr: x[4], pr: x[5] }); }); }
  function mots(theme, liste, plus) { liste.forEach(function (x) { var o = { de: x[1], fr: x[2], pr: x[3] }, k; for (k in plus) o[k] = plus[k]; pose(theme, x[0], o); }); }

  mots('salut', [
    ['hallo', 'Hallo!', 'Salut !', 'HA-lo'], ['gutentag', 'Guten Tag!', 'Bonjour !', 'GOU-tenn TÂK'], ['danke', 'Danke!', 'Merci !', 'DANN-ke'],
    ['tschuess', 'Tschüss!', 'Au revoir !', 'TCHUSS'], ['bitte', 'Bitte!', 'S’il te plaît !', 'BIT-te'], ['gutenacht', 'Gute Nacht!', 'Bonne nuit !', 'GOU-te NAKHT'],
    ['ja', 'Ja!', 'Oui !', 'YÂ'], ['nein', 'Nein!', 'Non !', 'NAÏNN']], { phrase: true });
  noms('foret', [
    ['fuchs', 'der', 'Fuchs', 'Füchse', 'le renard', 'FOUKS'], ['hase', 'der', 'Hase', 'Hasen', 'le lièvre', 'HÂ-ze'], ['igel', 'der', 'Igel', 'Igel', 'le hérisson', 'I-guel'],
    ['baer', 'der', 'Bär', 'Bären', 'l’ours', 'BÈR'], ['eule', 'die', 'Eule', 'Eulen', 'la chouette', 'OÏ-le'], ['frosch', 'der', 'Frosch', 'Frösche', 'la grenouille', 'FROCH'],
    ['maus', 'die', 'Maus', 'Mäuse', 'la souris', 'MAOUSS'], ['eichhoernchen', 'das', 'Eichhörnchen', 'Eichhörnchen', 'l’écureuil', 'AÏÇH-heurn-çhenn'],
    ['reh', 'das', 'Reh', 'Rehe', 'le chevreuil', 'RÉ'], ['biene', 'die', 'Biene', 'Bienen', 'l’abeille', 'BI-ne']]);
  noms('ferme', [
    ['hund', 'der', 'Hund', 'Hunde', 'le chien', 'HOUNNT'], ['katze', 'die', 'Katze', 'Katzen', 'le chat', 'KAT-se'], ['kuh', 'die', 'Kuh', 'Kühe', 'la vache', 'KOU'],
    ['pferd', 'das', 'Pferd', 'Pferde', 'le cheval', 'PFÉRT'], ['schwein', 'das', 'Schwein', 'Schweine', 'le cochon', 'CHVAÏNN'], ['schaf', 'das', 'Schaf', 'Schafe', 'le mouton', 'CHÂF'],
    ['ente', 'die', 'Ente', 'Enten', 'le canard', 'ÈNN-te'], ['huhn', 'das', 'Huhn', 'Hühner', 'la poule', 'HOUNN']]);
  noms('fruits', [
    ['apfel', 'der', 'Apfel', 'Äpfel', 'la pomme', 'AP-fel'], ['banane', 'die', 'Banane', 'Bananen', 'la banane', 'ba-NÂ-ne'], ['birne', 'die', 'Birne', 'Birnen', 'la poire', 'BIR-ne'],
    ['kirsche', 'die', 'Kirsche', 'Kirschen', 'la cerise', 'KIR-che'], ['erdbeere', 'die', 'Erdbeere', 'Erdbeeren', 'la fraise', 'ÉRT-bé-re'], ['zitrone', 'die', 'Zitrone', 'Zitronen', 'le citron', 'tsi-TRÔ-ne'],
    ['orange', 'die', 'Orange', 'Orangen', 'l’orange', 'o-RAN-je'], ['pflaume', 'die', 'Pflaume', 'Pflaumen', 'la prune', 'PFLAOU-me']]);
  noms('corps', [
    ['nase', 'die', 'Nase', 'Nasen', 'le nez', 'NÂ-ze'], ['mund', 'der', 'Mund', 'Münder', 'la bouche', 'MOUNNT'], ['auge', 'das', 'Auge', 'Augen', 'l’œil', 'AOU-gue'],
    ['ohr', 'das', 'Ohr', 'Ohren', 'l’oreille', 'ÔR'], ['hand', 'die', 'Hand', 'Hände', 'la main', 'HANNT'], ['fuss', 'der', 'Fuß', 'Füße', 'le pied', 'FOUSS'],
    ['kopf', 'der', 'Kopf', 'Köpfe', 'la tête', 'KOPF'], ['bauch', 'der', 'Bauch', 'Bäuche', 'le ventre', 'BAOUKH']]);
  mots('couleurs', [
    ['rot', 'rot', 'rouge', 'RÔT'], ['blau', 'blau', 'bleu', 'BLAOU'], ['gelb', 'gelb', 'jaune', 'GUÈLP'], ['gruen', 'grün', 'vert', 'GRUNN'],
    ['weiss', 'weiß', 'blanc', 'VAÏSS'], ['schwarz', 'schwarz', 'noir', 'CHVARTS'], ['braun', 'braun', 'marron', 'BRAOUNN'], ['rosa', 'rosa', 'rose', 'RÔ-za']], { couleur: true });
  var HEX = { rot: '#d8392b', blau: '#2f7fc6', gelb: '#f6c62f', gruen: '#3f9b4f', weiss: '#fffdf6', schwarz: '#33302f', braun: '#8a5a35', rosa: '#f29ab8' };
  Object.keys(HEX).forEach(function (k) { M[k].hex = HEX[k]; });
  noms('fete', [
    ['zug', 'der', 'Zug', 'Züge', 'le train', 'TSOUK'], ['boot', 'das', 'Boot', 'Boote', 'le bateau', 'BÔT'], ['kuchen', 'der', 'Kuchen', 'Kuchen', 'le gâteau', 'KOU-khenn'],
    ['geschenk', 'das', 'Geschenk', 'Geschenke', 'le cadeau', 'gue-CHÈNNK'], ['sonne', 'die', 'Sonne', 'Sonnen', 'le soleil', 'ZO-ne'], ['fisch', 'der', 'Fisch', 'Fische', 'le poisson', 'FICH']]);
  noms('famille', [
    ['mutter', 'die', 'Mutter', 'Mütter', 'la mère', 'MOU-ta'], ['vater', 'der', 'Vater', 'Väter', 'le père', 'FÂ-ta'], ['schwester', 'die', 'Schwester', 'Schwestern', 'la sœur', 'CHVÈSS-ta'],
    ['bruder', 'der', 'Bruder', 'Brüder', 'le frère', 'BROU-da'], ['oma', 'die', 'Oma', 'Omas', 'la mamie', 'Ô-ma'], ['opa', 'der', 'Opa', 'Opas', 'le papi', 'Ô-pa'], ['baby', 'das', 'Baby', 'Babys', 'le bébé', 'BÉ-bi']]);
  noms('sons', [
    ['eis', 'das', 'Eis', '', 'la glace', 'AÏSS'], ['feuer', 'das', 'Feuer', 'Feuer', 'le feu', 'FOÏ-a'], ['milch', 'die', 'Milch', '', 'le lait', 'MILÇH'], ['buch', 'das', 'Buch', 'Bücher', 'le livre', 'BOUKH'],
    ['tuer', 'die', 'Tür', 'Türen', 'la porte', 'TUR'], ['loewe', 'der', 'Löwe', 'Löwen', 'le lion', 'LEU-ve'], ['kaese', 'der', 'Käse', 'Käse', 'le fromage', 'KÈ-ze']]);
  noms('jours', [
    ['montag', 'der', 'Montag', 'Montage', 'lundi', 'MÔNN-tâk'], ['dienstag', 'der', 'Dienstag', 'Dienstage', 'mardi', 'DINNS-tâk'], ['mittwoch', 'der', 'Mittwoch', 'Mittwoche', 'mercredi', 'MIT-vokh'],
    ['donnerstag', 'der', 'Donnerstag', 'Donnerstage', 'jeudi', 'DO-nass-tâk'], ['freitag', 'der', 'Freitag', 'Freitage', 'vendredi', 'FRAÏ-tâk'],
    ['samstag', 'der', 'Samstag', 'Samstage', 'samedi', 'ZAMSS-tâk'], ['sonntag', 'der', 'Sonntag', 'Sonntage', 'dimanche', 'ZONN-tâk']]);
  mots('quand', [['heute', 'heute', 'aujourd’hui', 'HOÏ-te'], ['morgen', 'morgen', 'demain', 'MOR-guenn']]);
  mots('meteo', [
    ['sonnescheint', 'Die Sonne scheint.', 'Le soleil brille.', 'di ZO-ne CHAÏNNT'], ['regnet', 'Es regnet.', 'Il pleut.', 'èss RÉG-net'], ['schneit', 'Es schneit.', 'Il neige.', 'èss CHNAÏT'],
    ['windig', 'Es ist windig.', 'Il y a du vent.', 'èss ist VINN-diçh'], ['kalt', 'Es ist kalt.', 'Il fait froid.', 'èss ist KALT'], ['warm', 'Es ist warm.', 'Il fait chaud.', 'èss ist VARM'],
    ['bewoelkt', 'Es ist bewölkt.', 'Le ciel est nuageux.', 'èss ist be-VEULKT']], { phrase: true });
  mots('presente', [
    ['wieheisst', 'Wie heißt du?', 'Comment t’appelles-tu ?', 'vi HAÏSST dou'], ['ichheisse', 'Ich heiße Alex.', 'Je m’appelle Alex.', 'içh HAÏ-sse A-lèks'],
    ['wiealt', 'Wie alt bist du?', 'Quel âge as-tu ?', 'vi ALT bist dou'], ['ichbin', 'Ich bin sieben Jahre alt.', 'J’ai sept ans.', 'içh binn ZI-benn YÂ-re alt'],
    ['woher', 'Woher kommst du?', 'D’où viens-tu ?', 'vo-HÉR KOMMST dou'], ['ichkomme', 'Ich komme aus Frankreich.', 'Je viens de France.', 'içh KO-me aouss FRANNK-raïçh'],
    ['wiegehts', 'Wie geht es dir?', 'Comment vas-tu ?', 'vi GUÉT èss dir'], ['gutdanke', 'Gut, danke!', 'Bien, merci !', 'GOUT, DANN-ke']], { phrase: true });
  mots('achats', [
    ['wasmoechtest', 'Was möchtest du?', 'Que voudrais-tu ?', 'vass MEUÇH-test dou'], ['moechteapfel', 'Ich möchte einen Apfel, bitte.', 'Je voudrais une pomme, s’il vous plaît.', 'içh MEUÇH-te AÏ-nenn AP-fel, BIT-te'],
    ['moechtebirne', 'Ich möchte eine Birne, bitte.', 'Je voudrais une poire, s’il vous plaît.', 'içh MEUÇH-te AÏ-ne BIR-ne, BIT-te'], ['waskostet', 'Was kostet das?', 'Combien ça coûte ?', 'vass KOSS-tet dass'],
    ['kostetzwei', 'Das kostet zwei Euro.', 'Ça coûte deux euros.', 'dass KOSS-tet tsvaï OÏ-ro'], ['hierbitte', 'Hier, bitte!', 'Tenez, voilà !', 'HIR, BIT-te']], { phrase: true });
  mots('interro', [['wer', 'wer', 'qui', 'VÉR'], ['was', 'was', 'quoi', 'VASS'], ['wo', 'wo', 'où', 'VÔ'], ['wie', 'wie', 'comment', 'VI'], ['wann', 'wann', 'quand', 'VANN']]);
  mots('questions', [
    ['weristdas', 'Wer ist das?', 'Qui est-ce ?', 'vér ist DASS'], ['dasistoma', 'Das ist meine Oma.', 'C’est ma mamie.', 'dass ist MAÏ-ne Ô-ma'],
    ['wasistdas', 'Was ist das?', 'Qu’est-ce que c’est ?', 'vass ist DASS'], ['dasistfuchs', 'Das ist ein Fuchs.', 'C’est un renard.', 'dass ist aïnn FOUKS'],
    ['woistzug', 'Wo ist der Zug?', 'Où est le train ?', 'vô ist dér TSOUK'], ['zugwald', 'Der Zug ist im Wald.', 'Le train est dans la forêt.', 'dér TSOUK ist imm VALT'],
    ['wannzug', 'Wann kommt der Zug?', 'Quand arrive le train ?', 'vann KOMMT dér TSOUK'], ['ammontag', 'Am Montag.', 'Lundi.', 'amm MÔNN-tâk'],
    ['wowohnst', 'Wo wohnst du?', 'Où habites-tu ?', 'vô VÔNNST dou'], ['ichwohne', 'Ich wohne in Paris.', 'J’habite à Paris.', 'içh VÔ-ne inn pa-RISS'],
    ['wiewetter', 'Wie ist das Wetter?', 'Quel temps fait-il ?', 'vi ist dass VÈ-ta']], { phrase: true });

  // les mots composés : les morceaux, puis les mots assemblés (c'est le dernier morceau qui donne l'article)
  noms('morceaux', [
    ['schuh', 'der', 'Schuh', 'Schuhe', 'la chaussure', 'CHOU'], ['regen', 'der', 'Regen', '', 'la pluie', 'RÉ-guenn'], ['schirm', 'der', 'Schirm', 'Schirme', 'le parasol, le parapluie', 'CHIRM'],
    ['saft', 'der', 'Saft', 'Säfte', 'le jus', 'ZAFT'], ['schnee', 'der', 'Schnee', '', 'la neige', 'CHNÉ'], ['mann', 'der', 'Mann', 'Männer', 'l’homme', 'MANN'], ['haus', 'das', 'Haus', 'Häuser', 'la maison', 'HAOUSS'],
    ['baum', 'der', 'Baum', 'Bäume', 'l’arbre', 'BAOUM'], ['ball', 'der', 'Ball', 'Bälle', 'le ballon', 'BAL'], ['zahn', 'der', 'Zahn', 'Zähne', 'la dent', 'TSÂNN'],
    ['buerste', 'die', 'Bürste', 'Bürsten', 'la brosse', 'BURSS-te'], ['tasche', 'die', 'Tasche', 'Taschen', 'le sac', 'TA-che']]);
  noms('composes', [
    ['handschuh', 'der', 'Handschuh', 'Handschuhe', 'le gant', 'HANNT-chou'], ['regenschirm', 'der', 'Regenschirm', 'Regenschirme', 'le parapluie', 'RÉ-guenn-chirm'],
    ['apfelsaft', 'der', 'Apfelsaft', 'Apfelsäfte', 'le jus de pomme', 'AP-fel-zaft'], ['schneemann', 'der', 'Schneemann', 'Schneemänner', 'le bonhomme de neige', 'CHNÉ-mann'],
    ['haustuer', 'die', 'Haustür', 'Haustüren', 'la porte de la maison', 'HAOUSS-tur'], ['eisbaer', 'der', 'Eisbär', 'Eisbären', 'l’ours polaire', 'AÏSS-bèr'],
    ['baumhaus', 'das', 'Baumhaus', 'Baumhäuser', 'la cabane dans l’arbre', 'BAOUM-haouss'], ['fussball', 'der', 'Fußball', 'Fußbälle', 'le ballon de foot', 'FOUSS-bal'],
    ['zahnbuerste', 'die', 'Zahnbürste', 'Zahnbürsten', 'la brosse à dents', 'TSÂNN-burss-te'], ['handtasche', 'die', 'Handtasche', 'Handtaschen', 'le sac à main', 'HANNT-ta-che']]);
  var COMPOSE = { handschuh: ['hand', 'schuh'], regenschirm: ['regen', 'schirm'], apfelsaft: ['apfel', 'saft'], schneemann: ['schnee', 'mann'], haustuer: ['haus', 'tuer'], eisbaer: ['eis', 'baer'],
    baumhaus: ['baum', 'haus'], fussball: ['fuss', 'ball'], zahnbuerste: ['zahn', 'buerste'], handtasche: ['hand', 'tasche'] };

  // ═════════ les nombres : l'unité passe devant la dizaine ═════════
  var U = ['null', 'eins', 'zwei', 'drei', 'vier', 'fünf', 'sechs', 'sieben', 'acht', 'neun', 'zehn', 'elf', 'zwölf', 'dreizehn', 'vierzehn', 'fünfzehn', 'sechzehn', 'siebzehn', 'achtzehn', 'neunzehn'];
  var UP = ['NOUL', 'AÏNSS', 'TSVAÏ', 'DRAÏ', 'FIR', 'FUNNF', 'ZÈKS', 'ZI-benn', 'AKHT', 'NOÏNN', 'TSÉNN', 'ÈLF', 'TSVEULF', 'DRAÏ-tsénn', 'FIR-tsénn', 'FUNNF-tsénn', 'ZÈÇH-tsénn', 'ZIP-tsénn', 'AKHT-tsénn', 'NOÏNN-tsénn'];
  var DIZ = { 20: 'zwanzig', 30: 'dreißig', 40: 'vierzig', 50: 'fünfzig', 60: 'sechzig', 70: 'siebzig', 80: 'achtzig', 90: 'neunzig' };
  var DIZP = { 20: 'TSVANN-tsiçh', 30: 'DRAÏ-ssiçh', 40: 'FIR-tsiçh', 50: 'FUNNF-tsiçh', 60: 'ZÈÇH-tsiçh', 70: 'ZIP-tsiçh', 80: 'AKHT-tsiçh', 90: 'NOÏNN-tsiçh' };
  var UFR = ['zéro', 'un', 'deux', 'trois', 'quatre', 'cinq', 'six', 'sept', 'huit', 'neuf', 'dix', 'onze', 'douze', 'treize', 'quatorze', 'quinze', 'seize', 'dix-sept', 'dix-huit', 'dix-neuf'];
  var DFR = { 20: 'vingt', 30: 'trente', 40: 'quarante', 50: 'cinquante', 60: 'soixante', 70: 'soixante-dix', 80: 'quatre-vingts', 90: 'quatre-vingt-dix' };
  function morceaux(n) { var u = n % 10; return [u === 1 ? 'ein' : U[u], 'und', DIZ[n - u]]; }
  function nombre(n) { return n < 20 ? U[n] : n === 100 ? 'hundert' : n % 10 === 0 ? DIZ[n] : morceaux(n).join(''); }
  function nombrePr(n) { return n < 20 ? UP[n] : n === 100 ? 'HOUNN-dat' : n % 10 === 0 ? DIZP[n] : (n % 10 === 1 ? 'AÏNN' : UP[n % 10]) + '-ount-' + DIZP[n - n % 10].toLowerCase(); }
  function nid(n) { return 'n' + n; }
  var i;
  for (i = 1; i <= 100; i++) if (i <= 20 || i % 10 === 0) pose('nombres', nid(i), { n: i, de: nombre(i), fr: i < 20 ? UFR[i] : i === 100 ? 'cent' : DFR[i], pr: nombrePr(i) });
  pose('nombres', 'ein', { de: 'ein', fr: 'un, devant un autre mot', pr: 'AÏNN' });
  pose('nombres', 'und', { de: 'und', fr: 'et', pr: 'OUNNT' });

  // ═════════ les sons ═════════
  var SONS = {
    ei: { gr: 'ei', lit: '« aï »', dit: 'Se lit « aï », comme dans « maïs ».', ex: 'eis', trous: [['eis', 0], ['schwein', 4]], cousins: ['ie', 'eu'] },
    ie: { gr: 'ie', lit: 'un long « i »', dit: 'Se lit comme un long « i » : le e ne s’entend pas.', ex: 'biene', trous: [['biene', 1]], cousins: ['ei', 'eu'] },
    eu: { gr: 'eu', lit: '« oï »', dit: 'Se lit « oï », comme dans « cow-boy ». Jamais « eu » !', ex: 'feuer', trous: [['feuer', 1], ['eule', 0]], cousins: ['ei', 'ie'] },
    sch: { gr: 'sch', lit: 'le « ch » de « chat »', dit: 'Trois lettres pour un seul son : le « ch » de « chat ».', ex: 'fisch', trous: [['fisch', 2], ['schwein', 0]], cousins: ['ch', 'ss'] },
    ch: { gr: 'ch', lit: 'un souffle ou un grattement', dit: 'Après i, e ou l : un souffle doux, en souriant. Après a, o ou u : ça gratte au fond de la gorge.', ex: 'milch', ex2: 'buch', trous: [['milch', 3], ['buch', 2]], cousins: ['sch', 'ss'] },
    ss: { gr: 'ß', lit: '« ss »', dit: 'Ce n’est pas un B ! C’est un « ss » qui siffle, après une voyelle longue ou après {ei}.', ex: 'fuss', trous: [['fuss', 2]], cousins: ['sch', 'ch'] },
    ue: { gr: 'ü', lit: 'le « u » de « lune »', dit: 'Se lit comme le « u » de « lune ». Sans les points, u se lit « ou ».', ex: 'tuer', trous: [['tuer', 1]], cousins: ['oe', 'ae'] },
    oe: { gr: 'ö', lit: '« eu »', dit: 'Se lit « eu », comme dans « feu ».', ex: 'loewe', trous: [['loewe', 1]], cousins: ['ue', 'ae'] },
    ae: { gr: 'ä', lit: '« è »', dit: 'Se lit « è », comme dans « mère ».', ex: 'kaese', trous: [['kaese', 1], ['baer', 1]], cousins: ['ue', 'oe'] }
  };

  // ═════════ les cartes de présentation qui ne sont pas un seul mot ═════════
  // montre : les mots que la carte présente (on ne les demande jamais avant)
  var CARTES = {
    r_genre: { genre: 'regle', titre: 'Trois petits mots', texte: '{der} est bleu, {die} est rouge, {das} est vert. Apprends toujours le nom avec sa couleur !', dit: ['der', 'die', 'das'], montre: ['r_genre'] },
    r_majuscule: { genre: 'regle', titre: 'La grande lettre', texte: 'En allemand, tous les noms prennent une majuscule, même au milieu d’une phrase : {Das ist die Eule.}', dit: ['Das ist die Eule.'], montre: ['r_majuscule', 'eule'] },
    r_mein: { genre: 'regle', titre: 'Mon, ma', texte: '{mein} va avec {der} et {das} : {mein Vater}. {meine} va avec {die} : {meine Mutter}.', dit: ['mein Vater', 'meine Mutter'], montre: ['r_mein', 'vater', 'mutter'] },
    r_nb5: { genre: 'nombres', titre: '1 à 5', nb: [1, 2, 3, 4, 5] }, r_nb10: { genre: 'nombres', titre: '6 à 10', nb: [6, 7, 8, 9, 10] },
    r_nb12: { genre: 'nombres', titre: '11 et 12', texte: 'Ces deux-là ont leur nom à eux.', nb: [11, 12] },
    r_nb19: { genre: 'nombres', titre: '13 à 19', texte: 'On ajoute {zehn} derrière. Attention : {sechzehn} perd son s, {siebzehn} perd son « en ».', nb: [13, 14, 15, 16, 17, 18, 19] },
    r_diz1: { genre: 'nombres', titre: 'Les dizaines', texte: 'Elles finissent par {‑zig}, sauf {dreißig}.', nb: [20, 30, 40, 50] }, r_diz2: { genre: 'nombres', titre: 'Jusqu’à 100', nb: [60, 70, 80, 90, 100] },
    r_unite: { genre: 'regle', titre: 'L’unité d’abord !', texte: '21, c’est « un et vingt » : {ein} + {und} + {zwanzig} = {einundzwanzig}, en un seul mot.', dit: ['einundzwanzig'], montre: ['r_unite', 'ein', 'und', 'n1', 'n20'] },
    r_compose: { genre: 'regle', titre: 'Des mots-wagons', texte: 'On accroche deux noms pour en faire un nouveau. C’est le dernier qui donne l’article : {der Schuh}, donc {der Handschuh}.', dit: ['der Handschuh'], montre: ['r_compose'] }
  };
  // plusieurs mots ou répliques sur une même carte ; chacun s'écoute en le touchant
  var LISTES = { l_nom: ['Le prénom', ['wieheisst', 'ichheisse'], 'À toi : remplace Alex par ton prénom !'], l_cava: ['Ça va ?', ['wiegehts', 'gutdanke']], l_age: ['L’âge', ['wiealt', 'ichbin']], l_pays: ['Le pays', ['woher', 'ichkomme']],
    l_jours1: ['La semaine', ['montag', 'dienstag', 'mittwoch', 'donnerstag'], 'Les jours finissent par {Tag} : le jour. Sauf {Mittwoch}, le milieu de la semaine !'], l_jours2: ['La fin de la semaine', ['freitag', 'samstag', 'sonntag']], l_quand: ['Quand ?', ['heute', 'morgen']],
    l_veux: ['Au marché', ['wasmoechtest', 'moechteapfel'], 'Quand on demande quelque chose, {ein Apfel} devient {einen Apfel} : seul {der} change.'], l_prix: ['Le prix', ['waskostet', 'kostetzwei']],
    l_wer: ['Qui ?', ['wer', 'weristdas', 'dasistoma']], l_was: ['Quoi ?', ['was', 'wasistdas', 'dasistfuchs']], l_wo: ['Où ?', ['wo', 'woistzug', 'zugwald']], l_wohnen: ['Où habites-tu ?', ['wowohnst', 'ichwohne']], l_wann: ['Quand ?', ['wann', 'wannzug', 'ammontag']], l_wie: ['Comment ?', ['wie', 'wiewetter', 'regnet']] };
  Object.keys(LISTES).forEach(function (k) { var x = LISTES[k]; CARTES[k] = { genre: 'liste', titre: x[0], liste: x[1], montre: x[1], texte: x[2] }; });
  Object.keys(CARTES).forEach(function (k) { var c = CARTES[k]; c.id = k; if (c.nb) { c.montre = c.nb.map(nid); c.dit = c.nb.map(nombre); } });
  Object.keys(SONS).forEach(function (k) { var s = SONS[k], m = ['s_' + k, s.ex]; if (s.ex2) m.push(s.ex2); s.trous.forEach(function (t) { if (m.indexOf(t[0]) < 0) m.push(t[0]); }); CARTES['s_' + k] = { id: 's_' + k, genre: 'son', son: k, montre: m }; });
  Object.keys(COMPOSE).forEach(function (k) { CARTES['c_' + k] = { id: 'c_' + k, genre: 'compose', mot: k, montre: [k].concat(COMPOSE[k]) }; });
  function carte(id) { return CARTES[id] || { id: id, genre: 'mot', mot: id, montre: [id] }; }

  // ═════════ les répliques ═════════
  // question → réponse, et ce qu'on ne propose jamais à côté parce que ça pourrait aussi convenir
  var REPLIQUES = [
    { q: 'gutentag', r: 'hallo', sauf: ['tschuess', 'gutdanke', 'ja', 'bitte', 'danke', 'ichheisse'] },
    { q: 'wieheisst', r: 'ichheisse', sauf: [] }, { q: 'wiealt', r: 'ichbin', sauf: [] }, { q: 'woher', r: 'ichkomme', sauf: ['ichwohne'] }, { q: 'wiegehts', r: 'gutdanke', sauf: ['danke', 'ja'] },
    { q: 'wasmoechtest', r: 'moechteapfel', sauf: ['moechtebirne', 'dasistfuchs'] }, { q: 'waskostet', r: 'kostetzwei', sauf: [] },
    { q: 'weristdas', r: 'dasistoma', sauf: ['dasistfuchs', 'ichheisse'] }, { q: 'wasistdas', r: 'dasistfuchs', sauf: ['dasistoma', 'moechteapfel'] }, { q: 'woistzug', r: 'zugwald', sauf: ['ichwohne', 'ichkomme', 'hierbitte'] },
    { q: 'wannzug', r: 'ammontag', sauf: [] }, { q: 'wowohnst', r: 'ichwohne', sauf: ['ichkomme', 'zugwald'] }, { q: 'wiewetter', r: 'regnet', sauf: ['gutdanke', 'sonnescheint', 'schneit', 'windig', 'kalt', 'warm', 'bewoelkt'] }];
  // petits dialogues : h = l'habitant, e = l'enfant ; un trou est toujours une réplique de l'enfant. non = à ne pas proposer.
  var DIALOGUES = [
    [['h', 'gutentag'], ['e', 'hallo', ['danke', 'gutdanke', 'tschuess', 'bitte', 'ichheisse', 'wiegehts', 'wieheisst']], ['h', 'wieheisst'], ['e', 'ichheisse', []]],
    [['h', 'wiealt'], ['e', 'ichbin', []], ['h', 'woher'], ['e', 'ichkomme', []]],
    [['h', 'wiegehts'], ['e', 'gutdanke', ['danke', 'hallo']], ['h', 'tschuess'], ['e', 'tschuess', ['danke', 'gutdanke', 'gutentag', 'hallo']]],
    [['h', 'wasmoechtest'], ['e', 'moechteapfel', ['moechtebirne']], ['h', 'hierbitte'], ['e', 'danke', ['bitte', 'hierbitte', 'gutdanke', 'tschuess', 'moechtebirne', 'moechteapfel', 'waskostet']]],
    [['e', 'waskostet', ['moechteapfel', 'moechtebirne']], ['h', 'kostetzwei'], ['e', 'hierbitte', ['danke', 'bitte', 'gutdanke', 'moechteapfel', 'moechtebirne', 'waskostet', 'tschuess']], ['h', 'danke']],
    [['h', 'weristdas'], ['e', 'dasistoma', ['dasistfuchs', 'ichheisse']], ['h', 'wowohnst'], ['e', 'ichwohne', ['ichkomme', 'zugwald']]],
    [['e', 'woistzug', ['wannzug', 'wasistdas']], ['h', 'zugwald'], ['e', 'wannzug', ['woistzug']], ['h', 'ammontag']],
    [['h', 'wasistdas'], ['e', 'dasistfuchs', ['dasistoma', 'moechteapfel']], ['h', 'wiewetter'], ['e', 'regnet', ['gutdanke', 'sonnescheint', 'schneit', 'windig', 'kalt', 'warm', 'bewoelkt']]]];
  // le mot interrogatif qui manque ; jamais « wer » et « was » côte à côte
  var TROUS_Q = [['wie', 'wieheisst', 'ichheisse'], ['wie', 'wiealt', 'ichbin'], ['wer', 'weristdas', 'dasistoma'], ['was', 'wasistdas', 'dasistfuchs'], ['wo', 'woistzug', 'zugwald'], ['wo', 'wowohnst', 'ichwohne'], ['wann', 'wannzug', 'ammontag'], ['wie', 'wiewetter', 'regnet'], ['was', 'waskostet', 'kostetzwei']];
  var PHRASES = ['wieheisst', 'ichheisse', 'wiealt', 'ichbin', 'woher', 'ichkomme', 'wiegehts', 'wasmoechtest', 'moechteapfel', 'moechtebirne', 'waskostet', 'kostetzwei', 'weristdas', 'dasistoma', 'dasistfuchs', 'woistzug', 'zugwald', 'wannzug', 'wowohnst', 'ichwohne', 'wiewetter', 'sonnescheint', 'windig', 'bewoelkt'];
  // deux temps qu'il fait qui peuvent se voir sur la même image : jamais proposés ensemble
  var FLOU = [['kalt', 'schneit'], ['warm', 'sonnescheint'], ['bewoelkt', 'regnet'], ['bewoelkt', 'schneit'], ['bewoelkt', 'windig'], ['hallo', 'gutentag'], ['danke', 'bitte'], ['ja', 'danke'], ['ja', 'bitte'], ['ja', 'hallo'], ['ja', 'gutentag'], ['nein', 'tschuess'], ['oma', 'mutter'], ['regen', 'regenschirm'], ['schirm', 'regenschirm']];
  function flou(a, b) { return FLOU.some(function (f) { return (f[0] === a && f[1] === b) || (f[0] === b && f[1] === a); }); }

  // ═════════ les gares ═════════
  // lots : deux paquets de cartes à découvrir ; jeux : les activités possibles après chaque paquet
  var GARES = {
    4: [
      { id: 'lisiere', nom: 'La lisière', sujet: 'Bonjour, merci, au revoir', de: 'Hallo!', pool: 'salut', par: 4, jeux: [['situation', 'repondre'], ['situation', 'repondre']] },
      { id: 'foret', nom: 'La grande forêt', sujet: 'Les animaux de la forêt', de: 'Im Wald', pool: ['fuchs', 'hase', 'igel', 'baer', 'eule', 'frosch', 'eichhoernchen', 'maus'], par: 4, jeux: [['charger', 'cache'], ['charger', 'cache', 'tunnel']] },
      { id: 'village', nom: 'Le village', sujet: 'Les couleurs', de: 'Im Dorf', pool: 'couleurs', par: 4, jeux: [['peindre', 'cache', 'charger'], ['peindre', 'cache', 'tunnel']] },
      { id: 'horloge', nom: 'La grand-place', sujet: 'Compter jusqu’à 5', de: 'Eins, zwei, drei', fixe: [['n1', 'n2', 'n3'], ['n4', 'n5']], jeux: [['compter', 'ordre', 'charger'], ['compter', 'ordre', 'charger']] },
      { id: 'marche', nom: 'Le marché', sujet: 'Les fruits', de: 'Auf dem Markt', pool: 'fruits', par: 4, jeux: [['charger', 'cache', 'compter'], ['charger', 'tunnel', 'compter', 'cache']] },
      { id: 'alpage', nom: 'L’alpage', sujet: 'Les animaux de la ferme', de: 'Auf der Alm', pool: 'ferme', par: 4, jeux: [['cache', 'charger', 'tunnel'], ['cache', 'charger', 'tunnel']] },
      { id: 'sommet', nom: 'La montagne', sujet: 'Le corps', de: 'Auf dem Berg', pool: 'corps', par: 4, jeux: [['pantin', 'charger'], ['pantin', 'charger', 'cache']] },
      { id: 'viaduc', nom: 'Le grand pont', sujet: 'Compter jusqu’à 10', de: 'Bis zehn', fixe: [['n6', 'n7', 'n8'], ['n9', 'n10']], jeux: [['compter', 'ordre', 'charger'], ['compter', 'ordre', 'charger']] },
      { id: 'lac', nom: 'Le lac', sujet: 'La fête de tous les mots', de: 'Am See', pool: 'fete', par: 3, tout: true, jeux: [['charger', 'tunnel', 'peindre', 'compter'], ['repondre', 'cache', 'pantin', 'ordre', 'tunnel']] }],
    7: [
      { id: 'lisiere', nom: 'La lisière', sujet: 'Se présenter', de: 'Guten Tag!', fixe: [['gutentag', 'hallo', 'l_nom', 'l_cava'], ['l_age', 'l_pays', 'danke', 'tschuess']], jeux: [['sens', 'reponse', 'phrase'], ['dialogue', 'phrase', 'reponse', 'dialogue']] },
      { id: 'foret', nom: 'La grande forêt', sujet: 'der, die, das', de: 'Im Wald', fixe: [['r_genre', 'fuchs', 'eule', 'reh', 'igel'], ['r_majuscule', 'maus', 'eichhoernchen', 'baer', 'biene', 'pferd']], jeux: [['trier', 'etiquettes', 'trier'], ['majuscule', 'trier', 'etiquettes']] },
      { id: 'village', nom: 'Le village', sujet: 'La famille', de: 'Meine Familie', fixe: [['mutter', 'vater', 'schwester', 'bruder'], ['oma', 'opa', 'baby', 'r_mein']], jeux: [['etiquettes', 'sens', 'trier'], ['mein', 'etiquettes', 'majuscule', 'trier']] },
      { id: 'horloge', nom: 'La grand-place', sujet: 'Compter jusqu’à 100', de: 'Bis hundert', fixe: [['r_nb5', 'r_nb10', 'r_nb12', 'r_nb19'], ['r_diz1', 'r_diz2', 'r_unite']], jeux: [['nblire', 'nbecoute'], ['nbassembler', 'nblire', 'nbecoute']] },
      { id: 'marche', nom: 'Le marché', sujet: 'Faire des achats', de: 'Auf dem Markt', fixe: [['apfel', 'birne', 'banane', 'kirsche', 'l_veux'], ['bitte', 'orange', 'l_prix', 'hierbitte']], jeux: [['pluriel', 'panier', 'phrase'], ['panier', 'prix', 'dialogue', 'phrase']] },
      { id: 'alpage', nom: 'L’alpage', sujet: 'Les sons de l’allemand', de: 'Ei, ie, eu …', fixe: [['s_ei', 's_ie', 's_eu', 's_sch'], ['s_ch', 's_ss', 's_ue', 's_oe', 's_ae']], jeux: [['sontrou', 'sonlit', 'ecoute'], ['sontrou', 'sonlit', 'ecoute']] },
      { id: 'sommet', nom: 'La montagne', sujet: 'Les jours et la météo', de: 'Wie ist das Wetter?', fixe: [['l_jours1', 'l_jours2', 'l_quand'], ['sonnescheint', 'regnet', 'schneit', 'windig', 'kalt', 'warm', 'bewoelkt']], jeux: [['semaine', 'demain'], ['fenetre', 'meteo', 'fenetre', 'phrase']] },
      { id: 'viaduc', nom: 'Le grand pont', sujet: 'Les mots-wagons', de: 'Hand + Schuh', fixe: [['r_compose', 'c_handschuh', 'c_schneemann', 'c_regenschirm', 'c_haustuer'], ['c_baumhaus', 'c_eisbaer', 'c_apfelsaft', 'c_fussball', 'c_zahnbuerste', 'c_handtasche']], jeux: [['composer', 'etiquettes', 'composer'], ['composer', 'trier', 'composer', 'majuscule']] },
      { id: 'lac', nom: 'Le lac', sujet: 'Poser des questions', de: 'Wer? Wo? Wann?', fixe: [['l_wer', 'l_was', 'l_wo'], ['l_wann', 'l_wie', 'l_wohnen']], jeux: [['interro', 'question', 'phrase'], ['dialogue', 'interro', 'question', 'dialogue', 'phrase']] }]
  };
  var QUESTIONS = { 4: [3, 4], 7: [4, 5] };

  // ═════════ le hasard (remplaçable par verifier.js) ═════════
  var J = { rand: Math.random };
  function alea(n) { return Math.floor(J.rand() * n); }
  function melange(t) { var a = t.slice(), k, j, x; for (k = a.length - 1; k > 0; k--) { j = alea(k + 1); x = a[k]; a[k] = a[j]; a[j] = x; } return a; }
  function unParmi(t) { return t[alea(t.length)]; }
  function dans(l, x) { return l.indexOf(x) >= 0; }
  function sans(l, ex) { return l.filter(function (x) { return !dans(ex, x); }); }

  // ═════════ petits textes ═════════
  function complet(id) { var m = M[id]; return m.nom ? m.art + ' ' + m.de : m.de; }
  var ARTP = { der: 'dér', die: 'di', das: 'dass' };
  function completPr(id) { var m = M[id]; return m.nom ? ARTP[m.art] + ' ' + m.pr : m.pr; }
  function maj(t) { return t.charAt(0).toUpperCase() + t.slice(1); }
  function un(id, acc) { var a = M[id].art; return a === 'die' ? 'eine' : a === 'der' && acc ? 'einen' : 'ein'; }
  // ce que dit l'habitant pour demander ce mot à un petit
  function demande(id) {
    var m = M[id];
    if (m.nom) return { de: 'Wo ist ' + complet(id) + '?', pr: 'vô ist ' + completPr(id), img: id };
    if (m.couleur) return { de: maj(m.de) + ', bitte!', pr: m.pr + ', BIT-te', img: id };
    if (m.n) return { de: maj(m.de) + ', bitte!', pr: m.pr + ', BIT-te', img: id };
    return { de: m.de, pr: m.pr, img: id };
  }
  function voici(id) { return M[id].nom ? 'Hier ist ' + complet(id) + '!' : M[id].phrase ? M[id].de : maj(M[id].de) + '!'; }
  function pourquoiGenre(id) {
    var m = M[id], de = m.de;
    if (COMPOSE[id]) { var d = COMPOSE[id][1]; return 'Le dernier wagon commande : {' + complet(d) + '}, donc {' + complet(id) + '}.'; }
    if (/chen$/.test(de)) return 'Un mot qui finit par « ‑chen » prend toujours {das} : {' + complet(id) + '}.';
    if (m.art === 'die' && /e$/.test(de)) return 'Beaucoup de noms qui finissent par « ‑e » prennent {die} : {' + complet(id) + '}.';
    if (m.th === 'famille' && m.art !== 'das') return 'C’est ' + (m.art === 'die' ? 'une femme ou une fille : {die}' : 'un homme ou un garçon : {der}') + '. {' + complet(id) + '}.';
    return 'On apprend le nom avec son petit mot : {' + complet(id) + '}.';
  }

  // ═════════ la fabrique de questions ═════════
  // c = { age, lot : mots du paquet qu'on vient de voir, avant : ceux du paquet d'avant dans la même gare, vus : tous les mots déjà présentés, poids(id) }
  function tire(c, pool, n) {
    var p = pool.slice(), out = [], w, tot, r, k;
    while (out.length < n && p.length) {
      tot = 0; w = p.map(function (id) { var x = c.poids ? c.poids(id) : 1; tot += x; return x; }); r = J.rand() * tot;
      for (k = 0; k < p.length - 1; k++) { r -= w[k]; if (r <= 0) break; }
      out.push(p.splice(k, 1)[0]);
    }
    return out;
  }
  function famille(id) { var t = M[id].th; return t === 'ferme' ? 'foret' : t === 'sons' || t === 'fete' || t === 'morceaux' || t === 'composes' ? 'choses' : t; }
  function intrus(c, id, n, garde) {     // des mots déjà vus, du même genre d'abord, jamais confondables avec la bonne réponse
    var l = c.vus.filter(function (x) { return M[x] && x !== id && !flou(x, id) && (!garde || garde(x)); });
    var proches = melange(l.filter(function (x) { return famille(x) === famille(id); })), loin = melange(l.filter(function (x) { return famille(x) !== famille(id); }));
    return proches.concat(loin).slice(0, n);
  }
  function image(x) { var m = M[x]; return m.nom || m.couleur || (m.n && m.n <= 10); }
  function cible(c, garde) {             // le mot à demander : un mot du paquet, ou parfois un ancien mot manqué
    var f = function (x) { return M[x] && garde(x); }, l = c.lot.filter(f), rates = c.vus.filter(function (x) { return f(x) && c.poids && c.poids(x) >= 4 && !dans(l, x); });
    if (rates.length && J.rand() < 0.35) return tire(c, rates, 1)[0];
    if (c.avant && J.rand() < 0.25) { var a = c.avant.filter(f); if (a.length) l = l.concat(a); }
    if (c.dernier && l.length > 1) l = sans(l, c.dernier);
    if (!l.length) l = c.vus.filter(f);
    return l.length ? tire(c, l, 1)[0] : null;
  }
  function nb(c) { return c.age === 3 ? 2 : c.age === 4 ? (c.avant ? 4 : 3) : 3; }
  function opt(id) { return { id: id, img: id }; }
  function nom(x) { return !!M[x].nom; }

  var F = {};
  // ----- 4 ans -----
  function trouve(type, consigne, c, garde) {
    var id = cible(c, garde || image); if (!id) return null; var a = intrus(c, id, nb(c) - 1, garde || image); if (a.length < Math.min(2, nb(c) - 1)) return null;
    return { type: type, consigne: consigne, bulle: demande(id), bonne: id, opts: melange([id].concat(a)).map(opt), mots: [id], bravo: voici(id) };
  }
  F.charger = function (c) { return trouve('charger', 'Écoute, et mets la bonne image dans le wagon !', c); };
  F.cache = function (c) { return trouve('cache', 'Qui se cache ? Écoute et touche !', c, function (x) { return M[x].nom || M[x].couleur; }); };
  F.situation = function (c) { return trouve('situation', 'Écoute ! Quelle image va avec ?', c, function (x) { return M[x].th === 'salut'; }); };
  F.repondre = function (c) {
    var q = trouve('repondre', 'Que dit-on ici ? Écoute les bulles, puis choisis !', c, function (x) { return M[x].th === 'salut'; }); if (!q) return null;
    if (q.opts.length > 3) q.opts = melange([opt(q.bonne)].concat(q.opts.filter(function (o) { return o.id !== q.bonne; }).slice(0, 2)));
    q.scene = q.bonne; q.bulle = null; return q;
  };
  F.peindre = function (c) { var q = trouve('peindre', 'De quelle couleur, le wagon ? Prends le bon pot !', c, function (x) { return !!M[x].couleur; }); return q; };
  F.tunnel = function (c) {
    var ok = function (x) { return M[x].nom || M[x].couleur; }, id = cible(c, ok); if (!id) return null;
    var a = intrus(c, id, 99, function (x) { return ok(x) && famille(x) === famille(id); }); if (a.length < 4) return null;
    var reste = a.slice(0, 2), qui = famille(id) === 'foret';
    return { type: 'tunnel', consigne: 'Regarde bien le train ! Après le tunnel, il manque quelque chose.', bulle: { de: qui ? 'Wer fehlt?' : 'Was fehlt?', pr: (qui ? 'VÉR' : 'VASS') + ' FÉLT', fr: qui ? 'Qui manque ?' : 'Qu’est-ce qui manque ?', libre: true }, montre: melange([id].concat(reste)), bonne: id, opts: melange([id, a[2], a[3]]).map(opt), mots: [id], bravo: voici(id) };
  };
  F.compter = function (c) {
    var id = cible(c, function (x) { return M[x].n >= 2 && M[x].n <= 10; }); if (!id) return null;
    var o = c.vus.filter(function (x) { return M[x] && (M[x].th === 'fruits' || M[x].th === 'foret' || M[x].th === 'ferme'); });
    return { type: 'compter', consigne: 'Charge le bon nombre, puis tire la cloche !', bulle: demande(id), n: M[id].n, objet: o.length ? unParmi(o) : 'apfel', total: Math.min(12, M[id].n + 2), mots: [id], bravo: voici(id) };
  };
  F.ordre = function (c) {
    var l = c.vus.filter(function (x) { return M[x] && M[x].n <= 10; }).map(function (x) { return M[x].n; }).sort(function (a, b) { return a - b; }), max = l[l.length - 1]; if (l.length < 3) return null;
    var n = Math.min(5, l.length), de = max > 5 && c.age === 4 ? Math.max(1, max - n + 1) : 1, s = []; for (var k = 0; k < n; k++) s.push(nid(de + k));
    return { type: 'ordre', consigne: 'Accroche les wagons dans l’ordre, en comptant !', bulle: { de: maj(s.map(function (x) { return M[x].de; }).join(', ')) + '!', pr: s.map(function (x) { return M[x].pr; }).join(', '), libre: true }, suite: s, tuiles: melange2(s), mots: s, bravo: maj(M[s[n - 1]].de) + '!' };
  };
  function melange2(s) { var m, k = 0; do { m = melange(s); } while (m.join() === s.join() && k++ < 20); return m; }
  var PIECES = ['nase', 'mund', 'auge', 'ohr', 'hand', 'fuss'];
  F.pantin = function (c) {
    var l = sans(PIECES, []).filter(function (x) { return dans(c.vus, x); }); if (l.length < 3) return null;
    var ordre = tire(c, l, Math.min(4, l.length));
    return { type: 'pantin', consigne: 'Répare le bonhomme de bois : pose la bonne pièce !', pieces: melange(ordre), ordre: ordre, mots: ordre, bravo: 'Danke!' };
  };
  // ----- 7 ans -----
  F.sens = function (c) {
    var id = cible(c, function (x) { return M[x].phrase || M[x].nom; }); if (!id) return null; var a = intrus(c, id, 2, function (x) { return !!M[x].phrase === !!M[id].phrase; }); if (a.length < 2) return null;
    return { type: 'sens', consigne: 'Que veut dire cette phrase ?'.replace('cette phrase', M[id].phrase ? 'cette phrase' : 'ce mot'), bulle: { de: complet(id), pr: completPr(id) }, bonne: id, opts: melange([id].concat(a)).map(function (x) { return { id: x, fr: M[x].fr }; }), mots: [id], apres: '{' + complet(id) + '} : ' + M[id].fr.replace(/\.$/, '') + (/[!?]$/.test(M[id].fr) ? '' : '.') };
  };
  function repliquesVues(c) { return REPLIQUES.filter(function (r) { return dans(c.vus, r.q) && dans(c.vus, r.r); }); }
  F.reponse = function (c) {
    var l = repliquesVues(c), l2 = l.filter(function (r) { return dans(c.lot, r.r); }), r = unParmi(l2.length ? l2 : l); if (!r) return null;
    var a = melange(sans(c.vus.filter(function (x) { return M[x] && M[x].phrase && x !== r.r && x !== r.q && !/\?$/.test(M[x].de); }), r.sauf)).slice(0, 2); if (a.length < 2) return null;
    return { type: 'reponse', consigne: 'Choisis la réponse qui convient !', bulle: { de: M[r.q].de, pr: M[r.q].pr }, question: r.q, bonne: r.r, opts: melange([r.r].concat(a)).map(function (x) { return { id: x, de: M[x].de }; }), mots: [r.r, r.q], apres: '{' + M[r.q].de + '} ' + M[r.q].fr + ' On répond : {' + M[r.r].de + '} ' + M[r.r].fr };
  };
  F.question = function (c) {
    var l = repliquesVues(c).filter(function (r) { return /\?$/.test(M[r.q].de); }), l2 = l.filter(function (r) { return dans(c.lot, r.q); }), r = unParmi(l2.length ? l2 : l); if (!r) return null;
    var autres = melange(l.filter(function (x) { return x !== r && !dans(x.sauf, r.r) && !dans(r.sauf, x.r); })).slice(0, 2); if (autres.length < 2) return null;
    return { type: 'question', consigne: 'Voici la réponse. Quelle était la question ?', bulle: { de: M[r.r].de, pr: M[r.r].pr }, bonne: r.q, opts: melange([r].concat(autres)).map(function (x) { return { id: x.q, de: M[x.q].de }; }), mots: [r.q, r.r], apres: '{' + M[r.q].de + '} ' + M[r.q].fr + ' {' + M[r.r].de + '} ' + M[r.r].fr };
  };
  F.phrase = function (c) {
    var id = cible(c, function (x) { return dans(PHRASES, x); }); if (!id) return null; var s = M[id].de.split(' ');
    return { type: 'phrase', consigne: 'Accroche les wagons pour écrire la phrase !', modele: M[id].fr, bulle: { de: M[id].de, pr: M[id].pr, cache: true }, phrase: id, suite: s, tuiles: melange2(s), mots: [id], bravo: M[id].de };
  };
  F.dialogue = function (c) {
    var l = DIALOGUES.filter(function (d) { return d.every(function (x) { return dans(c.vus, x[1]); }); }), l2 = l.filter(function (d) { return d.some(function (x) { return x[0] === 'e' && dans(c.lot, x[1]); }); }), d = unParmi(l2.length ? l2 : l); if (!d) return null;
    var lignes = d.map(function (x, k) {
      if (x[0] === 'h') return { qui: 'h', id: x[1] };
      var veutQ = /\?$/.test(M[x[1]].de), a = c.vus.filter(function (y) { return M[y] && M[y].phrase && y !== x[1] && !dans(x[2], y) && !d.some(function (z) { return z[1] === y; }); });
      var pareil = melange(a.filter(function (y) { return /\?$/.test(M[y].de) === veutQ; })), autre = melange(a.filter(function (y) { return /\?$/.test(M[y].de) !== veutQ; }));
      return { qui: 'e', id: x[1], opts: melange([x[1]].concat(pareil.concat(autre).slice(0, 2))).map(function (y) { return { id: y, de: M[y].de }; }) };
    });
    if (lignes.some(function (x) { return x.opts && x.opts.length < 3; })) return null;
    return { type: 'dialogue', consigne: 'Complète le dialogue !', lignes: lignes, mots: lignes.map(function (x) { return x.id; }) };
  };
  function trier(c, consigne, bacs, bac, garde, type) {
    var l = c.lot.filter(function (x) { return M[x] && garde(x); }), plus = c.vus.filter(function (x) { return M[x] && garde(x) && !dans(l, x); });
    var out = [], tous = tire(c, l, 9).concat(tire(c, plus, 9)); bacs.forEach(function (b) { var x = tous.filter(function (y) { return bac(y) === b; })[0]; if (x) out.push(x); });
    out = out.concat(sans(tous, out)).slice(0, 4); if (out.length < 3) return null; var servis = bacs.filter(function (b) { return out.some(function (x) { return bac(x) === b; }); }); if (servis.length < 2) return null;
    return { type: type, consigne: consigne, bacs: bacs, objets: melange(out).map(function (x) { return { id: x, bac: bac(x) }; }), mots: out };
  }
  F.trier = function (c) { return trier(c, 'Dans quel wagon va ce mot ?', ['der', 'die', 'das'], function (x) { return M[x].art; }, function (x) { return M[x].nom && M[x].th !== 'jours'; }, 'trier'); };
  F.mein = function (c) { return trier(c, 'Mon ou ma ? Choisis le bon wagon !', ['mein', 'meine'], function (x) { return M[x].art === 'die' ? 'meine' : 'mein'; }, function (x) { return M[x].th === 'famille'; }, 'mein'); };
  F.etiquettes = function (c) {
    var ok = function (x) { return M[x] && M[x].nom && M[x].th !== 'jours'; }, l = tire(c, c.lot.filter(ok), 4), k; if (l.length < 4) l = l.concat(tire(c, sans(c.vus.filter(ok), l), 4 - l.length)); if (l.length < 3) return null;
    for (k = l.length - 1; k > 0; k--) if (l.slice(0, k).some(function (x) { return flou(x, l[k]); })) l.splice(k, 1); if (l.length < 3) return null;
    return { type: 'etiquettes', consigne: 'Colle chaque étiquette sur la bonne image !', objets: melange(l), cibles: melange(l), mots: l };
  };
  F.majuscule = function (c) {
    var ok = function (x) { return M[x].nom && M[x].th !== 'jours'; }, id = cible(c, ok); if (!id) return null; var b = intrus(c, id, 1, ok)[0], m = M[id], minus = m.de.charAt(0).toLowerCase() + m.de.slice(1), p;
    p = unParmi([['Das', 'ist', m.art, '*.'], ['Wo', 'ist', m.art, '*?'], [maj(m.art), '*', 'ist', 'da.'], ['Hier', 'ist', m.art, '*.']].concat(b ? [[maj(m.art), '*', 'und', M[b].art, M[b].de, 'sind', 'da.'], [maj(M[b].art), M[b].de, 'und', m.art, '*', 'sind', 'da.']] : []));
    var i0 = -1, t = p.map(function (x, k) { if (x.charAt(0) === '*') { i0 = k; return minus + x.slice(1); } return x; }), juste = p.map(function (x) { return x.charAt(0) === '*' ? m.de + x.slice(1) : x; }).join(' ');
    return { type: 'majuscule', consigne: 'Un nom a perdu sa majuscule. Touche‑le !', mots: [id], tokens: t, bonne: i0, juste: juste, apres: '{' + complet(id) + '}, ' + m.fr + ', est un nom. En allemand, tous les noms prennent une majuscule.' };
  };
  // les nombres : tous les morceaux (unité, « und », dizaine) ont été présentés
  function nbDispo(c) { var l = [], n; for (n = 1; n <= 100; n++) if (n <= 20 || n % 10 === 0 ? dans(c.vus, nid(n)) : dans(c.vus, 'r_unite') && dans(c.vus, nid(n % 10)) && dans(c.vus, nid(n - n % 10))) l.push(n); return l; }
  function motsNb(n) { return n <= 20 || n % 10 === 0 ? [nid(n)] : [nid(n % 10), nid(n - n % 10), 'r_unite']; }
  function nbVoisins(n, l) {
    var u = n % 10, d = (n - u) / 10, v = [];
    if (n > 20 && u) { v = [u * 10 + d, d * 10 + (u + 1) % 10, ((d % 9) + 1) * 10 + u, n + 10]; } else if (n > 20) v = [n / 10, n / 10 + 10, n + 10, n - 10]; else v = [n - 10, (n - 10) * 10, n + 1, n - 1, n + 2];
    return melange(v.filter(function (x, k) { return x !== n && x > 0 && dans(l, x) && v.indexOf(x) === k; }));
  }
  function nbq(type, consigne, c, cache) {
    var l = nbDispo(c), gros = l.filter(function (n) { return n > 20 && n % 10; }), p = gros.length && J.rand() < 0.75 ? gros : l.filter(function (n) { return n > 10; }); if (!p.length) return null;
    var n = unParmi(p), a = nbVoisins(n, l), k, premier = n > 20 && n % 10 ? (n % 10) * 10 + (n - n % 10) / 10 : 0;
    a = a.slice(); if (premier && dans(a, premier)) a = [premier].concat(sans(a, [premier])); a = a.slice(0, 3); for (k = 0; a.length < 3 && k < 50; k++) { var x = unParmi(l); if (x !== n && !dans(a, x)) a.push(x); }
    return { type: type, consigne: consigne, bulle: { de: nombre(n), pr: nombrePr(n), cache: cache }, bonne: n, opts: melange([n].concat(a)).map(function (y) { return { id: y, nb: y }; }), mots: motsNb(n), apres: explique(n) };
  }
  function explique(n) {
    if (n === 100) return '100, c’est {hundert}.'; if (n % 10 === 0 && n > 10) return n + ', c’est {' + nombre(n) + '}.'; if (n < 20) return n > 12 ? n + ', c’est {' + U[n - 10] + '} et {zehn} : {' + nombre(n) + '}.' : n + ', c’est {' + nombre(n) + '}.';
    var m = morceaux(n); return 'L’unité d’abord : {' + m[0] + '}, puis {und}, puis {' + m[2] + '}. ' + n + ', c’est {' + nombre(n) + '}.';
  }
  F.nblire = function (c) { return nbq('nblire', 'Lis le mot : quel est ce nombre ?', c, false); };
  F.nbecoute = function (c) { return nbq('nbecoute', 'Écoute bien : quel est ce nombre ?', c, true); };
  F.nbassembler = function (c) {
    var l = nbDispo(c).filter(function (n) { return n > 20 && n % 10; }); if (!l.length) return null; var n = unParmi(l), u = n % 10, d = (n - u) / 10, s = morceaux(n), faux = [];
    if (d >= 2 && d !== u) faux.push(U[d]); if (u >= 2 && u !== d && dans(c.vus, nid(u * 10))) faux.push(DIZ[u * 10]); while (faux.length < 2) { var x = DIZ[(2 + alea(8)) * 10]; if (x !== s[2] && !dans(faux, x)) faux.push(x); }
    return { type: 'nbassembler', consigne: 'Accroche les wagons pour écrire ce nombre !', grand: String(n), n: n, bulle: { de: nombre(n), pr: nombrePr(n), cache: true }, suite: s, tuiles: melange(s.concat(faux)), mots: motsNb(n), colle: true, bravo: nombre(n), apres: explique(n) };
  };
  // le marché
  var FRUITS7 = ['apfel', 'birne', 'banane', 'kirsche', 'orange'];
  function plur(n, id, acc) { return n === 1 ? un(id, acc) + ' ' + M[id].de : nombre(n) + ' ' + M[id].pl; }
  F.pluriel = function (c) {
    var l = FRUITS7.filter(function (x) { return dans(c.vus, x); }); if (l.length < 2) return null; var id = tire(c, l, 1)[0], n = 2 + alea(4), b = unParmi(sans(l, [id])), m = n === 5 ? 3 : n + 1;
    return { type: 'pluriel', consigne: 'Combien y en a-t-il ? Choisis la bonne étiquette !', compte: [n, id], bonne: n + id, opts: melange([{ id: n + id, de: plur(n, id) }, { id: '1' + id, de: plur(1, id) }, { id: m + id, de: plur(m, id) }, { id: n + b, de: plur(n, b) }]), mots: [id, nid(n), nid(m), b], apres: 'Un seul : {' + un(id) + ' ' + M[id].de + '}. Plusieurs : {' + plur(n, id) + '}.' + (/[äöü]/i.test(M[id].pl) && !/[äöü]/i.test(M[id].de) ? ' Au pluriel, le A met ses deux points !' : '') };
  };
  F.panier = function (c) {
    var l = FRUITS7.filter(function (x) { return dans(c.vus, x); }); if (l.length < 3) return null; var t = tire(c, l, 2), n1 = 2 + alea(3), n2 = 1 + alea(3), prix;
    prix = 'Ich möchte ' + plur(n1, t[0], true) + ' und ' + plur(n2, t[1], true) + ', bitte.';
    var pp = function (n, id) { return n === 1 ? (un(id, true) === 'einen' ? 'AÏ-nenn ' : 'AÏ-ne ') + M[id].pr : UP[n] + ' ' + PLP[id]; };
    var com = {}; com[t[0]] = n1; com[t[1]] = n2;
    return { type: 'panier', consigne: 'Remplis le panier du client, puis tire la cloche !', bulle: { de: prix, pr: 'içh MEUÇH-te ' + pp(n1, t[0]) + ' ount ' + pp(n2, t[1]) + ', BIT-te' }, commande: com, rayon: melange(l), mots: t.concat([nid(n1), nid(n2), 'moechteapfel']), bravo: 'Danke!' };
  };
  var PLP = { apfel: 'ÈP-fel', birne: 'BIR-nenn', banane: 'ba-NÂ-nenn', kirsche: 'KIR-chenn', orange: 'o-RAN-jenn' };
  F.prix = function (c) {
    var l = nbDispo(c).filter(function (n) { return n > 1 && n < 60; }); if (l.length < 6 || !dans(c.vus, 'kostetzwei')) return null; var q = null, k = 0, n, a; while (k++ < 30) { n = unParmi(l); a = nbVoisins(n, l).slice(0, 2); if (a.length === 2) { q = 1; break; } } if (!q) return null;
    return { type: 'prix', consigne: 'Quel est le bon prix ?', bulle: { de: 'Das kostet ' + nombre(n) + ' Euro.', pr: 'dass KOSS-tet ' + nombrePr(n) + ' OÏ-ro' }, bonne: n, opts: melange([n].concat(a)).map(function (y) { return { id: y, nb: y, euro: true }; }), mots: motsNb(n).concat('kostetzwei'), apres: explique(n) };
  };
  // les sons
  function grapheme(k, haut) { return haut ? maj(SONS[k].gr) : SONS[k].gr; }
  F.sontrou = function (c) {
    var l = []; Object.keys(SONS).forEach(function (k) { if (dans(c.lot, 's_' + k)) SONS[k].trous.forEach(function (t) { if (dans(c.vus, t[0])) l.push([k, t]); }); });
    if (c.dernier) { var l2 = l.filter(function (x) { return !dans(c.dernier, x[1][0]); }); if (l2.length) l = l2; } if (!l.length) return null;
    var x = l[0], ids = l.map(function (y) { return y[1][0]; }), id = tire(c, ids.filter(function (y, k) { return ids.indexOf(y) === k; }), 1)[0]; x = unParmi(l.filter(function (y) { return y[1][0] === id; }));
    var s = SONS[x[0]], m = M[id], p = x[1][1], o = [x[0]].concat(s.cousins.filter(function (y) { return dans(c.vus, 's_' + y); })); if (o.length < 2) return null;
    if (o.length < 3) { var z = melange(Object.keys(SONS).filter(function (y) { return dans(c.vus, 's_' + y) && !dans(o, y); }))[0]; if (z) o.push(z); }
    return { type: 'sontrou', consigne: 'Écoute : quel morceau manque ?', bulle: { de: complet(id), pr: completPr(id), cache: true }, mot: id, debut: m.de.slice(0, p), fin: m.de.slice(p + s.gr.length), bonne: x[0], opts: melange(o).map(function (y) { return { id: y, de: grapheme(y, p === 0 && y !== 'ss'), muet: true }; }), mots: [id, 's_' + x[0]], apres: '{' + s.gr + '} : ' + s.dit.charAt(0).toLowerCase() + s.dit.slice(1) + ' {' + complet(id) + '}.' };
  };
  F.sonlit = function (c) {
    var l = Object.keys(SONS).filter(function (k) { return dans(c.lot, 's_' + k) && !(c.dernier && dans(c.dernier, 's_' + k)); }); if (!l.length) return null; var k = tire(c, l.map(function (x) { return 's_' + x; }), 1)[0].slice(2), s = SONS[k], a = melange(sans(Object.keys(SONS), [k])); a.sort(function (x, y) { return dans(s.cousins, y) - dans(s.cousins, x); });
    return { type: 'sonlit', consigne: 'Comment se lisent ces lettres ?', grand: s.gr, exemple: s.ex, bonne: k, opts: melange([k].concat(a.slice(0, 2))).map(function (y) { return { id: y, fr: SONS[y].lit }; }), mots: ['s_' + k, s.ex], apres: s.dit + ' {' + complet(s.ex) + '}.' };
  };
  F.ecoute = function (c) {
    var ok = function (x) { return M[x].nom; }, id = cible(c, ok); if (!id) return null; var a = intrus(c, id, 2, function (x) { return ok(x) && M[x].th !== 'composes'; }); if (a.length < 2) return null;
    return { type: 'ecoute', consigne: 'Écoute, puis touche le mot que tu entends !', bulle: { de: M[id].de, pr: M[id].pr, cache: true }, bonne: id, opts: melange([id].concat(a)).map(function (x) { return { id: x, de: M[x].de, muet: true }; }), mots: [id], apres: '{' + complet(id) + '}, ' + M[id].fr + '.' };
  };
  // les jours et le temps qu'il fait
  F.semaine = function (c) {
    var j = TH.jours, d = alea(4), s = j.slice(d, d + 4); if (!s.every(function (x) { return dans(c.vus, x); })) return null;
    return { type: 'semaine', consigne: 'Remets les jours dans l’ordre !', suite: s, tuiles: melange2(s), mots: s, bulle: { de: s.map(function (x) { return M[x].de; }).join(', '), pr: s.map(function (x) { return M[x].pr; }).join(', '), cache: true, ecritCache: true }, bravo: M[s[3]].de + '!' };
  };
  F.demain = function (c) {
    var j = TH.jours, k = alea(7), id = j[(k + 1) % 7], a = melange(sans(j, [id, j[k]])).slice(0, 1).concat(j[(k + 6) % 7]); a = a.filter(function (x, i2) { return a.indexOf(x) === i2; }); if (a.length < 2) a.push(sans(j, [id, j[k]].concat(a))[0]);
    return { type: 'demain', consigne: 'Aujourd’hui… et demain ? Complète !', bulle: { de: 'Heute ist ' + M[j[k]].de + '. Morgen ist …', pr: 'HOÏ-te ist ' + M[j[k]].pr + '. MOR-guenn ist…' }, bonne: id, opts: melange([id].concat(a)).map(function (x) { return { id: x, de: M[x].de }; }), mots: [id, j[k], 'heute', 'morgen'], apres: 'Après ' + M[j[k]].fr + ' vient ' + M[id].fr + ' : {Morgen ist ' + M[id].de + '.}' };
  };
  function sonMeteo(x) { return M[x].th === 'meteo'; }
  F.fenetre = function (c) { var id = cible(c, sonMeteo); if (!id) return null; var a = intrus(c, id, 2, sonMeteo); if (a.length < 2) return null; return { type: 'fenetre', consigne: 'Regarde par la fenêtre du train : quel temps fait-il ?', temps: id, bonne: id, opts: melange([id].concat(a)).map(function (x) { return { id: x, de: M[x].de }; }), mots: [id], apres: '{' + M[id].de + '} ' + M[id].fr }; };
  F.meteo = function (c) { var id = cible(c, sonMeteo); if (!id) return null; var a = intrus(c, id, 3, sonMeteo); if (a.length < 2) return null; return { type: 'meteo', consigne: 'Trouve l’image qui va avec la phrase !', bulle: { de: M[id].de, pr: M[id].pr }, bonne: id, opts: melange([id].concat(a)).map(opt), mots: [id], apres: '{' + M[id].de + '} ' + M[id].fr }; };
  // les mots composés
  F.composer = function (c) {
    var id = cible(c, function (x) { return !!COMPOSE[x]; }); if (!id) return null; var s = COMPOSE[id], l = [];
    c.vus.forEach(function (x) { if (COMPOSE[x] && x !== id) COMPOSE[x].forEach(function (y) { if (!dans(s, y) && !dans(l, y)) l.push(y); }); }); l = melange(l).slice(0, 2);
    return { type: 'composer', consigne: 'Accroche deux wagons pour fabriquer ce mot !', modele: M[id].fr, image: id, compose: id, suite: s, tuiles: melange2(s.concat(l)), mots: [id].concat(s), bravo: complet(id), bulle: { de: complet(id), pr: completPr(id), cache: true }, apres: '{' + complet(s[0]) + '} + {' + complet(s[1]) + '} = {' + complet(id) + '}. ' + (M[s[0]].art !== M[s[1]].art ? 'Le dernier wagon donne l’article !' : 'Un seul mot, une seule majuscule !') };
  };
  // les questions
  F.interro = function (c) {
    var l = TROUS_Q.filter(function (t) { return t.every(function (x) { return dans(c.vus, x); }) && dans(c.lot.concat(c.avant || []), t[0]); }), t = unParmi(l); if (!t) return null; if (c.dernier) { var l2 = l.filter(function (x) { return !dans(c.dernier, x[1]); }); if (l2.length) t = unParmi(l2); }
    var o = melange(TH.interro.filter(function (x) { return x !== t[0] && dans(c.vus, x) && !((x === 'wer' && t[0] === 'was') || (x === 'was' && t[0] === 'wer')); })).slice(0, 3);
    if (o.length < 2) o = o.concat(['ja', 'heute', 'morgen', 'und'].filter(function (x) { return dans(c.vus, x) && !dans(o, x); })).slice(0, 2); if (o.length < 1) return null;
    o = o.filter(function (x, k) { return !(x === 'was' && dans(o, 'wer') && o.indexOf('wer') < k) && !(x === 'wer' && dans(o, 'was') && o.indexOf('was') < k); });
    return { type: 'interro', consigne: 'Quel mot manque dans la question ?', reste: M[t[1]].de.replace(/^\S+/, ''), reponse: t[2], qid: t[1], bonne: t[0], opts: melange([t[0]].concat(o)).map(function (x) { return { id: x, de: maj(M[x].de) }; }), mots: [t[0], t[1], t[2]], apres: '{' + maj(M[t[0]].de) + '} veut dire « ' + M[t[0]].fr + ' ». {' + M[t[1]].de + '} ' + M[t[1]].fr };
  };

  // ═════════ l'aide après une erreur : pourquoi, et le mot redit ═════════
  function aide(q, x, etape) {
    var b = q.bonne;
    switch (q.type) {
      case 'charger': case 'cache': case 'situation': case 'peindre': case 'tunnel':
        return 'Ça, c’est {' + complet(x) + '} : ' + bas(M[x].fr) + '. ' + (q.type === 'tunnel' ? 'Dans le wagon, il manque {' : 'On cherche {') + complet(b) + '}.';
      case 'repondre': return '{' + M[x].de + '} veut dire « ' + bas(M[x].fr) + ' » Ici, il faut dire « ' + bas(M[b].fr) + ' »';
      case 'pantin': return 'Ça, c’est {' + complet(x) + '} : ' + M[x].fr + '. On cherche {' + complet(etape) + '}.';
      case 'compter': return x > q.n ? 'Oh, il y en a trop ! On veut {' + nombre(q.n) + '} : ' + UFR[q.n] + '. Touche le wagon pour en enlever.' : 'Il n’y en a pas encore assez. On veut {' + nombre(q.n) + '} : ' + UFR[q.n] + '.';
      case 'ordre': return 'Ça, c’est {' + M[x].de + '}. Avant, il faut {' + M[etape].de + '}. Compte avec moi !';
      case 'sens': return '« ' + M[x].fr + ' » se dit {' + complet(x) + '}. Relis bien : {' + complet(b) + '}.';
      case 'reponse': return '{' + M[x].de + '} veut dire « ' + M[x].fr + ' » La question était : « ' + M[q.question].fr + ' »';
      case 'question': return '{' + M[x].de + '} veut dire « ' + M[x].fr + ' » La réponse ne va pas avec.';
      case 'dialogue': return '{' + M[x].de + '} veut dire « ' + M[x].fr + ' » Ça ne va pas ici. Relis la ligne d’à côté.';
      case 'phrase': return x === '' ? '' : etape === 0 ? 'Une phrase commence par une majuscule' + (/\?$/.test(q.suite[q.suite.length - 1]) ? ', et une question par son petit mot de question : {' + q.suite[0] + '}.' : ' : {' + q.suite[0] + '}.') : etape === 1 ? (/^(der|die|das)$/i.test(q.suite[0]) && /^[A-ZÄÖÜ]/.test(q.suite[1]) ? 'Après l’article vient son nom : {' + q.suite[0] + ' ' + q.suite[1] + '}.' : q.suite[1] === 'alt' ? 'Pour demander l’âge, ces deux mots restent ensemble : {Wie alt}.' : 'Ici, le verbe vient en deuxième, juste après {' + q.suite[0] + '} : {' + q.suite[1] + '}.') : 'Écoute la phrase, morceau par morceau : {' + M[q.phrase].de + '}';
      case 'trier': return pourquoiGenre(x);
      case 'mein': return M[x].art === 'die' ? 'On dit {' + complet(x) + '}, donc {meine ' + M[x].de + '}.' : 'On dit {' + complet(x) + '}, donc {mein ' + M[x].de + '}.';
      case 'etiquettes': return '{' + complet(x) + '}, c’est ' + M[x].fr + '. Cherche la bonne image.';
      case 'majuscule': return /^(der|die|das)$/i.test(q.tokens[x]) ? 'Celui-là est l’article. Cherche le nom juste après un article.' : x === 0 ? 'Le premier mot a déjà sa majuscule. Cherche un nom : une chose, un animal ou une personne.' : 'Ce n’est pas ce mot-là. Cherche un nom écrit avec une petite lettre : {' + complet(q.mots[0]) + '}.';
      case 'nblire': case 'nbecoute': case 'prix': return x + ', c’est {' + nombre(x) + '}. ' + (b > 20 && b % 10 ? 'On dit l’unité d’abord : {' + morceaux(b).join(' … ') + '}.' : 'Écoute encore : {' + nombre(b) + '}.');
      case 'nbassembler': return etape === 0 ? 'On dit l’unité en premier ! Dans ' + q.n + ', l’unité, c’est ' + q.n % 10 + ' : {' + q.suite[0] + '}.' : etape === 1 ? 'Entre l’unité et la dizaine, on accroche {und}.' : 'Maintenant la dizaine : ' + DFR[q.n - q.n % 10] + ', {' + q.suite[2] + '}.';
      case 'pluriel': return 'Compte les images, et regarde la fin du mot. Il y en a ' + UFR[q.compte[0]] + ' : {' + nombre(q.compte[0]) + '}.';
      case 'panier': var k, t = []; for (k in q.commande) if ((x[k] || 0) !== q.commande[k]) t.push('{' + plur(q.commande[k], k) + '}'); for (k in x) if (x[k] && !q.commande[k]) t.push('pas de {' + M[k].de + '}'); return 'Le client a demandé ' + t.join(' et ') + '. Écoute-le encore !';
      case 'sontrou': return '{' + SONS[x].gr + '} se lit autrement : ' + SONS[x].lit + '. Écoute bien : {' + complet(q.mot) + '}.';
      case 'sonlit': return 'Ça, c’est la lecture de {' + SONS[x].gr + '}. Écoute l’exemple : {' + complet(q.exemple) + '}.';
      case 'ecoute': return 'Ça, c’est {' + M[x].de + '}. Écoute encore : {' + M[b].de + '}.';
      case 'semaine': return etape === 0 ? 'Le premier de ces jours, c’est ' + M[q.suite[0]].fr + ' : {' + M[q.suite[0]].de + '}.' : 'Après ' + M[q.suite[etape - 1]].fr + ' vient ' + M[q.suite[etape]].fr + ' : {' + M[q.suite[etape]].de + '}.';
      case 'demain': return '{' + M[x].de + '}, c’est ' + M[x].fr + '. {Morgen} veut dire « demain » : le jour d’après !';
      case 'fenetre': case 'meteo': return '{' + M[x].de + '} veut dire « ' + M[x].fr + ' »' + (q.type === 'fenetre' ? ' Regarde encore par la fenêtre.' : ' Relis : {' + M[b].de + '}');
      case 'composer': return etape === 0 ? 'On commence par ' + M[q.suite[0]].fr + ' : {' + M[q.suite[0]].de + '}. Le mot principal vient en dernier.' : 'Le dernier wagon dit ce que c’est vraiment : ' + M[q.suite[1]].fr + ', {' + M[q.suite[1]].de + '}.';
      case 'interro': return M[x].th === 'interro' ? '{' + maj(M[x].de) + '} veut dire « ' + M[x].fr + ' ». Regarde la réponse : {' + M[q.reponse].de + '}' : 'Ce n’est pas un mot de question. Regarde la réponse : {' + M[q.reponse].de + '}';
    }
    return 'Essaie encore !';
  }
  function bas(t) { return t.charAt(0).toLowerCase() + t.slice(1); }

  // ═════════ une visite de gare : deux découvertes, et des questions tirées au sort ═════════
  function lots(age, i2, poids) {
    var g = GARES[age][i2]; if (g.fixe) return g.fixe.map(function (l) { return l.slice(); });
    var p = Array.isArray(g.pool) ? g.pool : TH[g.pool], m = melange(p); if (g.pool === 'salut') { var t = [['gutentag', 'hallo'][alea(2)], ['danke', 'bitte'][alea(2)], 'tschuess', 'gutenacht']; m = melange(t).concat(melange(sans(p, t))); }     // le premier paquet : quatre mots qu'on ne peut pas confondre
    if (g.pool === 'corps') { var tt = tire({}, PIECES, 3); m = tt.concat(sans(m, tt)); }     // de quoi réparer le bonhomme dès le premier paquet
    return [m.slice(0, g.par), m.slice(g.par)];
  }
  function montres(cartes) { var l = []; cartes.forEach(function (k) { carte(k).montre.forEach(function (x) { if (!dans(l, x)) l.push(x); }); }); return l; }
  function question(type, c) { var q = F[type](c); if (q) { q.age = c.age; } return q; }
  function fabrique(gare, partie, n, c) {      // n questions variées, pour l'une des deux parties de la gare
    var out = [], sac = [], k, q, essais = 0, sig = {}, pool = gare.jeux[partie];
    if (gare.tout) c.lot = c.lot.concat(tire(c, sans(c.vus, c.lot).filter(function (x) { return M[x]; }), 12));
    while (out.length < n && essais++ < 60) {
      if (!sac.length) sac = melange(pool); k = sac.shift(); if (out.length && out[out.length - 1].type === k && pool.some(function (x) { return x !== k; }) && essais < 40) { sac.push(k); if (sac.every(function (x) { return x === k; })) sac = []; continue; }
      q = question(k, c); if (!q) continue; var s = k + JSON.stringify(q.mots.slice().sort()); if (sig[s] && essais < 45) continue; sig[s] = 1; c.dernier = q.mots; out.push(q);
    }
    return out;
  }

  var A = { MOTS: M, THEMES: TH, HEX: HEX, SONS: SONS, CARTES: CARTES, COMPOSE: COMPOSE, REPLIQUES: REPLIQUES, DIALOGUES: DIALOGUES, TROUS_Q: TROUS_Q, PHRASES: PHRASES, FLOU: FLOU, flou: flou, GARES: GARES, QUESTIONS: QUESTIONS, TYPES: F, J: J, PIECES: PIECES,
    alea: alea, melange: melange, nombre: nombre, nombrePr: nombrePr, morceaux: morceaux, complet: complet, completPr: completPr, demande: demande, voici: voici, un: un, plur: plur, maj: maj, carte: carte, montres: montres, lots: lots, fabrique: fabrique, question: question, aide: aide, pourquoiGenre: pourquoiGenre };
  if (typeof module !== 'undefined' && module.exports) module.exports = A; else racine.Allemand = A;
})(typeof window !== 'undefined' ? window : globalThis);
