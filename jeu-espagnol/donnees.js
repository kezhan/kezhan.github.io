// ¡Hola! La fiesta des mots : tout l'espagnol du jeu (espagnol d'Espagne, relu mot par mot et contrôlé par verifier.js).
// Chaque nom porte son genre (m ou f) et son pluriel ; l'article, « un / una » et l'accord de l'adjectif en sont déduits, jamais écrits à la main.
// La prononciation « à la française » sert quand l'appareil n'a pas de voix espagnole : la syllabe en CAPITALES est celle qu'on appuie,
// « rh » est le son raclé de la jota, « rr » un r bien roulé. Une seule règle, l'accent d'Espagne, comme la voix demandée (es-ES) :
// « ç » = le z, et le c devant e ou i (la langue entre les dents) ; « ss » = le s. En Amérique et en Andalousie, « ç » se dit comme « ss » :
// la fiche « Où parle-t-on espagnol ? » le dit à l'enfant. verifier.js contrôle cette règle lettre par lettre.
(function () {
  'use strict';
  var MOTS = {}, THEMES = {};
  // [id, espagnol, genre, pluriel, français (avec son article), prononciation, autres champs]
  function theme(nom, liste) {
    THEMES[nom] = liste.map(function (l) {
      var m = { id: l[0], es: l[1], g: l[2] || '', pl: l[3] || '', fr: l[4], pron: l[5], theme: nom, img: l[0] }, x = l[6] || {}, k;
      for (k in x) m[k] = x[k];
      MOTS[m.id] = m; return m.id;
    });
  }
  theme('saludos', [
    ['hola', 'hola', '', '', 'bonjour, salut', 'O-la'],
    ['adios', 'adiós', '', '', 'au revoir', 'a-DIOSS'],
    ['gracias', 'gracias', '', '', 'merci', 'GRA-çiass'],
    ['porfavor', 'por favor', '', '', 's’il te plaît', 'por fa-BOR'],
    ['buenosdias', 'buenos días', '', '', 'bonjour (le matin)', 'BOUÉ-noss DI-ass'],
    ['buenasnoches', 'buenas noches', '', '', 'bonne nuit', 'BOUÉ-nass NO-tchèss'],
    ['si', 'sí', '', '', 'oui', 'si'],
    ['no', 'no', '', '', 'non', 'no']
  ]);
  // les couleurs : [.., masculin, .., .., français, prononciation, { f: féminin, pls: pluriel masculin, hex }]
  theme('colores', [
    ['rojo', 'rojo', '', '', 'rouge', 'RRO-rho', { f: 'roja', hex: '#e8423c' }],
    ['azul', 'azul', '', '', 'bleu', 'a-ÇOUL', { f: 'azul', hex: '#3f8fe0' }],
    ['verde', 'verde', '', '', 'vert', 'BÈR-dé', { f: 'verde', hex: '#3fae5a' }],
    ['amarillo', 'amarillo', '', '', 'jaune', 'a-ma-RI-yo', { f: 'amarilla', hex: '#ffd23f' }],
    ['naranja_c', 'naranja', '', '', 'orange', 'na-RANN-rha', { f: 'naranja', hex: '#ff8a1f' }],
    ['rosa', 'rosa', '', '', 'rose', 'RRO-ssa', { f: 'rosa', hex: '#ff7fb6' }],
    ['morado', 'morado', '', '', 'violet', 'mo-RA-do', { f: 'morada', hex: '#8a4fd0' }],
    ['blanco', 'blanco', '', '', 'blanc', 'BLANN-ko', { f: 'blanca', hex: '#ffffff' }],
    ['negro', 'negro', '', '', 'noir', 'NÉ-gro', { f: 'negra', hex: '#3a3644' }],
    ['marron', 'marrón', '', '', 'marron', 'ma-RRONN', { f: 'marrón', hex: '#9a643c' }]
  ]);
  THEMES.colores.forEach(function (id) { MOTS[id].img = 'farol'; MOTS[id].teinte = MOTS[id].hex; });
  var NB = ['uno,OU-no,un', 'dos,doss,deux', 'tres,trèss,trois', 'cuatro,KOUA-tro,quatre', 'cinco,ÇINN-ko,cinq', 'seis,séïss,six', 'siete,SIÉ-té,sept', 'ocho,O-tcho,huit', 'nueve,NOUÉ-bé,neuf', 'diez,dièç,dix',
    'once,ONN-çé,onze', 'doce,DO-çé,douze', 'trece,TRÉ-çé,treize', 'catorce,ka-TOR-çé,quatorze', 'quince,KINN-çé,quinze', 'dieciséis,dié-çi-SSÉÏSS,seize', 'diecisiete,dié-çi-SSIÉ-té,dix-sept', 'dieciocho,dié-çi-O-tcho,dix-huit', 'diecinueve,dié-çi-NOUÉ-bé,dix-neuf', 'veinte,BÉÏNN-té,vingt'];
  theme('numeros', NB.map(function (s, i) { var l = s.split(','); return ['n' + (i + 1), l[0], '', '', l[2], l[1], { n: i + 1 }]; }));
  theme('animales', [
    ['perro', 'perro', 'm', 'perros', 'le chien', 'PÈ-rro'],
    ['gato', 'gato', 'm', 'gatos', 'le chat', 'GA-to'],
    ['caballo', 'caballo', 'm', 'caballos', 'le cheval', 'ka-BA-yo'],
    ['vaca', 'vaca', 'f', 'vacas', 'la vache', 'BA-ka'],
    ['cerdo', 'cerdo', 'm', 'cerdos', 'le cochon', 'ÇÈR-do'],
    ['gallina', 'gallina', 'f', 'gallinas', 'la poule', 'ga-YI-na'],
    ['pato', 'pato', 'm', 'patos', 'le canard', 'PA-to'],
    ['conejo', 'conejo', 'm', 'conejos', 'le lapin', 'ko-NÉ-rho'],
    ['oveja', 'oveja', 'f', 'ovejas', 'la brebis', 'o-BÉ-rha'],
    ['burro', 'burro', 'm', 'burros', 'l’âne', 'BOU-rro'],
    ['pajaro', 'pájaro', 'm', 'pájaros', 'l’oiseau', 'PA-rha-ro'],
    ['pez', 'pez', 'm', 'peces', 'le poisson', 'pèç'],
    ['raton', 'ratón', 'm', 'ratones', 'la souris', 'rra-TONN']
  ]);
  theme('familia', [
    ['mama', 'mamá', 'f', 'mamás', 'maman', 'ma-MA', { nu: 1 }],
    ['papa', 'papá', 'm', 'papás', 'papa', 'pa-PA', { nu: 1 }],
    ['hermano', 'hermano', 'm', 'hermanos', 'le frère', 'èr-MA-no'],
    ['hermana', 'hermana', 'f', 'hermanas', 'la sœur', 'èr-MA-na'],
    ['abuelo', 'abuelo', 'm', 'abuelos', 'le grand-père', 'a-BOUÉ-lo'],
    ['abuela', 'abuela', 'f', 'abuelas', 'la grand-mère', 'a-BOUÉ-la'],
    ['bebe', 'bebé', 'm', 'bebés', 'le bébé', 'bé-BÉ']
  ]);
  theme('frutas', [
    ['manzana', 'manzana', 'f', 'manzanas', 'la pomme', 'mann-ÇA-na'],
    ['platano', 'plátano', 'm', 'plátanos', 'la banane', 'PLA-ta-no'],
    ['naranja', 'naranja', 'f', 'naranjas', 'l’orange', 'na-RANN-rha'],
    ['fresa', 'fresa', 'f', 'fresas', 'la fraise', 'FRÉ-ssa'],
    ['pera', 'pera', 'f', 'peras', 'la poire', 'PÉ-ra'],
    ['limon', 'limón', 'm', 'limones', 'le citron', 'li-MONN'],
    ['sandia', 'sandía', 'f', 'sandías', 'la pastèque', 'sann-DI-a'],
    ['pina', 'piña', 'f', 'piñas', 'l’ananas', 'PI-gna'],
    ['melocoton', 'melocotón', 'm', 'melocotones', 'la pêche', 'mé-lo-ko-TONN'],
    ['uvas', 'uvas', 'f', '', 'le raisin', 'OU-bass', { nb: 'pl', sing: 'uva' }]            // une grappe : « las uvas », toujours au pluriel
  ]);
  theme('comida', [
    ['pan', 'pan', 'm', 'panes', 'le pain', 'pann'],
    ['queso', 'queso', 'm', 'quesos', 'le fromage', 'KÉ-sso'],
    ['leche', 'leche', 'f', '', 'le lait', 'LÉ-tché'],
    ['huevo', 'huevo', 'm', 'huevos', 'l’œuf', 'OUÉ-bo'],
    ['tomate', 'tomate', 'm', 'tomates', 'la tomate', 'to-MA-té'],
    ['agua', 'agua', 'f', '', 'l’eau', 'A-goua', { el: 'el' }],                              // féminin, mais « el agua » : le a du début est appuyé
    ['arroz', 'arroz', 'm', '', 'le riz', 'a-RROÇ'],
    ['pollo', 'pollo', 'm', 'pollos', 'le poulet', 'PO-yo'],
    ['chocolate', 'chocolate', 'm', 'chocolates', 'le chocolat', 'tcho-ko-LA-té'],
    ['zumo', 'zumo', 'm', 'zumos', 'le jus de fruits', 'ÇOU-mo'],
    ['pastel', 'pastel', 'm', 'pasteles', 'le gâteau', 'pass-TÈL'],
    ['helado', 'helado', 'm', 'helados', 'la glace', 'é-LA-do']
  ]);
  // le temps qu'il fait : des phrases toutes faites
  theme('tiempo', [
    ['sol', 'Hace sol.', '', '', 'Il y a du soleil.', 'A-çé sol'],
    ['calor', 'Hace calor.', '', '', 'Il fait chaud.', 'A-çé ka-LOR'],
    ['frio', 'Hace frío.', '', '', 'Il fait froid.', 'A-çé FRI-o'],
    ['viento', 'Hace viento.', '', '', 'Il y a du vent.', 'A-çé BIÈNN-to'],
    ['llueve', 'Llueve.', '', '', 'Il pleut.', 'YOUÉ-bé'],
    ['nieva', 'Nieva.', '', '', 'Il neige.', 'NIÉ-ba'],
    ['nublado', 'Está nublado.', '', '', 'Il y a des nuages.', 'èss-TA nou-BLA-do']
  ]);
  theme('dias', [
    ['lunes', 'lunes', 'm', '', 'lundi', 'LOU-nèss'], ['martes', 'martes', 'm', '', 'mardi', 'MAR-tèss'], ['miercoles', 'miércoles', 'm', '', 'mercredi', 'MIÈR-ko-lèss'], ['jueves', 'jueves', 'm', '', 'jeudi', 'RHOUÉ-bèss'],
    ['viernes', 'viernes', 'm', '', 'vendredi', 'BIÈR-nèss'], ['sabado', 'sábado', 'm', '', 'samedi', 'SA-ba-do'], ['domingo', 'domingo', 'm', '', 'dimanche', 'do-MINN-go']
  ]);
  theme('meses', [
    ['enero', 'enero', 'm', '', 'janvier', 'é-NÉ-ro'], ['febrero', 'febrero', 'm', '', 'février', 'fé-BRÉ-ro'], ['marzo', 'marzo', 'm', '', 'mars', 'MAR-ço'], ['abril', 'abril', 'm', '', 'avril', 'a-BRIL'],
    ['mayo', 'mayo', 'm', '', 'mai', 'MA-yo'], ['junio', 'junio', 'm', '', 'juin', 'RHOU-nio'], ['julio', 'julio', 'm', '', 'juillet', 'RHOU-lio'], ['agosto', 'agosto', 'm', '', 'août', 'a-GOSS-to'],
    ['septiembre', 'septiembre', 'm', '', 'septembre', 'sèp-TIÈMM-bré'], ['octubre', 'octubre', 'm', '', 'octobre', 'ok-TOU-bré'], ['noviembre', 'noviembre', 'm', '', 'novembre', 'no-BIÈMM-bré'], ['diciembre', 'diciembre', 'm', '', 'décembre', 'di-ÇIÈMM-bré']
  ]);
  THEMES.dias.concat(THEMES.meses).forEach(function (id) { MOTS[id].img = ''; });
  // des objets qui changent de couleur, pour accorder l'article, le nom et la couleur
  theme('cosas', [
    ['globo', 'globo', 'm', 'globos', 'le ballon', 'GLO-bo'],
    ['sombrero', 'sombrero', 'm', 'sombreros', 'le chapeau', 'somm-BRÉ-ro'],
    ['flor', 'flor', 'f', 'flores', 'la fleur', 'flor'],
    ['camiseta', 'camiseta', 'f', 'camisetas', 'le tee-shirt', 'ka-mi-SSÉ-ta']
  ]);
  // la lettre ñ
  theme('enie', [
    ['nino', 'niño', 'm', 'niños', 'le petit garçon', 'NI-gno', { img: 'hermano' }],
    ['nina', 'niña', 'f', 'niñas', 'la petite fille', 'NI-gna', { img: 'hermana' }],
    ['arana', 'araña', 'f', 'arañas', 'l’araignée', 'a-RA-gna'],
    ['montana', 'montaña', 'f', 'montañas', 'la montagne', 'monn-TA-gna'],
    ['espana', 'España', 'f', '', 'l’Espagne', 'èss-PA-gna', { img: 'f_es', nu: 1 }],
    ['manana', 'mañana', '', '', 'demain', 'ma-GNA-na', { img: 'buenosdias' }]
  ]);
  // des mots transparents : on les devine sans les avoir appris
  theme('gemelos', [
    ['guitarra', 'guitarra', 'f', 'guitarras', 'la guitare', 'gui-TA-rra'],
    ['elefante', 'elefante', 'm', 'elefantes', 'l’éléphant', 'é-lé-FANN-té'],
    ['tigre', 'tigre', 'm', 'tigres', 'le tigre', 'TI-gré'],
    ['leon', 'león', 'm', 'leones', 'le lion', 'lé-ONN'],
    ['musica', 'música', 'f', '', 'la musique', 'MOU-ssi-ka']
  ]);
  theme('gusto', [['megusta', 'me gusta', '', '', 'j’aime', 'mé GOUSS-ta'], ['nomegusta', 'no me gusta', '', '', 'je n’aime pas', 'no mé GOUSS-ta']]);
  MOTS.mano = { id: 'mano', es: 'mano', g: 'f', pl: 'manos', fr: 'la main', pron: 'MA-no', theme: 'cuerpo', img: 'mano' };      // féminin malgré son o
  THEMES.cuerpo = ['mano'];

  // ----- l'article, le pluriel, l'accord : tout se déduit du genre -----
  function pluriel(m) { return m.nb === 'pl'; }
  function el(m) { return m.el || (pluriel(m) ? (m.g === 'm' ? 'los' : 'las') : (m.g === 'm' ? 'el' : 'la')); }
  function un(m) { return m.g === 'm' ? 'un' : 'una'; }
  function conArt(id) { var m = MOTS[id]; return m.g && !m.nu ? el(m) + ' ' + m.es : m.es; }             // « el perro », « las uvas », « mamá », « hola »
  function conUn(id) { var m = MOTS[id]; return un(m) + ' ' + m.es; }
  var ARTP = { el: 'èl', la: 'la', los: 'loss', las: 'lass', un: 'oun', una: 'OU-na' };
  function pronArt(id) { var m = MOTS[id]; return m.g && !m.nu ? ARTP[el(m)] + ' ' + m.pron : m.pron; }
  function couleur(idCouleur, idNom) { var c = MOTS[idCouleur]; return MOTS[idNom].g === 'f' ? c.f : c.es; }
  function plurielDe(mot) {                 // la règle : voyelle + s ; consonne + es ; z → ces ; l'accent de la dernière syllabe tombe (limón → limones)
    var SANS = { 'á': 'a', 'é': 'e', 'í': 'i', 'ó': 'o', 'ú': 'u' }, d = mot.slice(-1), av = mot.slice(-2, -1);
    if (/[aeiouáéó]$/.test(mot)) return mot + 's';
    if (d === 'z') return mot.slice(0, -1) + 'ces';
    if (/[nsl]/.test(d) && SANS[av]) return mot.slice(0, -2) + SANS[av] + d + 'es';
    return mot + 'es';
  }
  function gusta(id, non) { var m = MOTS[id]; return (non ? 'No me ' : 'Me ') + (pluriel(m) ? 'gustan ' : 'gusta ') + conArt(id) + '.'; }
  function cuesta(id) { var m = MOTS[id]; return '¿Cuánto ' + (pluriel(m) ? 'cuestan ' : 'cuesta ') + conArt(id) + '?'; }
  function precio(id, n) { return (pluriel(MOTS[id]) ? 'Cuestan ' : 'Cuesta ') + MOTS['n' + n].es + ' euros.'; }
  function maj(t) { return t.charAt(0).toUpperCase() + t.slice(1); }
  function varios(id, n) { return MOTS['n' + n].es + ' ' + MOTS[id].pl; }                                   // « tres manzanas » (à partir de deux)
  function pide(id, n, tous) { var m = MOTS[id]; return tous ? maj(m.g === 'm' ? 'los' : 'las') + ' ' + m.pl + ', por favor.' : 'Quiero ' + varios(id, n) + ', por favor.'; }
  function cestaFin(id, n) { return '¡' + maj(varios(id, n)) + '! ¡Gracias!'; }
  function teGusta(id) { return '¿Te ' + (pluriel(MOTS[id]) ? 'gustan ' : 'gusta ') + conArt(id) + '?'; }
  function siGusta(id) { return 'Sí, me ' + (pluriel(MOTS[id]) ? 'gustan ' : 'gusta ') + conArt(id) + '.'; }
  function noGusta(id) { return 'No, no me ' + (pluriel(MOTS[id]) ? 'gustan ' : 'gusta ') + conArt(id) + '.'; }
  function fraseAnimal(id, k) { return (k % 2 ? 'Tengo ' : 'Es ') + conUn(id) + '.'; }
  function acuerdo(idNom, idCouleur) { return conArt(idNom) + ' ' + couleur(idCouleur, idNom); }           // « la flor roja »
  function fraseColor(idNom, idCouleur) { return maj(conArt(idNom)) + ' es ' + couleur(idCouleur, idNom) + '.'; }
  var BRAVOS = ['¡Muy bien!', '¡Bravo!', '¡Genial!', '¡Perfecto!', '¡Sí!'];

  // ----- les petites phrases à remettre en ordre (7 ans) -----
  var FRASES = {
    puerta: [['Me llamo Luz.', 'Je m’appelle Luz.'], ['¿Cómo te llamas?', 'Comment t’appelles-tu ?'], ['¡Muchas gracias!', 'Merci beaucoup !'], ['¡Hasta luego!', 'À tout à l’heure !']],
    loteria: [['Tengo siete años.', 'J’ai sept ans.'], ['¿Cuántos años tienes?', 'Quel âge as-tu ?'], ['Tengo ocho años.', 'J’ai huit ans.']],
    familia: [['Es mi hermano.', 'C’est mon frère.'], ['Tengo una hermana.', 'J’ai une sœur.'], ['Mi abuelo tiene un perro.', 'Mon grand-père a un chien.'], ['Es mi abuela.', 'C’est ma grand-mère.'], ['Mi mamá tiene dos gatos.', 'Ma maman a deux chats.']],
    calendario: [['Hoy es lunes.', 'Aujourd’hui, c’est lundi.'], ['Hoy hace sol.', 'Aujourd’hui, il y a du soleil.'], ['Mañana es domingo.', 'Demain, c’est dimanche.'], ['En enero hace frío.', 'En janvier, il fait froid.'], ['En agosto hace calor.', 'En août, il fait chaud.']],
    mercado: [['Quiero una manzana, por favor.', 'Je veux une pomme, s’il te plaît.'], ['Me gusta el queso.', 'J’aime le fromage.'], ['¿Cuánto cuesta el pan?', 'Combien coûte le pain ?'], ['Quiero un helado, por favor.', 'Je veux une glace, s’il te plaît.'], ['No me gusta el limón.', 'Je n’aime pas le citron.']]
  };
  // ----- les dialogues à remettre en ordre : chaque réplique répond à la précédente, un seul ordre a du sens -----
  var DIALOGOS = {
    nombre: { titre: 'Deux enfants se rencontrent à la fête.', l: [['¡Hola! ¿Cómo te llamas?', 'Bonjour ! Comment t’appelles-tu ?'], ['Me llamo Luz. ¿Y tú?', 'Je m’appelle Luz. Et toi ?'], ['Me llamo Leo.', 'Je m’appelle Leo.'], ['¡Mucho gusto, Leo!', 'Enchantée, Leo !']] },
    edad: { titre: 'On se demande son âge.', l: [['¿Cuántos años tienes?', 'Quel âge as-tu ?'], ['Tengo siete años. ¿Y tú?', 'J’ai sept ans. Et toi ?'], ['Tengo ocho años.', 'J’ai huit ans.']] },
    mercado: { titre: 'Au marché, on achète des pommes.', l: [['¡Buenos días! Quiero tres manzanas, por favor.', 'Bonjour ! Je veux trois pommes, s’il te plaît.'], ['Aquí tienes. ¿Algo más?', 'Voilà. Autre chose ?'], ['No, gracias. ¿Cuánto es?', 'Non, merci. Ça fait combien ?'], ['Son dos euros.', 'Ça fait deux euros.']] },
    tiempo: { titre: 'Quel temps fait-il pour la fête ?', l: [['¿Qué tiempo hace hoy?', 'Quel temps fait-il aujourd’hui ?'], ['Hace sol y hace calor.', 'Il y a du soleil et il fait chaud.'], ['¡Qué bien! Vamos a la fiesta.', 'Chouette ! Allons à la fête.']] },
    fiesta: { titre: 'La fête se termine.', l: [['¿Te gusta la fiesta?', 'Tu aimes la fête ?'], ['¡Sí, me gusta mucho! Gracias.', 'Oui, je l’aime beaucoup ! Merci.'], ['¡De nada! ¡Hasta mañana!', 'De rien ! À demain !']] }
  };
  // ----- ser et tener, à trois personnes -----
  var VERBOS = { ser: { fr: 'être', f: ['soy', 'eres', 'es'] }, tener: { fr: 'avoir', f: ['tengo', 'tienes', 'tiene'] } };
  // [verbe, personne (0 yo, 1 tú, 2 él / ella), avant le trou, après le trou, français]
  var CONJ = [
    ['ser', 0, 'Yo', 'Luz.', 'Je suis Luz.'], ['ser', 1, 'Tú', 'mi amigo.', 'Tu es mon ami.'], ['ser', 2, 'Ella', 'mi hermana.', 'Elle est ma sœur.'], ['ser', 2, 'Él', 'mi abuelo.', 'Il est mon grand-père.'], ['ser', 0, 'Yo', 'una niña.', 'Je suis une petite fille.'], ['ser', 1, 'Tú', 'un niño.', 'Tu es un petit garçon.'],
    ['tener', 0, 'Yo', 'siete años.', 'J’ai sept ans.'], ['tener', 1, 'Tú', 'un perro.', 'Tu as un chien.'], ['tener', 2, 'Él', 'dos hermanos.', 'Il a deux frères.'], ['tener', 2, 'Ella', 'un gato.', 'Elle a un chat.'], ['tener', 0, 'Yo', 'una hermana.', 'J’ai une sœur.'], ['tener', 1, 'Tú', 'ocho años.', 'Tu as huit ans.']
  ];
  // ----- les signes ¿ ¡ : la phrase juste ; le jeu fabrique les deux fautes (signe du début oublié, signes à l'envers) -----
  var SIGNOS = [['¿Cómo te llamas?', 'Comment t’appelles-tu ?'], ['¡Hola!', 'Bonjour !'], ['¿Cuántos años tienes?', 'Quel âge as-tu ?'], ['¡Muchas gracias!', 'Merci beaucoup !'], ['¿Cuánto cuesta?', 'Combien ça coûte ?'], ['¡Feliz cumpleaños!', 'Joyeux anniversaire !'], ['¿Qué tiempo hace?', 'Quel temps fait-il ?'], ['¡Buenas noches!', 'Bonne nuit !']];
  // ----- n ou ñ ? [avant, lettre, après, mot du lexique] -----
  var ENIES = [['ni', 'ñ', 'o', 'nino'], ['pi', 'ñ', 'a', 'pina'], ['ara', 'ñ', 'a', 'arana'], ['monta', 'ñ', 'a', 'montana'], ['Espa', 'ñ', 'a', 'espana'], ['ma', 'ñ', 'ana', 'manana'],
    ['ma', 'n', 'o', 'mano'], ['u', 'n', 'o', 'n1'], ['nara', 'n', 'ja', 'naranja'], ['herma', 'n', 'a', 'hermana'], ['mo', 'n', 'taña', 'montana']];
  // ----- les faux amis : ils ressemblent à un mot français, mais veulent dire autre chose -----
  var FALSOS = [
    { es: 'el gato', pron: 'èl GA-to', vrai: 'le chat', piege: 'le gâteau', note: 'Le gâteau se dit « el pastel ».', img: 'gato' },
    { es: 'el vaso', pron: 'èl BA-sso', vrai: 'le verre', piege: 'le vase', note: 'On boit dans « un vaso ».', img: 'agua' },
    { es: 'largo', pron: 'LAR-go', vrai: 'long', piege: 'large', note: 'Large se dit « ancho ».' },
    { es: 'el nombre', pron: 'èl NOMM-bré', vrai: 'le prénom', piege: 'le nombre', note: 'Un nombre se dit « un número ».' },
    { es: 'subir', pron: 'sou-BIR', vrai: 'monter', piege: 'subir', note: '« Subir al árbol », c’est monter dans l’arbre.' },
    { es: 'salir', pron: 'sa-LIR', vrai: 'sortir', piege: 'salir', note: '« Salir de casa », c’est sortir de la maison.' },
    { es: 'la tabla', pron: 'la TA-bla', vrai: 'la planche', piege: 'la table', note: 'La table se dit « la mesa ».' }
  ];
  // ----- les mots transparents : on voit le mot, on touche son image -----
  var GEMELOS = ['guitarra', 'elefante', 'tigre', 'leon', 'musica', 'chocolate', 'tomate', 'limon'];
  // ----- un peu de culture : [question, bonne réponse, autres réponses, ce qu'on apprend, image] -----
  var CULTURA = [
    { q: 'Dans quel pays se trouve la ville de Madrid ?', bon: 'En Espagne', x: ['Au Mexique', 'En Argentine'], dit: 'Madrid est la capitale de l’Espagne : « España ».', img: 'f_es' },
    { q: 'L’espagnol se parle dans une vingtaine de pays. Sur quel continent y en a-t-il le plus ?', bon: 'En Amérique', x: ['En Asie', 'En Afrique'], dit: 'Mexique, Colombie, Argentine, Pérou, Chili, Cuba… presque tous sont en Amérique.', img: 'f_mx' },
    { q: 'Dans lequel de ces pays parle-t-on espagnol ?', bon: 'En Argentine', x: ['Au Brésil', 'En Italie'], dit: 'En Argentine, on parle espagnol. Au Brésil, juste à côté, on parle portugais.', img: 'f_ar' },
    { q: 'Le 6 janvier, en Espagne, qui apporte des cadeaux aux enfants ?', bon: 'Les Rois mages', x: ['Le lapin de Pâques', 'La petite souris'], dit: '« Los Reyes Magos » passent dans la nuit du 5 au 6 janvier. Le soir du 5, on va les voir défiler.', img: 'gracias' },
    { q: 'En Espagne, aux douze coups de minuit du Nouvel An, on mange douze…', bon: 'grains de raisin', x: ['crêpes', 'bonbons'], dit: '« Las doce uvas » : un grain de raisin à chaque coup de cloche, pour porter chance.', img: 'uvas' },
    { q: 'La tortilla espagnole est une omelette épaisse. Qu’y a-t-il dedans ?', bon: 'Des pommes de terre', x: ['Des fraises', 'Du chocolat'], dit: '« La tortilla de patatas » : des œufs et des pommes de terre. Au Mexique, une tortilla est une galette de maïs.', img: 'huevo' },
    { q: 'La paella vient de la région de Valence. Avec quoi la prépare-t-on ?', bon: 'Avec du riz', x: ['Avec des pâtes', 'Avec du pain'], dit: 'La paella se cuit dans une grande poêle plate : du riz, « el arroz », doré au safran.', img: 'arroz' },
    { q: 'En Espagne, dans quoi trempe-t-on souvent les churros ?', bon: 'Dans du chocolat chaud', x: ['Dans de la soupe', 'Dans du jus d’orange'], dit: '« Churros con chocolate » : un goûter qu’on partage, surtout les matins de fête.', img: 'chocolate' },
    { q: 'À Valence, en mars, pendant les Fallas, que fait-on de grandes sculptures de carton ?', bon: 'On les brûle', x: ['On les mange', 'On les jette à la mer'], dit: 'On les admire pendant plusieurs jours, puis on les brûle la dernière nuit, le 19 mars.', img: 'farol' },
    { q: 'Au Mexique, début novembre, c’est « el Día de Muertos ». Que fait-on ce jour-là ?', bon: 'On pense aux personnes de la famille qui sont mortes', x: ['On fête la fin de l’école', 'On fête l’arrivée de la neige'], dit: 'On décore la maison de fleurs orange, de bougies et de photos, et on partage un repas en pensant à eux.', img: 'flor' },
    { q: 'Au Pérou, en juin, on fête l’Inti Raymi. C’est une très vieille fête…', bon: 'du Soleil', x: ['de la Lune', 'de la pluie'], dit: 'L’Inti Raymi vient du temps des Incas. On le fête à Cuzco, dans les montagnes.', img: 'sol' },
    { q: 'Quel est le pays où le plus de personnes parlent espagnol ?', bon: 'Le Mexique', x: ['L’Espagne', 'Cuba'], dit: 'Au Mexique, plus de cent vingt millions de personnes parlent espagnol : bien plus qu’en Espagne.', img: 'f_mx' }
  ];
  var PAISES = [['f_es', 'España', 'l’Espagne', 'èss-PA-gna'], ['f_mx', 'México', 'le Mexique', 'MÉ-rhi-ko'], ['f_ar', 'Argentina', 'l’Argentine', 'ar-rhènn-TI-na'], ['f_co', 'Colombia', 'la Colombie', 'ko-LOMM-bia'], ['f_pe', 'Perú', 'le Pérou', 'pé-ROU'], ['f_cl', 'Chile', 'le Chili', 'TCHI-lé'], ['f_cu', 'Cuba', 'Cuba', 'KOU-ba']];
  // ----- les fiches : une règle ou une découverte, lue par un grand ou par la voix française -----
  var FICHAS = {
    signos: { titre: 'Deux signes à l’envers', img: '', ex: ['¿Cómo te llamas?', '¡Hola!'], texte: 'En espagnol, une question commence par un point d’interrogation à l’envers, et une exclamation par un point d’exclamation à l’envers. On sait tout de suite sur quel ton lire la phrase.' },
    acuerdo: { titre: 'La couleur s’accorde', img: 'flor', ex: ['el globo rojo', 'la flor roja'], texte: 'La couleur se place après le nom. Avec un nom féminin, les couleurs en « o » prennent un « a ». Les autres ne changent pas : azul, verde, rosa.' },
    articulos: { titre: 'el ou la, un ou una', img: 'perro', ex: ['el perro, un perro', 'la vaca, una vaca'], texte: 'Souvent, les noms en « o » sont masculins et les noms en « a » sont féminins. Mais attention aux surprises : on dit « la mano », la main.' },
    plural: { titre: 'Le pluriel', img: 'pez', ex: ['gato → gatos', 'flor → flores', 'pez → peces'], texte: 'Après une voyelle, on ajoute « s ». Après une consonne, on ajoute « es ». Et le « z » de la fin devient « ces ».' },
    verbos: { titre: 'Être et avoir', img: '', ex: ['yo soy, tú eres, él es', 'yo tengo, tú tienes, ella tiene'], texte: '« Ser », c’est être. « Tener », c’est avoir. Pour dire son âge, on dit comme en français : j’ai sept ans, « tengo siete años ».' },
    mercado: { titre: 'Au marché', img: 'cesta', ex: ['Quiero un melocotón, por favor.', '¿Cuánto cuesta?'], texte: '« Quiero », c’est : je veux. On ajoute toujours « por favor ». Pour le prix : « ¿Cuánto cuesta? », combien ça coûte ?' },
    enie: { titre: 'La lettre ñ', img: 'f_es', ex: ['España, niño, piña'], texte: 'L’espagnol a une lettre de plus que le français : le ñ, un n avec une petite vague. Il se dit « gn », comme dans « montagne ».' },
    acentos: { titre: 'L’accent qui appuie', img: '', ex: ['mamá, limón, pájaro'], texte: 'En espagnol, il n’y a qu’un seul accent, toujours penché dans le même sens. Il montre la syllabe qu’on dit plus fort.' },
    gemelos: { titre: 'Les mots jumeaux', img: 'guitarra', ex: ['la guitarra, el tigre, la música'], texte: 'Beaucoup de mots espagnols ressemblent aux mots français, car les deux langues viennent du latin. Tu peux les deviner sans les avoir appris.' },
    falsos: { titre: 'Les faux amis', img: 'gato', ex: ['el gato = le chat'], texte: 'Attention : quelques mots ressemblent à un mot français, mais veulent dire autre chose. On les appelle les faux amis.' },
    paises: { titre: 'Où parle-t-on espagnol ?', img: 'f_mx', ex: ['España, México, Argentina, Colombia, Perú, Chile, Cuba…'], texte: 'L’espagnol est né en Espagne. Aujourd’hui, on le parle dans une vingtaine de pays, surtout en Amérique. L’accent change un peu : en Espagne, le « z » se dit souvent la langue entre les dents ; en Amérique, il se dit comme un « s ».' },
    fiestas: { titre: 'Chaque pays a ses fêtes', img: 'farol', ex: ['la fiesta = la fête'], texte: 'En Espagne comme en Amérique, chaque ville et chaque village a sa fête : on décore les rues, on fait de la musique et on partage un grand repas.' }
  };
  // ----- la comptine à gestes (originale) -----
  var COMPTINE = [
    { es: '¡Hola, hola! ¿Qué tal?', fr: 'Bonjour, bonjour ! Ça va ?', pron: 'O-la, O-la, ké TAL', geste: 'On agite la main.', img: 'hola', notes: [392, 440, 392, 440, 523, 494, 440] },
    { es: 'Una mano, dos manos,', fr: 'Une main, deux mains,', pron: 'OU-na MA-no, doss MA-noss', geste: 'On montre une main, puis les deux.', img: 'g_manos', notes: [440, 440, 494, 494, 523, 494, 440] },
    { es: '¡palmas, palmas, palmas!', fr: 'tape, tape, tape dans tes mains !', pron: 'PAL-mass, PAL-mass, PAL-mass', geste: 'On tape trois fois dans ses mains.', img: 'g_palmas', notes: [523, 0, 523, 0, 523, 0, 587] },
    { es: 'Manos arriba, manos abajo,', fr: 'Les mains en haut, les mains en bas,', pron: 'MA-noss a-RRI-ba, MA-noss a-BA-rho', geste: 'On lève les mains, puis on les baisse.', img: 'g_arriba', notes: [523, 587, 659, 659, 587, 523, 440] },
    { es: 'doy una vuelta', fr: 'je fais un tour', pron: 'doï OU-na BOUÈL-ta', geste: 'On tourne sur soi-même.', img: 'g_vuelta', notes: [440, 494, 523, 587, 523, 494, 440] },
    { es: '¡y adiós, adiós!', fr: 'et au revoir, au revoir !', pron: 'i a-DIOSS, a-DIOSS', geste: 'On agite la main pour dire au revoir.', img: 'adios', notes: [392, 440, 494, 440, 392, 0, 392] }
  ];
  // ----- les stands de la fête -----
  // '3' : les tout premiers mots, trois par stand, deux images à chaque question ; '4' et '7' : les deux fêtes ; la suite est dans grands.js
  var ETAPES = {
    '3': [
      { id: 'saluda', nom: 'Bonjour', sujet: 'bonjour, au revoir', icone: 'hola', f: '#e8423c', dit: 'Voici la fête.' },
      { id: 'colores', nom: 'Les lampions', sujet: 'trois couleurs', icone: 'farol', f: '#8a4fd0', dit: 'Voici les lampions de couleur.' },
      { id: 'amigos', nom: 'Les animaux', sujet: 'trois animaux', icone: 'gato', f: '#2fa8a0', dit: 'Voici les animaux de la fête.' },
      { id: 'casa', nom: 'La famille', sujet: 'maman, papa, bébé', icone: 'bebe', f: '#f08a24', dit: 'Voici la famille.' },
      { id: 'merienda', nom: 'Les fruits', sujet: 'trois fruits', icone: 'platano', f: '#3fae5a', dit: 'Voici les fruits.' },
      { id: 'cuenta', nom: 'Un, deux, trois', sujet: 'compter jusqu’à trois', icone: 'n3', f: '#3f8fe0', dit: 'On compte jusqu’à trois.' }
    ],
    '4': [
      { id: 'puerta', nom: 'L’entrée de la fête', sujet: 'dire bonjour', icone: 'hola', f: '#e8423c', dit: 'Voici l’entrée de la fête.' },
      { id: 'pinata', nom: 'La piñata', sujet: 'les couleurs', icone: 'farol', f: '#8a4fd0', dit: 'Voici les piñatas de toutes les couleurs.' },
      { id: 'loteria', nom: 'La loterie', sujet: 'les nombres', icone: 'n3', f: '#3f8fe0', dit: 'Voici le stand de la loterie.' },
      { id: 'animales', nom: 'Le manège', sujet: 'les animaux', icone: 'burro', f: '#2fa8a0', dit: 'Voici le manège des animaux.' },
      { id: 'familia', nom: 'La grande table', sujet: 'la famille', icone: 'abuela', f: '#f08a24', dit: 'Toute la famille est assise à la grande table.' },
      { id: 'frutas', nom: 'Le marché', sujet: 'les fruits', icone: 'sandia', f: '#3fae5a', dit: 'Voici le marché aux fruits.' },
      { id: 'gusto', nom: 'Le goûter', sujet: 'j’aime, je n’aime pas', icone: 'megusta', f: '#ff6fa5', dit: 'C’est l’heure du goûter.' },
      { id: 'escenario', nom: 'La scène', sujet: 'la comptine', icone: 'g_palmas', f: '#c9366f', dit: 'Voici la scène. On va chanter avec les mains.' }
    ],
    '7': [
      { id: 'puerta', nom: 'L’entrée de la fête', sujet: 'se saluer, se présenter', icone: 'hola', f: '#e8423c' },
      { id: 'pinata', nom: 'La piñata', sujet: 'les couleurs', icone: 'farol', f: '#8a4fd0' },
      { id: 'loteria', nom: 'La loterie', sujet: 'les nombres et l’âge', icone: 'n7', f: '#3f8fe0' },
      { id: 'animales', nom: 'Le manège', sujet: 'les animaux, el et la', icone: 'burro', f: '#2fa8a0' },
      { id: 'familia', nom: 'La grande table', sujet: 'la famille, être et avoir', icone: 'abuela', f: '#f08a24' },
      { id: 'calendario', nom: 'Le calendrier', sujet: 'les jours, les mois, le temps', icone: 'sol', f: '#e0a21a' },
      { id: 'mercado', nom: 'Le marché', sujet: 'commander et payer', icone: 'cesta', f: '#3fae5a' },
      { id: 'letras', nom: 'Le stand des lettres', sujet: 'la ñ, les accents, la dictée', icone: 'arana', f: '#ff6fa5' },
      { id: 'gemelos', nom: 'Les mots jumeaux', sujet: 'vrais et faux amis', icone: 'guitarra', f: '#6a56d6' },
      { id: 'escenario', nom: 'La grande scène', sujet: 'le monde espagnol', icone: 'f_es', f: '#c9366f' }
    ]
  };
  // les mots de chaque stand
  var MOTS_ETAPE = {
    '3': { saluda: ['hola', 'adios', 'gracias'], colores: ['rojo', 'azul', 'amarillo'], amigos: ['gato', 'perro', 'vaca'], casa: ['mama', 'papa', 'bebe'], merienda: ['platano', 'manzana', 'fresa'], cuenta: ['n1', 'n2', 'n3'] },
    '4': { puerta: ['hola', 'adios', 'gracias', 'porfavor'], pinata: ['rojo', 'azul', 'verde', 'amarillo', 'naranja_c', 'rosa'], loteria: THEMES.numeros.slice(0, 10), animales: ['perro', 'gato', 'caballo', 'vaca', 'cerdo', 'gallina', 'pato', 'conejo', 'burro', 'pajaro'],
      familia: THEMES.familia.slice(), frutas: ['manzana', 'platano', 'naranja', 'fresa', 'pera', 'limon', 'sandia', 'pina'], gusto: ['fresa', 'limon', 'manzana', 'platano', 'sandia', 'pera', 'naranja', 'pina'], escenario: ['hola', 'adios', 'gracias', 'mano'] },
    '7': { puerta: THEMES.saludos.slice(), pinata: THEMES.colores.slice(), loteria: THEMES.numeros.slice(), animales: THEMES.animales.slice(), familia: THEMES.familia.slice(), calendario: THEMES.tiempo.slice(), mercado: THEMES.comida.concat(THEMES.frutas),
      letras: THEMES.enie.concat(['pina']), gemelos: THEMES.gemelos.slice(), escenario: ['hola', 'adios', 'gracias', 'mano'] }
  };

  var api = { MOTS: MOTS, THEMES: THEMES, ETAPES: ETAPES, MOTS_ETAPE: MOTS_ETAPE, FRASES: FRASES, DIALOGOS: DIALOGOS, VERBOS: VERBOS, CONJ: CONJ, SIGNOS: SIGNOS, ENIES: ENIES, FALSOS: FALSOS, GEMELOS: GEMELOS, CULTURA: CULTURA, PAISES: PAISES, FICHAS: FICHAS, COMPTINE: COMPTINE,
    el: el, un: un, conArt: conArt, conUn: conUn, pronArt: pronArt, couleur: couleur, plurielDe: plurielDe, pluriel: pluriel, gusta: gusta, cuesta: cuesta, precio: precio, varios: varios, pide: pide, cestaFin: cestaFin, teGusta: teGusta, siGusta: siGusta, noGusta: noGusta, fraseAnimal: fraseAnimal, acuerdo: acuerdo, fraseColor: fraseColor, BRAVOS: BRAVOS, maj: maj,
    TECLAS: ['q w e r t y u i o p', 'a s d f g h j k l ñ', 'z x c v b n m', 'á é í ó ú ü ¿ ¡ ? !'] };
  if (typeof module !== 'undefined' && module.exports) module.exports = api; else window.FiestaDatos = api;
})();
