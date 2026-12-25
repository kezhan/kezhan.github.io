// ¡Hola! La fiesta des mots, la suite pour les plus avancés (de 9 à 12 ans, du CM1 à la 6e) : dix stands de plus en plus difficiles.
// Ici, les phrases, les règles et la fabrique des questions, sans rien d'affiché : jeu.js les montre, verifier.js les recalcule de son côté.
// Une question « choix » : { c consigne, es phrase espagnole (___ pour le trou), fr traduction, oye phrase à écouter, hora [h, m] horloge à lire,
//   opts [{ h texte, l langue 'es' | 'fr' | 'hora', pq pourquoi c'est faux }], bon texte juste, dit phrase entière, trad traduction, regle ce qu'on retient }.
(function () {
  'use strict';
  var E = typeof module !== 'undefined' && module.exports ? require('./donnees.js') : window.FiestaDatos, M = E.MOTS;
  function g(t) { return '«\u00a0<b lang="es">' + t + '</b>\u00a0»'; }           // une citation espagnole dans un texte français
  function maj(t) { return E.maj(t); }

  // ----- les nombres jusqu'à cent -----
  var VEINTI = ['veintiuno', 'veintidós', 'veintitrés', 'veinticuatro', 'veinticinco', 'veintiséis', 'veintisiete', 'veintiocho', 'veintinueve'], DECENAS = ['treinta', 'cuarenta', 'cincuenta', 'sesenta', 'setenta', 'ochenta', 'noventa'];
  function num(n) { return n <= 20 ? M['n' + n].es : n < 30 ? VEINTI[n - 21] : n === 100 ? 'cien' : DECENAS[Math.floor(n / 10) - 3] + (n % 10 ? ' y ' + M['n' + (n % 10)].es : ''); }

  // ----- l'heure : jusqu'à la demie, « y » ; après, on enlève à l'heure suivante, « menos » -----
  var MIN = { 5: 'cinco', 10: 'diez', 15: 'cuarto', 20: 'veinte', 25: 'veinticinco', 30: 'media' };
  function hora(h, m) { var k = m > 30 ? h % 12 + 1 : h, r = m > 30 ? ' menos ' + MIN[60 - m] : m ? ' y ' + MIN[m] : ''; return (k === 1 ? 'la una' : 'las ' + M['n' + k].es) + r; }
  function esHora(h, m) { var t = hora(h, m); return (t.indexOf('la una') === 0 ? 'Es ' : 'Son ') + t + '.'; }
  function hFr(h, m) { return h + '\u00a0h' + (m ? '\u00a0' + (m < 10 ? '0' : '') + m : ''); }

  // ----- les verbes : yo, tú, él / ella, nosotros, vosotros, ellos / ellas -----
  var QUI = ['yo', 'tú', 'él', 'nosotros', 'vosotros', 'ellos'], QUIFR = ['je', 'tu', 'il ou elle', 'nous', 'vous, à plusieurs', 'ils ou elles'];
  var FIN = { presente: { ar: 'o as a amos áis an', er: 'o es e emos éis en', ir: 'o es e imos ís en' }, pasado: { ar: 'é aste ó amos asteis aron', er: 'í iste ió imos isteis ieron', ir: 'í iste ió imos isteis ieron' } };
  var IRREG = {
    presente: { ser: 'soy eres es somos sois son', estar: 'estoy estás está estamos estáis están', ir: 'voy vas va vamos vais van', hacer: 'hago haces hace hacemos hacéis hacen', querer: 'quiero quieres quiere queremos queréis quieren', poder: 'puedo puedes puede podemos podéis pueden', jugar: 'juego juegas juega jugamos jugáis juegan' },
    pasado: { ir: 'fui fuiste fue fuimos fuisteis fueron' }
  };
  function conj(v, t) { var i = IRREG[t][v], fin = v.slice(-2), r = v.slice(0, -2); return i ? i.split(' ') : FIN[t][fin].split(' ').map(function (x) { return r + x; }); }
  function vaCon(forme, p) { return g(forme) + ' va avec ' + g(QUI[p]) + ' (' + QUIFR[p] + ').'; }
  function sujet(s, p) {        // ce que le sujet cache : « Mi hermana y yo », c'est nous
    var n = s.replace(/^(Ayer|Anoche|Mañana|Ahora|El domingo pasado|El lunes pasado|¿Qué) ?/, '').replace(/^¿/, ''); if (!n || / no$/.test(n) || QUI.concat('ella', 'ellas').indexOf(n.toLowerCase()) >= 0) return '';
    return g(maj(n)) + (p === 3 ? ', c’est nous\u00a0: ' + g('nosotros') : p === 4 ? ', c’est vous\u00a0: ' + g('vosotros') : p === 5 ? ', ce sont ils ou elles\u00a0: ' + g('ellos') + ' ou ' + g('ellas') : ', c’est il ou elle\u00a0: ' + g('él') + ' ou ' + g('ella')) + '. ';
  }

  /* ---------- les phrases ---------- */
  // [verbe, personne, avant, après, français]
  var PRESENTE = [
    ['hablar', 0, 'Yo', 'español.', 'Je parle espagnol.'], ['hablar', 3, 'Mi hermana y yo', 'español.', 'Ma sœur et moi, nous parlons espagnol.'], ['hablar', 5, 'Luz y Leo', 'mucho.', 'Luz et Leo parlent beaucoup.'], ['hablar', 4, 'Tú y tu amigo', 'español.', 'Ton ami et toi, vous parlez espagnol.'],
    ['cantar', 2, 'Mi abuela', 'muy bien.', 'Ma grand-mère chante très bien.'], ['cantar', 5, 'Los niños', 'en la fiesta.', 'Les enfants chantent à la fête.'], ['bailar', 3, 'Nosotros', 'en la plaza.', 'Nous dansons sur la place.'], ['bailar', 1, 'Tú', 'muy bien.', 'Tu danses très bien.'],
    ['comer', 1, 'Tú', 'una manzana.', 'Tu manges une pomme.'], ['comer', 3, 'Mi hermano y yo', 'helado.', 'Mon frère et moi, nous mangeons de la glace.'], ['comer', 5, 'Los caballos', 'manzanas.', 'Les chevaux mangent des pommes.'], ['comer', 4, 'Vosotros', 'mucho queso.', 'Vous mangez beaucoup de fromage.'],
    ['beber', 2, 'Leo', 'leche.', 'Leo boit du lait.'], ['beber', 0, 'Yo', 'agua.', 'Je bois de l’eau.'], ['beber', 5, 'Mis hermanos', 'zumo.', 'Mes frères boivent du jus de fruits.'],
    ['vivir', 5, 'Mis abuelos', 'en España.', 'Mes grands-parents habitent en Espagne.'], ['vivir', 3, 'Mi mamá y yo', 'en Madrid.', 'Maman et moi, nous habitons à Madrid.'], ['vivir', 4, 'Tú y Leo', 'en la montaña.', 'Leo et toi, vous habitez à la montagne.'], ['vivir', 2, 'Luz', 'en México.', 'Luz habite au Mexique.'], ['escribir', 1, 'Tú', 'una carta.', 'Tu écris une lettre.']
  ];
  // sans sujet : la fin du verbe dit qui parle [verbe, personne, suite, français]
  var QUIEN = [['hablar', 3, 'español.', 'Nous parlons espagnol.'], ['vivir', 0, 'en una casa pequeña.', 'J’habite dans une petite maison.'], ['comer', 4, 'mucho pan.', 'Vous mangez beaucoup de pain.'], ['cantar', 5, 'muy bien.', 'Ils chantent très bien.'], ['beber', 1, 'mucha agua.', 'Tu bois beaucoup d’eau.'], ['bailar', 3, 'en la fiesta.', 'Nous dansons à la fête.'], ['escribir', 5, 'una carta.', 'Ils écrivent une lettre.']];
  var IRREGULARES = [
    ['ir', 3, 'Mi hermano y yo', 'a la playa.', 'Mon frère et moi, nous allons à la plage.'], ['ir', 0, 'Yo', 'a la escuela.', 'Je vais à l’école.'], ['ir', 5, 'Mis abuelos', 'al mercado.', 'Mes grands-parents vont au marché.'], ['hacer', 0, 'Yo', 'un pastel.', 'Je fais un gâteau.'], ['hacer', 5, 'Los niños', 'un pastel.', 'Les enfants font un gâteau.'],
    ['querer', 2, 'Luz', 'un helado.', 'Luz veut une glace.'], ['querer', 3, 'Nosotros', 'una piña.', 'Nous voulons un ananas.'], ['querer', 5, 'Los niños', 'cantar.', 'Les enfants veulent chanter.'], ['poder', 0, 'Yo no', 'bailar.', 'Je ne peux pas danser.'], ['poder', 3, 'Mi amiga y yo', 'ir a la fiesta.', 'Mon amie et moi, nous pouvons aller à la fête.'],
    ['jugar', 1, 'Tú', 'en el parque.', 'Tu joues au parc.'], ['jugar', 5, 'Los gatos', 'en la casa.', 'Les chats jouent dans la maison.'], ['jugar', 3, 'Nosotros', 'en la plaza.', 'Nous jouons sur la place.']
  ];
  // la forme qu'on croirait juste, et ce qui la corrige
  var CAMBIO = { hacer: 'Avec ' + g('yo') + ', ce verbe prend un g\u00a0: ' + g('hago') + '.', querer: 'Le premier e de ' + g('querer') + ' devient ie, sauf avec ' + g('nosotros') + ' et ' + g('vosotros') + '.', poder: 'Le o de ' + g('poder') + ' devient ue, sauf avec ' + g('nosotros') + ' et ' + g('vosotros') + '.', jugar: 'Le u de ' + g('jugar') + ' devient ue, sauf avec ' + g('nosotros') + ' et ' + g('vosotros') + '.' };
  var TRAMPAS = { hacer0: 'hazo', querer2: 'quere', querer3: 'quieremos', querer5: 'queren', poder0: 'podo', poder3: 'puedemos', jugar1: 'jugas', jugar3: 'juegamos', jugar5: 'jugan' };
  // demain : ir a + le verbe entier [personne, avant, verbe, après, français]
  var FUTURO = [[2, 'Mañana Luz', 'cantar', 'en la plaza.', 'Demain, Luz va chanter sur la place.'], [0, 'Mañana yo', 'comer', 'un helado.', 'Demain, je vais manger une glace.'], [5, 'Mañana mis amigos', 'bailar', 'en la fiesta.', 'Demain, mes amis vont danser à la fête.'], [3, 'Mañana Leo y yo', 'jugar', 'en el parque.', 'Demain, Leo et moi, nous allons jouer au parc.'], [1, 'Mañana tú', 'escribir', 'una carta.', 'Demain, tu vas écrire une lettre.'], [4, 'Mañana tú y Luz', 'beber', 'zumo.', 'Demain, Luz et toi, vous allez boire du jus de fruits.']];
  // al, a la, del, de la [avant, bon, lieu, genre, français]
  var LUGARES = [['Voy', 'al', 'mercado', 'm', 'Je vais au marché.'], ['Vamos', 'a la', 'playa', 'f', 'Nous allons à la plage.'], ['Vengo', 'del', 'parque', 'm', 'Je viens du parc.'], ['Vengo', 'de la', 'escuela', 'f', 'Je viens de l’école.'], ['Mi hermana va', 'al', 'cine', 'm', 'Ma sœur va au cinéma.'], ['Venimos', 'de la', 'montaña', 'f', 'Nous venons de la montagne.']];

  // ser ou estar [personne, avant, après, le bon verbe, pourquoi, français]
  var RAZON = {
    quien: ['ser', 'On dit qui c’est ou ce que c’est\u00a0'], como: ['ser', 'On décrit comment il est toujours, sa taille, sa couleur ou son caractère\u00a0'], origen: ['ser', 'On dit d’où l’on vient\u00a0'], dia: ['ser', 'Pour le jour et l’heure\u00a0'],
    lugar: ['estar', 'On dit où se trouve quelqu’un ou quelque chose\u00a0'], ahora: ['estar', 'On dit comment on se sent, ou dans quel état c’est en ce moment\u00a0']
  };
  var SERESTAR = [
    [0, 'Yo', 'de México.', 'origen', 'Je viens du Mexique.'], [0, 'Yo', 'en el parque.', 'lugar', 'Je suis au parc.'], [2, 'Leo', 'cansado.', 'ahora', 'Leo est fatigué.'], [2, 'Hoy', 'lunes.', 'dia', 'Aujourd’hui, c’est lundi.'],
    [2, 'Madrid', 'la capital de España.', 'quien', 'Madrid est la capitale de l’Espagne.'], [2, 'Madrid', 'en España.', 'lugar', 'Madrid est en Espagne.'], [3, 'Luz y yo', 'contentos.', 'ahora', 'Luz et moi, nous sommes contents.'], [2, 'Mi abuela', 'simpática.', 'como', 'Ma grand-mère est gentille.'],
    [5, 'Mis amigos', 'enfermos.', 'ahora', 'Mes amis sont malades.'], [2, 'La puerta', 'abierta.', 'ahora', 'La porte est ouverte.'], [5, 'Los elefantes', 'animales grandes.', 'quien', 'Les éléphants sont de grands animaux.'], [4, 'Vosotros', 'hermanos.', 'quien', 'Vous êtes frères.'], [2, 'El gato', 'debajo de la mesa.', 'lugar', 'Le chat est sous la table.'], [5, 'Mis hermanas', 'de Perú.', 'origen', 'Mes sœurs viennent du Pérou.']
  ];
  // le même mot change de sens selon le verbe [personne, avant, mot, raison, français, l'autre sens]
  var DOBLE = [
    [2, 'Leo', 'aburrido.', 'ahora', 'Leo s’ennuie.', 'Leo est ennuyeux.'], [2, 'La película', 'aburrida.', 'como', 'Le film est ennuyeux.', 'Le film s’ennuie.'],
    [2, 'Mi hermana', 'lista.', 'como', 'Ma sœur est maligne.', 'Ma sœur est prête.'], [3, 'Luz y yo', 'listos.', 'ahora', 'Luz et moi, nous sommes prêts.', 'Luz et moi, nous sommes malins.']
  ];

  // les questions [mot, suite, réponse, français]
  var SENTIDO = { 'Qué': 'une chose\u00a0: quoi, que', 'Quién': 'une personne\u00a0: qui', 'Dónde': 'un lieu\u00a0: où', 'Cuándo': 'un moment\u00a0: quand', 'Cómo': 'une manière d’être\u00a0: comment', 'Por qué': 'une raison\u00a0: pourquoi' };
  var PREGUNTAS = [
    ['Dónde', 'vives', 'Vivo en Madrid.', 'Où habites-tu\u00a0?'], ['Dónde', 'está el gato', 'Está debajo de la mesa.', 'Où est le chat\u00a0?'], ['Cuándo', 'es tu cumpleaños', 'Es en julio.', 'Quand est ton anniversaire\u00a0?'], ['Cuándo', 'es la fiesta', 'Es el domingo.', 'Quand est la fête\u00a0?'],
    ['Quién', 'canta en la plaza', 'Canta mi abuela.', 'Qui chante sur la place\u00a0?'], ['Quién', 'es ese niño', 'Es mi hermano.', 'Qui est ce garçon\u00a0?'], ['Qué', 'comes', 'Como una manzana.', 'Que manges-tu\u00a0?'], ['Qué', 'quieres beber', 'Quiero agua.', 'Que veux-tu boire\u00a0?'],
    ['Cómo', 'estás', 'Estoy muy bien, gracias.', 'Comment vas-tu\u00a0?'], ['Cómo', 'te llamas', 'Me llamo Leo.', 'Comment t’appelles-tu\u00a0?'], ['Por qué', 'no comes', 'Porque no tengo hambre.', 'Pourquoi ne manges-tu pas\u00a0?'], ['Por qué', 'estás triste', 'Porque mi gato está enfermo.', 'Pourquoi es-tu triste\u00a0?']
  ];
  var CUANTOS = [['f', 'hermanas', 'tienes', 'Tengo dos.', 'Combien de sœurs as-tu\u00a0?'], ['m', 'años', 'tienes', 'Tengo nueve años.', 'Quel âge as-tu\u00a0?'], ['m', 'gatos', 'hay en la casa', 'Hay tres.', 'Combien de chats y a-t-il dans la maison\u00a0?'], ['f', 'manzanas', 'quieres', 'Quiero cinco.', 'Combien de pommes veux-tu\u00a0?']];
  // la réponse, la question qui va avec, et deux questions qui appellent une autre réponse
  var AL_REVES = [
    ['Son las cinco.', '¿Qué hora es?', ['¿Qué día es?', 'On répondrait par un jour\u00a0: ' + g('Es lunes.')], ['¿Cuántos años tienes?', 'On répondrait avec ' + g('Tengo') + '\u00a0: ' + g('Tengo cinco años.')], 'Il est cinq heures.'],
    ['Tengo diez años.', '¿Cuántos años tienes?', ['¿Cuándo es tu cumpleaños?', 'On répondrait par une date\u00a0: ' + g('Es en mayo.')], ['¿Cuántos hermanos tienes?', 'Cette question parle des frères, pas de l’âge.'], 'J’ai dix ans.'],
    ['Cuesta seis euros.', '¿Cuánto cuesta el sombrero?', ['¿Dónde está el sombrero?', 'On répondrait par un lieu\u00a0: ' + g('Está en la mesa.')], ['¿De qué color es el sombrero?', 'On répondrait par une couleur\u00a0: ' + g('Es rojo.')], 'Il coûte six euros.'],
    ['Es verde.', '¿De qué color es el globo?', ['¿Quién tiene el globo?', 'On répondrait par une personne\u00a0: ' + g('Mi hermana.')], ['¿Dónde está el globo?', 'On répondrait par un lieu\u00a0: ' + g('Está en el parque.')], 'Il est vert.'],
    ['Porque hace frío.', '¿Por qué no vas al parque?', ['¿Cuándo vas al parque?', 'On répondrait par un moment\u00a0: ' + g('El domingo.')], ['¿Con quién vas al parque?', 'On répondrait par une personne\u00a0: ' + g('Con Leo.')], 'Parce qu’il fait froid.']
  ];
  // la question entendue, la bonne réponse, et deux réponses à d'autres questions
  var OIDO = [
    ['¿Dónde está el libro?', 'En la mesa.', ['A las ocho.', '¿Cuándo?'], ['Son tres.', '¿Cuántos?'], 'Où est le livre\u00a0? Sur la table.'], ['¿Cuándo vas a la escuela?', 'El lunes.', ['Con mi hermana.', '¿Con quién?'], ['En Madrid.', '¿Dónde?'], 'Quand vas-tu à l’école\u00a0? Lundi.'],
    ['¿Con quién juegas?', 'Con Leo.', ['En el parque.', '¿Dónde?'], ['El domingo.', '¿Cuándo?'], 'Avec qui joues-tu\u00a0? Avec Leo.'], ['¿Cómo es tu perro?', 'Es pequeño y negro.', ['Está en casa.', '¿Dónde está?'], ['Se llama Luna.', '¿Cómo se llama?'], 'Comment est ton chien\u00a0? Il est petit et noir.']
  ];

  // les accords au pluriel [nom, adjectif, français]
  var ADJ = { rojo: 'roja', amarillo: 'amarilla', negro: 'negra', blanco: 'blanca', pequeno: 'pequeña', azul: 'azul', verde: 'verde', grande: 'grande' };
  function masc(a) { return a === 'pequeno' ? 'pequeño' : a; }
  function ajuste(a, genre, pl) { var x = genre === 'm' ? masc(a) : ADJ[a]; return pl ? x + (/[aeiou]$/.test(x) ? 's' : 'es') : x; }
  var PLURAL = [['globo', 'rojo', 'les ballons rouges'], ['flor', 'amarillo', 'les fleurs jaunes'], ['camiseta', 'azul', 'les tee-shirts bleus'], ['sombrero', 'verde', 'les chapeaux verts'], ['manzana', 'rojo', 'les pommes rouges'], ['gato', 'negro', 'les chats noirs'], ['oveja', 'blanco', 'les brebis blanches'], ['raton', 'pequeno', 'les petites souris'], ['montana', 'grande', 'les grandes montagnes'], ['pez', 'azul', 'les poissons bleus'], ['leon', 'grande', 'les grands lions'], ['arana', 'negro', 'les araignées noires'], ['mano', 'pequeno', 'les petites mains']];
  var TODO = [['gato', 'negro', 'Le chat est noir.'], ['flor', 'rojo', 'La fleur est rouge.'], ['raton', 'blanco', 'La souris est blanche.'], ['mano', 'pequeno', 'La main est petite.'], ['pez', 'amarillo', 'Le poisson est jaune.'], ['arana', 'negro', 'L’araignée est noire.']];
  var MEZCLA = [['globo', 'sombrero'], ['flor', 'camiseta'], ['globo', 'flor'], ['camiseta', 'sombrero'], ['manzana', 'pera'], ['flor', 'globo'], ['fresa', 'tomate']];

  // gustar [qui, pronom, ce qu'on aime, pluriel ?, français]
  var GUSTAR = [
    ['A mi hermana', 'le', 'los gatos', 1, 'Ma sœur aime les chats.'], ['A mí', 'me', 'el chocolate', 0, 'Moi, j’aime le chocolat.'], ['A mis abuelos', 'les', 'la música', 0, 'Mes grands-parents aiment la musique.'], ['A nosotros', 'nos', 'las fiestas', 1, 'Nous, nous aimons les fêtes.'],
    ['A Leo', 'le', 'bailar', 0, 'Leo aime danser.'], ['A ti', 'te', 'los helados', 1, 'Toi, tu aimes les glaces.'], ['A vosotros', 'os', 'el queso', 0, 'Vous, vous aimez le fromage.'], ['A mi hermano y a mí', 'nos', 'los animales', 1, 'Mon frère et moi, nous aimons les animaux.'],
    ['A Luz y a Leo', 'les', 'las uvas', 1, 'Luz et Leo aiment le raisin.'], ['A ti y a tu amiga', 'os', 'cantar', 0, 'Ton amie et toi, vous aimez chanter.'], ['A mi perro', 'le', 'las manzanas', 1, 'Mon chien aime les pommes.']
  ];
  var PRON = { me: 'moi', te: 'toi', le: 'une seule personne, lui ou elle', nos: 'nous', os: 'vous, à plusieurs', les: 'plusieurs personnes, eux ou elles' };
  var TAMBIEN = [['Me gusta el queso.', 'A mí también.', 'Moi aussi\u00a0!'], ['No me gusta la leche.', 'A mí tampoco.', 'Moi non plus\u00a0!'], ['Canto en la escuela.', 'Yo también.', 'Moi aussi\u00a0!'], ['No tengo hermanos.', 'Yo tampoco.', 'Moi non plus\u00a0!'], ['Me gustan los perros.', 'A mí también.', 'Moi aussi\u00a0!']];
  // écouter et comprendre [ce qu'on entend, question, [réponses : la bonne d'abord], pourquoi, traduction]
  var GUSTOS = [
    ['A mi hermano le gusta el queso, pero no le gusta la leche.', 'Qu’est-ce que son frère n’aime pas\u00a0?', ['Le lait', 'Le fromage', 'Les deux'], g('no le gusta la leche') + '\u00a0: c’est le lait.', 'Mon frère aime le fromage, mais il n’aime pas le lait.'],
    ['Me gusta cantar, pero me gusta más bailar.', 'Qu’est-ce que Luz préfère\u00a0?', ['Danser', 'Chanter', 'Les deux pareil'], g('me gusta más') + '\u00a0: j’aime plus, donc je préfère.', 'J’aime chanter, mais j’aime plus danser.'],
    ['A Leo le gustan los perros y los caballos. A Luz le gustan los caballos y los gatos.', 'Quels animaux aiment-ils tous les deux\u00a0?', ['Les chevaux', 'Les chiens', 'Les chats'], 'Seuls ' + g('los caballos') + ' sont dans les deux phrases.', 'Leo aime les chiens et les chevaux. Luz aime les chevaux et les chats.'],
    ['A mi abuela no le gusta la playa. Le gustan las montañas.', 'Où sa grand-mère voudrait-elle aller\u00a0?', ['À la montagne', 'À la plage', 'Nulle part'], 'Elle aime ' + g('las montañas') + ', les montagnes, et pas ' + g('la playa') + ', la plage.', 'Ma grand-mère n’aime pas la plage. Elle aime les montagnes.']
  ];

  // hier [verbe, personne, avant, après, français]
  var PASADO = [
    ['comer', 0, 'Ayer yo', 'una manzana.', 'Hier, j’ai mangé une pomme.'], ['cantar', 5, 'Ayer los niños', 'en la plaza.', 'Hier, les enfants ont chanté sur la place.'], ['ir', 3, 'El domingo pasado mi mamá y yo', 'a la playa.', 'Dimanche dernier, maman et moi, nous sommes allés à la plage.'], ['hablar', 2, 'Ayer mi abuela', 'con Leo.', 'Hier, ma grand-mère a parlé avec Leo.'],
    ['escribir', 1, 'Ayer tú', 'una carta.', 'Hier, tu as écrit une lettre.'], ['bailar', 0, 'Anoche yo', 'en la fiesta.', 'Hier soir, j’ai dansé à la fête.'], ['beber', 2, 'Ayer el gato', 'leche.', 'Hier, le chat a bu du lait.'], ['ir', 0, 'El lunes pasado yo', 'al mercado.', 'Lundi dernier, je suis allé au marché.'], ['comer', 4, 'Ayer vosotros', 'pan con tomate.', 'Hier, vous avez mangé du pain avec de la tomate.'], ['ir', 5, 'Ayer mis amigos', 'al cine.', 'Hier, mes amis sont allés au cinéma.']
  ];
  // quel petit mot du temps va avec le verbe ? [suite, le bon, deux faux, français]
  var CUANDO = [['comí un helado.', 'Ayer', 'Mañana', 'Ahora', 'Hier, j’ai mangé une glace.'], ['voy a cantar en la fiesta.', 'Mañana', 'Ayer', 'Anoche', 'Demain, je vais chanter à la fête.'], ['estoy en la plaza.', 'Ahora', 'Ayer', 'Anoche', 'En ce moment, je suis sur la place.'], ['fuimos al parque.', 'Ayer', 'Mañana', 'Ahora', 'Hier, nous sommes allés au parc.'], ['vamos a ir a la playa.', 'Mañana', 'Ayer', 'Anoche', 'Demain, nous allons aller à la plage.']];
  var MOMENTO = { Ayer: 'hier\u00a0: il faut un verbe au passé', Anoche: 'hier soir\u00a0: il faut un verbe au passé', 'Mañana': 'demain\u00a0: ce n’est pas encore fait', Ahora: 'maintenant\u00a0: il faut un verbe au présent' };
  // un accent change tout [verbe, avant, bon, après, français]
  var ACENTO = [['hablar', 'Yo', 'hablo', 'con Luz todos los días.', 'Je parle avec Luz tous les jours.'], ['hablar', 'Ayer Leo', 'habló', 'con Luz.', 'Hier, Leo a parlé avec Luz.'], ['hablar', 'Ayer yo', 'hablé', 'con Luz.', 'Hier, j’ai parlé avec Luz.'], ['cantar', 'Yo', 'canto', 'todos los días.', 'Je chante tous les jours.'], ['cantar', 'Ayer mi abuelo', 'cantó', 'en la plaza.', 'Hier, mon grand-père a chanté sur la place.'], ['bailar', 'Anoche yo', 'bailé', 'en la fiesta.', 'Hier soir, j’ai dansé à la fête.']];
  // déjà fait, en ce moment, ou plus tard ? [phrase, 0 | 1 | 2, français]
  var TIEMPOS = [['Comimos en casa de mi abuela.', null], ['Fuimos al mercado.', 0, 'Nous sommes allés au marché.'], ['Vamos a ir al mercado.', 2, 'Nous allons aller au marché.'], ['Estamos en el mercado.', 1, 'Nous sommes au marché.'], ['Escribí una carta.', 0, 'J’ai écrit une lettre.'], ['Voy a escribir una carta.', 2, 'Je vais écrire une lettre.'], ['Escribo una carta.', 1, 'J’écris une lettre.'], ['Mi hermano va a comer un helado.', 2, 'Mon frère va manger une glace.'], ['Mi hermano comió un helado.', 0, 'Mon frère a mangé une glace.']].filter(function (x) { return x[1] !== null; });
  var CUANDOS = ['C’est déjà fait', 'C’est en ce moment', 'C’est pour plus tard'];

  // les textes du détective [phrase espagnole, traduction, deux questions : [question, langue, bonne réponse, [fausse, pourquoi], [fausse, pourquoi], ce qui le prouve]]
  var TEXTOS = [
    ['Hoy es sábado. Luz va al mercado con su abuela. Compran queso y tres melocotones.', 'Aujourd’hui, c’est samedi. Luz va au marché avec sa grand-mère. Elles achètent du fromage et trois pêches.',
      ['Quel jour sera-t-on demain\u00a0?', 'es', 'domingo', ['viernes', 'Vendredi, c’était hier.'], ['sábado', 'Samedi, c’est aujourd’hui.'], 'Après ' + g('sábado') + ' vient ' + g('domingo') + '.'], ['Combien de pêches achètent-elles\u00a0?', 'es', 'tres', ['trece', g('trece') + ', c’est treize.'], ['dos', g('dos') + ', c’est deux.'], g('tres melocotones') + ', trois pêches.']],
    ['Leo está en la cama. No va a la escuela. Tiene fiebre y no quiere comer. Su mamá llama al médico.', 'Leo est au lit. Il ne va pas à l’école. Il a de la fièvre et ne veut pas manger. Sa maman appelle le médecin.',
      ['Pourquoi Leo reste-t-il au lit\u00a0?', 'es', 'Porque está enfermo.', ['Porque es domingo.', 'Le texte ne donne pas le jour.'], ['Porque está contento.', 'Avec de la fièvre et sans faim, il ne va pas bien.'], g('Tiene fiebre') + '\u00a0: il a de la fièvre, il est donc malade.'], ['Qui téléphone\u00a0?', 'es', 'la mamá de Leo', ['el médico', 'Le médecin, c’est la personne qu’on appelle.'], ['Leo', 'Leo est au lit. Regarde qui fait l’action d’appeler.'], g('Su mamá llama') + '\u00a0: sa maman appelle.']],
    ['Mi animal es pequeño y gris. Tiene cuatro patas y una cola larga. Le gusta el queso, pero no le gustan los gatos.', 'Mon animal est petit et gris. Il a quatre pattes et une longue queue. Il aime le fromage, mais il n’aime pas les chats.',
      ['De quel animal s’agit-il\u00a0?', 'es', 'un ratón', ['un elefante', 'L’éléphant est gris, mais il n’est pas ' + g('pequeño') + '.'], ['un pájaro', 'Un oiseau n’a que deux pattes.'], 'Petit, gris, une longue queue, le fromage\u00a0: c’est la souris.'], ['Qu’est-ce qu’il n’aime pas\u00a0?', 'es', 'los gatos', ['el queso', g('Le gusta el queso') + '\u00a0: il aime le fromage.'], ['los perros', 'Le texte ne parle pas des chiens.'], g('no le gustan los gatos') + '\u00a0: il n’aime pas les chats.']],
    ['Son las cinco y media. El tren de Ana sale a las seis. La estación está a diez minutos de su casa.', 'Il est cinq heures et demie. Le train d’Ana part à six heures. La gare est à dix minutes de chez elle.',
      ['Ana part tout de suite de chez elle. Aura-t-elle son train\u00a0?', 'fr', 'Oui, avec vingt minutes d’avance', ['Oui, juste à la dernière minute', 'Calcule\u00a0: elle arrive dix minutes après cinq heures et demie.'], ['Non, il sera déjà parti', 'Le train part à six heures, et il n’est que cinq heures et demie.'], 'Elle arrive à 5 h 40, et le train part à 6 h\u00a0: il lui reste vingt minutes.'], ['À quelle heure part le train\u00a0?', 'es', 'a las seis', ['a las cinco y media', 'C’est l’heure qu’il est maintenant.'], ['a las diez', g('diez') + ', ce sont les minutes de trajet.'], g('sale a las seis') + '\u00a0: il part à six heures.']],
    ['María tiene diez años y dos hermanos. Pablo tiene doce años. Luis es más pequeño que María.', 'María a dix ans et deux frères. Pablo a douze ans. Luis est plus jeune que María.',
      ['Qui est le plus jeune des trois\u00a0?', 'es', 'Luis', ['María', 'Luis est encore plus jeune qu’elle.'], ['Pablo', 'Pablo a douze ans\u00a0: c’est l’aîné.'], g('más pequeño que María') + '\u00a0: plus jeune que María, qui est plus jeune que Pablo.'], ['Combien d’enfants sont-ils dans la famille\u00a0?', 'es', 'tres', ['dos', 'Deux, ce sont les frères\u00a0: il faut aussi compter María.'], ['doce', g('doce') + ', c’est l’âge de Pablo.'], 'María et ses deux frères\u00a0: trois enfants.']],
    ['Ayer fui a la playa con mi hermana. Hoy estoy en casa y escribo una carta. Mañana voy a visitar a mi abuelo.', 'Hier, je suis allé à la plage avec ma sœur. Aujourd’hui, je suis à la maison et j’écris une lettre. Demain, je vais rendre visite à mon grand-père.',
      ['Que fait-il aujourd’hui\u00a0?', 'es', 'Escribe una carta.', ['Visita a su abuelo.', 'La visite, c’est ' + g('mañana') + ', demain.'], ['Va a la playa.', 'La plage, c’était ' + g('ayer') + ', hier.'], g('Hoy') + ', c’est aujourd’hui\u00a0: ' + g('escribo una carta') + '.'], ['Avec qui est-il allé à la plage\u00a0?', 'es', 'con su hermana', ['con su abuelo', 'Il verra son grand-père demain.'], ['con su hermano', g('hermano') + ', c’est le frère.'], g('con mi hermana') + ', avec ma sœur.']],
    ['En la mesa hay un vaso rojo, un vaso azul y un plato blanco. El vaso rojo está vacío. En el vaso azul hay zumo.', 'Sur la table, il y a un verre rouge, un verre bleu et une assiette blanche. Le verre rouge est vide. Dans le verre bleu, il y a du jus de fruits.',
      ['J’ai soif\u00a0! Que dois-je prendre\u00a0?', 'es', 'el vaso azul', ['el vaso rojo', 'Il est ' + g('vacío') + '\u00a0: il n’y a rien dedans.'], ['el plato blanco', g('un plato') + ', c’est une assiette.'], g('En el vaso azul hay zumo') + '\u00a0: dans le verre bleu, il y a du jus.'], ['Combien de verres y a-t-il sur la table\u00a0?', 'es', 'dos', ['tres', 'Il y a trois objets, mais l’un d’eux est une assiette.'], ['uno', 'Il y a un verre rouge, et un autre verre.'], 'Un verre rouge et un verre bleu\u00a0: deux verres.']]
  ];

  // les phrases à remettre en ordre [phrase, français, [mots en trop : [mot, pourquoi]]] ; un seul ordre est possible, la majuscule et le point le confirment
  var FRASES = {
    presente: [['Mis abuelos viven en una casa grande.', 'Mes grands-parents habitent dans une grande maison.', [['vive', 5, 'vivir', 2]]], ['Mi hermana y yo comemos helado.', 'Ma sœur et moi, nous mangeons de la glace.', [['comen', 3, 'comer', 5]]], ['¿Dónde vivís tú y Leo?', 'Où habitez-vous, Leo et toi\u00a0?', [['vives', 4, 'vivir', 1]]]],
    plural: [['Las flores amarillas son bonitas.', 'Les fleurs jaunes sont jolies.', [['amarillos', g('flores') + ' est féminin\u00a0: la couleur aussi.']]], ['Los peces azules son pequeños.', 'Les poissons bleus sont petits.', [['azul', 'Il y a plusieurs poissons\u00a0: la couleur prend aussi le pluriel.']]], ['Las arañas negras son grandes.', 'Les araignées noires sont grandes.', [['negros', g('arañas') + ' est féminin\u00a0: la couleur aussi.']]]],
    preguntas: [['¿Dónde están mis amigos?', 'Où sont mes amis\u00a0?', [['está', 'Les amis sont plusieurs\u00a0: ' + g('ellos') + '.']]], ['¿Cuántas hermanas tiene Luz?', 'Combien de sœurs a Luz\u00a0?', [['¿Cuántos', g('hermanas') + ' est féminin\u00a0: ' + g('cuántas') + '.']]], ['¿Con quién vas al cine?', 'Avec qui vas-tu au cinéma\u00a0?', [['cuándo', g('cuándo') + ' demande le moment, pas la personne.']]]],
    hora: [['La clase empieza a las nueve.', 'La classe commence à neuf heures.', [['son', g('son las nueve') + ' dit l’heure qu’il est. Ici, on dit à quelle heure ça commence.']]], ['El tren sale a las diez y media.', 'Le train part à dix heures et demie.', [['menos', g('menos') + ' enlève des minutes. Ici, on ajoute une demi-heure.']]]],
    serestar: [['Mis amigos están muy contentos.', 'Mes amis sont très contents.', [['son', 'On dit comment ils se sentent\u00a0: c’est ' + g('estar') + '.']]], ['¿Dónde está la estación?', 'Où est la gare\u00a0?', [['es', 'On cherche un lieu\u00a0: c’est ' + g('estar') + '.']]], ['Mi hermana es simpática y lista.', 'Ma sœur est gentille et maligne.', [['está', 'On décrit son caractère\u00a0: c’est ' + g('ser') + '.']]]],
    gustar: [['A mis abuelos les gusta la música.', 'Mes grands-parents aiment la musique.', [['gustan', g('la música') + ' est au singulier\u00a0: ' + g('gusta') + '.']]], ['A Leo no le gustan las arañas.', 'Leo n’aime pas les araignées.', [['gusta', g('las arañas') + ' est au pluriel\u00a0: ' + g('gustan') + '.']]]],
    viajes: [['Mañana vamos a comer una paella.', 'Demain, nous allons manger une paella.', [['comemos', 'Après ' + g('vamos a') + ', le verbe reste entier.']]], ['Mi hermana no puede ir al cine.', 'Ma sœur ne peut pas aller au cinéma.', [['puedo', vaCon('puedo', 0)]]]],
    pasado: [['Ayer comí pan con tomate.', 'Hier, j’ai mangé du pain avec de la tomate.', [['como', g('como') + ', c’est maintenant. ' + g('Ayer') + ', c’est hier.']]], ['El domingo pasado fuimos a la playa.', 'Dimanche dernier, nous sommes allés à la plage.', [['vamos', g('vamos') + ', c’est maintenant. ' + g('El domingo pasado') + ', c’est dimanche dernier.']]]],
    misterio: [['María es más alta que su hermano.', 'María est plus grande que son frère.', [['como', 'Pour comparer, on dit ' + g('más… que') + '.']]], ['No puedo jugar porque estoy enfermo.', 'Je ne peux pas jouer parce que je suis malade.', [['soy', 'Malade, c’est en ce moment\u00a0: c’est ' + g('estar') + '.']]]]
  };
  FRASES.presente.forEach(function (q) { q[2] = q[2].map(function (x) { return [x[0], vaCon(conj(x[2], 'presente')[x[3]], x[3])]; }); });
  var DIALOGOS = {
    preguntas: { titre: 'Leo cherche son chat.', l: [['¿Dónde está mi gato?', 'Où est mon chat\u00a0?'], ['¿Está debajo de la mesa?', 'Est-il sous la table\u00a0?'], ['No, debajo de la mesa no está.', 'Non, sous la table, il n’y est pas.'], ['¡Mira! ¡Está en el árbol!', 'Regarde\u00a0! Il est dans l’arbre\u00a0!']] },
    serestar: { titre: 'Luz téléphone à Leo.', l: [['¡Hola, Leo! ¿Dónde estás?', 'Bonjour, Leo\u00a0! Où es-tu\u00a0?'], ['Estoy en la cama. Estoy enfermo.', 'Je suis au lit. Je suis malade.'], ['¡Pobre Leo! ¿Qué tienes?', 'Pauvre Leo\u00a0! Qu’est-ce que tu as\u00a0?'], ['Tengo fiebre y estoy cansado.', 'J’ai de la fièvre et je suis fatigué.']] },
    misterio: { titre: 'Au guichet de la gare.', l: [['¡Buenos días! Quiero un billete para Madrid.', 'Bonjour\u00a0! Je veux un billet pour Madrid.'], ['¿Para hoy o para mañana?', 'Pour aujourd’hui ou pour demain\u00a0?'], ['Para mañana. ¿A qué hora sale el tren?', 'Pour demain. À quelle heure part le train\u00a0?'], ['Sale a las nueve y cuarto.', 'Il part à neuf heures et quart.']] }
  };
  // les mots à écrire au clavier [espagnol, français, prononciation, ce qu'on retient]
  var DICTADOS = {
    numeros: [['veintidós', 'vingt-deux', 'béïnn-ti-DOSS'], ['veintitrés', 'vingt-trois', 'béïnn-ti-TRÈSS'], ['veintiséis', 'vingt-six', 'béïnn-ti-SSÉÏSS'], ['cincuenta', 'cinquante', 'çinn-KOUÈNN-ta']],
    plural: [['peces', 'les poissons, sans l’article', 'PÉ-çèss'], ['leones', 'les lions, sans l’article', 'lé-O-nèss'], ['ratones', 'les souris, sans l’article', 'rra-TO-nèss']],
    preguntas: [['cuándo', 'quand\u00a0? (dans une question)', 'KOUANN-do'], ['dónde', 'où\u00a0? (dans une question)', 'DONN-dé'], ['quién', 'qui\u00a0? (dans une question)', 'kiènn']],
    serestar: [['están', 'ils sont (quelque part)', 'èss-TANN'], ['estoy', 'je suis (quelque part)', 'èss-TOÏ']],
    viajes: [['quiero', 'je veux', 'KIÈ-ro'], ['puedo', 'je peux', 'POUÉ-do'], ['juegan', 'ils jouent', 'RHOUÉ-gann']],
    pasado: [['comió', 'il a mangé', 'ko-MIO'], ['habló', 'elle a parlé', 'a-BLO'], ['bailé', 'j’ai dansé', 'baï-LÉ']]
  };

  /* ---------- les fiches ---------- */
  var FICHAS = {
    g_numeros: { titre: 'Compter jusqu’à cent', signe: '21 · 31', ex: ['veintiuno, veintidós, veintitrés', 'treinta y uno, treinta y dos', 'cien'], texte: 'De 21 à 29, le nombre s’écrit en un seul mot. À partir de 31, on dit la dizaine, puis « y », puis l’unité. Attention à 60, « sesenta », et 70, « setenta »\u00a0!' },
    g_presente: { titre: 'La fin du verbe dit qui parle', signe: 'yo · tú', ex: ['hablo, hablas, habla, hablamos, habláis, hablan', 'como, comes, come, comemos, coméis, comen', 'vivo, vives, vive, vivimos, vivís, viven'], texte: 'Les verbes finissent en « ar », « er » ou « ir ». On change la fin selon la personne. Comme on l’entend bien, l’espagnol peut se passer du petit mot « yo » ou « tú ».' },
    g_plural: { titre: 'Tout s’accorde', signe: 's · es', ex: ['la flor roja, las flores rojas', 'el pez azul, los peces azules'], texte: 'L’article, le nom et l’adjectif prennent tous la marque du pluriel. Si un nom masculin et un nom féminin sont ensemble, l’adjectif se met au masculin pluriel.' },
    g_preguntas: { titre: 'Les mots qui questionnent', signe: '¿ ?', ex: ['¿qué?, ¿quién?, ¿dónde?', '¿cuándo?, ¿cómo?, ¿por qué?', '¿cuántos?, ¿cuántas?'], texte: 'Dans une question, ces petits mots portent toujours un accent. « Cuántos » s’accorde avec ce que l’on compte\u00a0: « cuántas » devant un nom féminin.' },
    g_hora: { titre: 'Quelle heure est-il\u00a0?', signe: 'y · menos', ex: ['Es la una.', 'Son las tres y cuarto.', 'Son las tres y media.', 'Son las cuatro menos cuarto.'], texte: 'Jusqu’à la demie, on ajoute les minutes avec « y ». Après la demie, on dit l’heure suivante et on enlève des minutes avec « menos ». Une heure se dit au singulier\u00a0: « es la una ».' },
    g_serestar: { titre: 'Deux verbes pour dire être', signe: 'ser · estar', ex: ['soy, eres, es, somos, sois, son', 'estoy, estás, está, estamos, estáis, están'], texte: '« Ser » dit qui l’on est, d’où l’on vient, comment on est toujours. « Estar » dit où l’on se trouve et comment on se sent en ce moment.' },
    g_gustar: { titre: 'Aimer, à l’envers', signe: 'gusta · n', ex: ['Me gusta el queso.', 'Me gustan los gatos.', 'A Leo le gusta bailar.'], texte: 'En espagnol, on dit « le fromage me plaît ». Le verbe suit donc la chose aimée\u00a0: « gusta » pour une seule ou pour une action, « gustan » pour plusieurs. Le petit mot dit à qui cela plaît\u00a0: « me, te, le, nos, os, les ».' },
    g_viajes: { titre: 'Les verbes qui changent', signe: 'o → ue', ex: ['puedo, puedes, puede, podemos, podéis, pueden', 'voy, vas, va, vamos, vais, van', 'Voy a cantar.'], texte: 'Quelques verbes changent de voyelle, sauf avec « nosotros » et « vosotros ». Pour parler de demain, on dit « voy a », puis le verbe entier. Et « a » suivi de « el » devient « al ».' },
    g_pasado: { titre: 'Raconter hier', signe: 'ayer', ex: ['canté, cantaste, cantó, cantamos, cantasteis, cantaron', 'comí, comiste, comió, comimos, comisteis, comieron', 'fui, fuiste, fue, fuimos, fuisteis, fueron'], texte: 'Pour dire ce qu’on a fait hier, la fin du verbe change. Regarde bien l’accent\u00a0: « hablo », c’est je parle\u00a0; « habló », c’est il a parlé.' },
    g_misterio: { titre: 'Le carnet du détective', signe: '¿ … ?', ex: ['más grande que', 'porque', 'pero'], texte: 'Tu ne connais pas tous les mots\u00a0? C’est normal. Cherche ceux que tu connais, puis les petits mots qui aident\u00a0: « porque » donne une raison, « pero » annonce un contraire. La réponse est toujours dans le texte.' }
  };

  /* ---------- la fabrique ---------- */
  function outils(alea) {
    var A = { n: function (n) { return Math.floor(alea() * n); } };
    A.mel = function (t) { var a = t.slice(), i, j, x; for (i = a.length - 1; i > 0; i--) { j = A.n(i + 1); x = a[i]; a[i] = a[j]; a[j] = x; } return a; };
    A.un = function (t) { return t[A.n(t.length)]; };
    A.pris = function (t, n) { return A.mel(t).slice(0, n); };
    // une question : la bonne réponse, puis jusqu'à trois fausses, toutes différentes, chacune avec sa raison
    A.choix = function (o, bon, faux, max) { var vus = {}, l = []; vus[bon] = 1; faux.forEach(function (x) { if (x && x[0] && !vus[x[0]] && l.length < (max || 3)) { vus[x[0]] = 1; l.push({ h: x[0], l: o.l || 'es', pq: x[1] }); } }); o.t = 'choix'; o.bon = bon; o.opts = A.mel([{ h: bon, l: o.l || 'es' }].concat(l)); return o; };
    return A;
  }
  function verbe(A, q, temps, trampa) {
    var v = q[0], p = q[1], l = conj(v, temps), bon = l[p], ici = conj(v, 'presente'), ph = q[2] + ' ' + bon + ' ' + q[3];
    var autres = A.mel([0, 1, 2, 3, 4, 5].filter(function (x) { return x !== p; })).map(function (x) { return [l[x], vaCon(l[x], x)]; });
    if (temps === 'pasado') autres.unshift([ici[p], g(ici[p]) + ', c’est maintenant. Ici, on raconte ce qui est passé.']);
    if (trampa) autres.unshift([trampa, CAMBIO[v]]);
    return A.choix({ c: temps === 'pasado' ? 'C’est du passé\u00a0: touche la bonne forme du verbe.' : 'Touche la forme du verbe qui va avec le sujet.', es: q[2] + ' ___ ' + q[3], fr: q[4], dit: ph, trad: q[4], regle: sujet(q[2], p) + g(v) + ', avec ' + g(QUI[p]) + '\u00a0: ' + g(bon) + '.' }, bon, autres);
  }
  function frase(A, nom) { var q = A.un(FRASES[nom]); return { t: 'frase', q: q.slice(0, 2), extras: q[2].map(function (x) { return x[0]; }), pq: q[2].reduce(function (r, x) { r[x[0]] = x[1]; return r; }, {}) }; }
  function dicta(A, nom) { var q = A.un(DICTADOS[nom]); return { t: 'dicta', es: q[0], fr: q[1], pron: q[2] }; }
  function heures(A) { return [1 + A.n(12), A.un([0, 5, 10, 15, 20, 25, 30, 35, 40, 45, 50, 55])]; }
  function voisines(A, h, m) { var av = h % 12 + 1, ap = (h + 10) % 12 + 1; return A.mel(m && m !== 30 ? [[h, 60 - m], [av, m], [ap, m]] : [[av, m], [ap, m], [h, m ? 0 : 30], [h, 15]]).map(function (x) { return [x[0], x[1]]; }); }
  function duree(n) { return n < 60 ? n + '\u00a0minutes' : n === 60 ? '1\u00a0heure' : n === 120 ? '2\u00a0heures' : '1\u00a0h\u00a0' + (n - 60); }

  var FABRICA = {
    numeros: function (A) {
      var T = [{ t: 'fiche', fiche: 'g_numeros' }], k, n, a, b, r, pas;
      function nombre() { var d = 2 + A.n(8), u = 1 + A.n(9); if (u === d) u = u % 9 + 1; return d * 10 + u; }
      function fausses(x, texte) { var d = Math.floor(x / 10), u = x % 10; return A.mel([u > 1 ? u * 10 + d : 0, d === 6 ? x + 10 : d === 7 ? x - 10 : d < 9 ? x + 10 : x - 10, u < 9 ? x + 1 : x - 1]).concat(d > 2 ? x - 10 : x + 20).filter(function (y) { return y >= 1 && y < 100 && y !== x; }).map(function (y) { return texte(y); }); }
      for (k = 0; k < 2; k++) { n = nombre(); T.push(A.choix({ c: 'Écoute, et touche le bon nombre.', lis: 'Lis, et touche le bon nombre.', oye: num(n), l: 'fr', cols: 4, dit: maj(num(n)) + '.', trad: String(n), regle: g(num(n)) + ' = ' + n + '.' }, String(n), fausses(n, function (y) { return [String(y), y + ' se dit ' + g(num(y)) + '.']; }))); }
      n = nombre(); T.push(A.choix({ c: 'Lis le nombre, et touche le bon mot.', gros: String(n), dit: maj(num(n)) + '.', trad: String(n), regle: n + ' = ' + g(num(n)) + '.' }, num(n), fausses(n, function (y) { return [num(y), g(num(y)) + ', c’est ' + y + '.']; })));
      for (k = 0; k < 3; k++) {
        a = 21 + A.n(35); b = 11 + A.n(18); if (k === 1) { a += b; r = a - b; } else r = a + b;
        T.push(A.choix({ c: 'Calcule en espagnol, et touche le résultat.', es: num(a) + (k === 1 ? ' menos ' : ' más ') + num(b), calcul: [a, k === 1 ? -b : b], dit: maj(num(a)) + (k === 1 ? ' menos ' : ' más ') + num(b) + ' son ' + num(r) + '.', trad: a + (k === 1 ? ' − ' : ' + ') + b + ' = ' + r, regle: g('más') + ', c’est plus\u00a0; ' + g('menos') + ', c’est moins.' }, num(r),
          [r + 10, r - 10, r + 1, r - 1].map(function (y) { return [num(y), g(num(y)) + ', c’est ' + y + '. Calcule encore\u00a0: ' + a + (k === 1 ? ' − ' : ' + ') + b + '.']; })));
      }
      pas = A.un([5, 10, 15, -5, -10]); a = pas > 0 ? 15 + A.n(4) * 5 : 80 + A.n(3) * 5; b = a + 3 * pas;
      T.push(A.choix({ c: 'Trouve la règle, et touche le nombre qui vient ensuite.', es: [a, a + pas, a + 2 * pas].map(num).join(', ') + '…', suite: [a, pas], dit: maj([a, a + pas, a + 2 * pas, b].map(num).join(', ')) + '.', trad: [a, a + pas, a + 2 * pas, b].join(', '), regle: pas > 0 ? 'On ajoute ' + pas + ' à chaque fois.' : 'On enlève ' + -pas + ' à chaque fois.' }, num(b),
        [b + (pas === 10 || pas === -10 ? 5 : 10), b - (pas === 10 || pas === -10 ? 5 : 10), b + 1, b + 2].map(function (y) { return [num(y), g(num(y)) + ', c’est ' + y + '. Regarde de combien on ' + (pas > 0 ? 'avance' : 'recule') + ' à chaque fois.']; })));
      T.push(dicta(A, 'numeros')); return T;
    },
    presente: function (A) {
      var T = [{ t: 'fiche', fiche: 'g_presente' }], faciles = PRESENTE.filter(function (q) { return !/ y /.test(q[2]); }), durs = PRESENTE.filter(function (q) { return / y /.test(q[2]); });
      A.pris(faciles, 3).concat(A.pris(durs, 2)).forEach(function (q) { T.push(verbe(A, q, 'presente')); });
      A.pris(QUIEN, 2).forEach(function (q) {
        var l = conj(q[0], 'presente'), ph = maj(l[q[1]]) + ' ' + q[2];
        T.push(A.choix({ c: 'Le sujet n’est pas dit. Qui fait l’action\u00a0? Regarde la fin du verbe.', es: ph, dit: ph, trad: q[3], regle: 'La fin du verbe suffit\u00a0: ' + vaCon(l[q[1]], q[1]), forme: l[q[1]], verbe: q[0] }, QUI[q[1]], A.mel([0, 1, 2, 3, 4, 5]).filter(function (p) { return p !== q[1]; }).map(function (p) { return [QUI[p], 'Avec ' + g(QUI[p]) + ', on dirait ' + g(l[p]) + '.']; })));
      });
      T.push(frase(A, 'presente')); return T;
    },
    plural: function (A) {
      var T = [{ t: 'fiche', fiche: 'g_plural' }];
      A.pris(PLURAL, 3).forEach(function (q) {
        var m = M[q[0]], art = m.g === 'm' ? 'los' : 'las', autre = m.g === 'm' ? 'las' : 'los', ge = m.g === 'm' ? 'masculin' : 'féminin', a = ajuste(q[1], m.g, 1), inv = ADJ[q[1]] === masc(q[1]), b = art + ' ' + m.pl + ' ', bon = b + a;
        T.push(A.choix({ c: 'Touche le groupe où tout s’accorde.', fr: q[2], dit: maj(bon) + '.', trad: q[2], cols: 2, nom: q[0], adj: q[1], regle: g(m.pl) + ' est ' + ge + ' pluriel\u00a0: ' + g(art) + ', ' + g(a) + '.' }, bon,
          A.mel([[b + ajuste(q[1], m.g, 0), 'Il y en a plusieurs\u00a0: l’adjectif prend aussi la marque du pluriel.'], inv ? [b + (m.g === 'm' ? masc(q[1]).replace(/e$/, '') + 'os' : masc(q[1]).replace(/e$/, '') + 'as'), g(masc(q[1])) + ' ne change pas entre le masculin et le féminin. Il prend juste la marque du pluriel.'] : [b + ajuste(q[1], m.g === 'm' ? 'f' : 'm', 1), g(m.pl) + ' est ' + ge + '\u00a0: l’adjectif aussi.'], [autre + ' ' + m.pl + ' ' + a, g(m.pl) + ' est ' + ge + '\u00a0: ' + g(art) + '.']])));
      });
      A.pris(TODO, 2).forEach(function (q) {
        var m = M[q[0]], art = m.g === 'm' ? 'Los' : 'Las', un = maj(E.el(m)) + ' ' + m.es + ' es ' + ajuste(q[1], m.g, 0) + '.', a = ajuste(q[1], m.g, 1), bon = art + ' ' + m.pl + ' son ' + a + '.';
        T.push(A.choix({ c: 'Il y en a plusieurs\u00a0! Touche la phrase bien mise au pluriel.', es: un, fr: q[2], dit: bon, trad: '', long: true, nom: q[0], adj: q[1], regle: 'Tout change\u00a0: l’article, le nom, le verbe et l’adjectif.' }, bon,
          A.mel([[art + ' ' + m.pl + ' es ' + a + '.', 'Le verbe aussi se met au pluriel\u00a0: ' + g('es') + ' devient ' + g('son') + '.'], [art + ' ' + m.pl + ' son ' + ajuste(q[1], m.g, 0) + '.', 'L’adjectif aussi se met au pluriel.'], [art + ' ' + m.pl + ' son ' + ajuste(q[1], m.g === 'm' ? 'f' : 'm', 1) + '.', g(m.es) + ' est ' + (m.g === 'm' ? 'masculin' : 'féminin') + '\u00a0: l’adjectif aussi.']]), 2));
      });
      A.pris(MEZCLA.filter(function (q) { return M[q[0]].g === M[q[1]].g; }), 1).concat(A.pris(MEZCLA.filter(function (q) { return M[q[0]].g !== M[q[1]].g; }), 1)).forEach(function (q) {
        var x = M[q[0]], y = M[q[1]], c = A.un(['rojo', 'amarillo']), cf = c === 'rojo' ? 'rouges' : 'jaunes', gen = x.g === 'f' && y.g === 'f' ? 'f' : 'm', mix = x.g !== y.g, debut = maj(E.conArt(q[0])) + ' y ' + E.conArt(q[1]) + ' son ', bon = ajuste(c, gen, 1), tr = maj(x.fr) + ' et ' + y.fr + ' sont ' + cf + '.';
        T.push(A.choix({ c: 'Deux choses ensemble\u00a0: touche l’adjectif qui convient.', es: debut + '___.', fr: tr, dit: debut + bon + '.', trad: tr, noms: q, adj: c, regle: mix ? 'Un nom masculin et un nom féminin ensemble\u00a0: on accorde au masculin pluriel.' : 'Deux noms ' + (gen === 'm' ? 'masculins\u00a0: masculin' : 'féminins\u00a0: féminin') + ' pluriel.' }, bon,
          [[ajuste(c, gen === 'm' ? 'f' : 'm', 1), mix ? 'L’un des deux noms est masculin\u00a0: c’est lui qui décide.' : 'Les deux noms sont ' + (gen === 'm' ? 'masculins.' : 'féminins.')], [ajuste(c, 'm', 0), 'Deux choses\u00a0: il faut le pluriel.'], [ajuste(c, 'f', 0), 'Deux choses\u00a0: il faut le pluriel.']]));
      });
      T.push(frase(A, 'plural')); T.push(dicta(A, 'plural')); return T;
    },
    preguntas: function (A) {
      var T = [{ t: 'fiche', fiche: 'g_preguntas' }], mots = Object.keys(SENTIDO);
      A.pris(PREGUNTAS, 3).forEach(function (q) {
        T.push(A.choix({ c: 'Lis la réponse, et touche le mot qui manque dans la question.', es: '— ¿___ ' + q[1] + '? — ' + q[2], fr: q[3], cache: 1, dit: '¿' + q[0] + ' ' + q[1] + '? ' + q[2], trad: q[3], regle: g(q[0]) + ' demande ' + SENTIDO[q[0]] + '.' }, q[0], A.mel(mots.filter(function (x) { return x !== q[0]; })).map(function (x) { return [x, g(x) + ' demande ' + SENTIDO[x] + '.']; })));
      });
      A.pris(CUANTOS, 1).forEach(function (q) {
        var bon = q[0] === 'm' ? 'Cuántos' : 'Cuántas', non = q[0] === 'm' ? 'Cuántas' : 'Cuántos';
        T.push(A.choix({ c: 'Touche le mot qui manque, bien accordé.', es: '— ¿___ ' + q[1] + ' ' + q[2] + '? — ' + q[3], fr: q[4], dit: '¿' + bon + ' ' + q[1] + ' ' + q[2] + '? ' + q[3], trad: q[4], regle: g(q[1]) + ' est ' + (q[0] === 'm' ? 'masculin' : 'féminin') + ' pluriel\u00a0: ' + g(bon) + '.' }, bon, [[non, g(q[1]) + ' est ' + (q[0] === 'm' ? 'masculin' : 'féminin') + '.'], ['Cuánto', g('Cuánto') + ' reste au singulier. Ici, on compte plusieurs choses.'], ['Cuándo', g('Cuándo') + ' demande un moment\u00a0: quand.']]));
      });
      A.pris(AL_REVES, 2).forEach(function (q) { T.push(A.choix({ c: 'Voici la réponse. Quelle était la question\u00a0?', es: q[0], dit: q[1] + ' ' + q[0], trad: q[4], long: true, regle: 'La question et la réponse parlent de la même chose.' }, q[1], [q[2], q[3]])); });
      A.pris(OIDO, 2).forEach(function (q) { T.push(A.choix({ c: 'Écoute la question, et touche la bonne réponse.', lis: 'Lis la question, et touche la bonne réponse.', oye: q[0], cols: 3, dit: q[0] + ' ' + q[1], trad: q[4], regle: 'C’est le mot du début qui dit ce qu’on cherche.' }, q[1], [q[2], q[3]].map(function (x) { return [x[0], g(x[0]) + ' répond à ' + g(x[1])+ '.']; }))); });
      T.push(frase(A, 'preguntas')); T.push(A.n(2) ? dicta(A, 'preguntas') : { t: 'dialogo', nom: 'preguntas' }); return T;
    },
    hora: function (A) {
      var T = [{ t: 'fiche', fiche: 'g_hora' }], k, x, y, d, q, vu = '';
      function nouvelle(ok) { do x = heures(A); while (x.join() === vu || !ok(x[1])); vu = x.join(); return x; }
      for (k = 0; k < 3; k++) {
        x = nouvelle(k === 0 ? function (m) { return m <= 30; } : function (m) { return m > 30; });
        T.push(A.choix({ c: 'Regarde l’horloge. Quelle heure est-il\u00a0?', hora: x, dit: esHora(x[0], x[1]), trad: hFr(x[0], x[1]), cols: 2, regle: x[1] > 30 ? 'Après la demie, on part de l’heure suivante et on enlève des minutes\u00a0: ' + g('menos') + '.' : x[1] ? 'Jusqu’à la demie, on ajoute les minutes\u00a0: ' + g('y') + '.' : 'L’heure juste\u00a0: la grande aiguille est tout en haut.' }, esHora(x[0], x[1]), voisines(A, x[0], x[1]).map(function (z) { return [esHora(z[0], z[1]), g(esHora(z[0], z[1])) + ' C’est ' + hFr(z[0], z[1]) + '.']; })));
      }
      for (k = 0; k < 2; k++) {
        x = nouvelle(k ? function (m) { return m > 30; } : function (m) { return m === 15 || m === 30; });
        T.push(A.choix({ c: 'Écoute l’heure, et touche la bonne horloge.', lis: 'Lis l’heure, et touche la bonne horloge.', oye: esHora(x[0], x[1]), l: 'hora', dit: esHora(x[0], x[1]), trad: hFr(x[0], x[1]), regle: x[1] > 30 ? g('menos') + '\u00a0: on enlève des minutes à l’heure dite.' : g('y') + '\u00a0: on ajoute des minutes à l’heure dite.' }, x.join(':'), voisines(A, x[0], x[1]).map(function (z) { return [z.join(':'), 'Cette horloge dit\u00a0: ' + g(esHora(z[0], z[1])) ]; })));
      }
      for (k = 0; k < 2; k++) {
        x = [1 + A.n(9), A.un([0, 15, 30])]; d = k ? A.un([45, 75, 90]) : A.un([30, 60, 90]); y = x[0] * 60 + x[1] + d; y = [Math.floor(y / 60), y % 60]; q = A.un([['La fiesta empieza', 'La fête commence'], ['El tren sale', 'Le train part'], ['La película empieza', 'Le film commence']]);
        T.push(A.choix({ c: 'Combien de temps faut-il attendre\u00a0?', es: 'Ahora ' + esHora(x[0], x[1]).replace(/^./, function (c) { return c.toLowerCase(); }) + ' ' + q[0] + ' a ' + hora(y[0], y[1]) + '.', l: 'fr', cols: 2, de: x, a: y, dit: q[0] + ' a ' + hora(y[0], y[1]) + '.', trad: 'Il est ' + hFr(x[0], x[1]) + '. ' + q[1] + ' à ' + hFr(y[0], y[1]) + '.', regle: 'De ' + hFr(x[0], x[1]) + ' à ' + hFr(y[0], y[1]) + ', il y a ' + duree(d) + '.' }, duree(d),
          A.mel([30, 45, 60, 75, 90, 120].filter(function (z) { return z !== d; })).map(function (z) { return [duree(z), 'Trouve d’abord les deux heures en français. Puis compte de l’une à l’autre.']; })));
      }
      T.push(frase(A, 'hora')); return T;
    },
    serestar: function (A) {
      var T = [{ t: 'fiche', fiche: 'g_serestar' }], S = conj('ser', 'presente'), H = conj('estar', 'presente'), l;
      function question(p, avant, apres, raison, fr, autreSens) {
        var v = RAZON[raison][0], bon = (v === 'ser' ? S : H)[p], non = (v === 'ser' ? H : S)[p], p2 = A.un([0, 1, 2, 3, 4, 5].filter(function (x) { return x !== p; })), p3 = A.un([0, 1, 2, 3, 4, 5].filter(function (x) { return x !== p && x !== p2; })), ph = avant + ' ' + bon + ' ' + apres;
        var pourquoi = autreSens ? 'Avec ' + g(v === 'ser' ? 'estar' : 'ser') + ', la phrase voudrait dire\u00a0: ' + autreSens : RAZON[raison][1] + ': il faut ' + g(v) + '.';
        return A.choix({ c: autreSens ? 'Attention, le verbe change le sens du mot\u00a0! Lis bien le français.' : g('ser').replace(/<[^>]+>/g, '') + ' ou ' + g('estar').replace(/<[^>]+>/g, '') + '\u00a0? Touche le mot qui manque.', es: avant + ' ___ ' + apres, fr: fr, dit: ph, trad: fr, raison: raison, regle: sujet(avant === 'Hoy' ? '' : avant, p).replace(/^«.Madrid.*$/, '') + RAZON[raison][1] + ': ' + g(v) + '.' }, bon, [[non, pourquoi], [(v === 'ser' ? S : H)[p2], vaCon((v === 'ser' ? S : H)[p2], p2)], [(v === 'ser' ? H : S)[p3], vaCon((v === 'ser' ? H : S)[p3], p3) + ' ' + pourquoi]]);
      }
      l = A.pris(SERESTAR.filter(function (q) { return RAZON[q[3]][0] === 'ser'; }), 3).concat(A.pris(SERESTAR.filter(function (q) { return RAZON[q[3]][0] === 'estar'; }), 3));
      A.mel(l).forEach(function (q) { T.push(question(q[0], q[1], q[2], q[3], q[4])); });
      A.pris(DOBLE, 2).forEach(function (q) { T.push(question(q[0], q[1], q[2], q[3], q[4], q[5])); });
      T.push(frase(A, 'serestar')); T.push(A.n(2) ? dicta(A, 'serestar') : { t: 'dialogo', nom: 'serestar' }); return T;
    },
    gustar: function (A) {
      var T = [{ t: 'fiche', fiche: 'g_gustar' }], P = Object.keys(PRON);
      A.pris(GUSTAR.filter(function (q) { return !/ y /.test(q[0]); }), 3).concat(A.pris(GUSTAR.filter(function (q) { return / y /.test(q[0]); }), 1)).forEach(function (q) {
        var v = q[3] ? 'gustan' : 'gusta', nv = q[3] ? 'gusta' : 'gustan', np = A.un(P.filter(function (x) { return x !== q[1]; })), bon = q[1] + ' ' + v, action = !/ /.test(q[2]), ph = q[0] + ' ' + bon + ' ' + q[2] + '.', nombre = action ? 'Une action compte pour une seule chose\u00a0: ' + g('gusta') + '.' : g(q[2]) + ' est au ' + (q[3] ? 'pluriel' : 'singulier') + '\u00a0: ' + g(v) + '.', qui = g(np) + ', c’est pour ' + PRON[np] + '.';
        T.push(A.choix({ c: 'À qui cela plaît-il\u00a0? Combien de choses\u00a0? Touche ce qui manque.', es: q[0] + ' ___ ' + q[2] + '.', fr: q[4], dit: ph, trad: q[4], cols: 2, regle: g(q[1]) + ', c’est pour ' + PRON[q[1]] + '. ' + nombre }, bon, [[q[1] + ' ' + nv, nombre], [np + ' ' + v, qui], [np + ' ' + nv, qui + ' ' + nombre]]));
      });
      A.pris(TAMBIEN, 2).forEach(function (q) {
        var non = /^No /.test(q[0]), gu = /gusta/.test(q[0]);
        T.push(A.choix({ c: 'Réponds à Luz\u00a0!', es: q[0], fr: q[2], dit: q[0] + ' ' + q[1], trad: q[2], cols: 2, regle: 'Après une phrase ' + (non ? 'avec ' + g('no') + ', on répond ' + g('tampoco') : 'sans ' + g('no') + ', on répond ' + g('también')) + '. Avec ' + (gu ? g('me gusta') + ', on dit ' + g('a mí') : 'un autre verbe, on dit ' + g('yo')) + '.' }, q[1], ['A mí también.', 'A mí tampoco.', 'Yo también.', 'Yo tampoco.'].map(function (x) {
          var n2 = /tampoco/.test(x) !== non, g2 = /^A/.test(x) !== gu; return [x, (n2 ? g('tampoco') + ' veut dire non plus, ' + g('también') + ' veut dire aussi. ' : '') + (g2 ? gu ? 'Avec ' + g('me gusta') + ', c’est ' + g('a mí') + '.' : 'Ici, le verbe n’est pas ' + g('gustar') + '\u00a0: on dit ' + g('yo') + '.' : '')]; })));
      });
      A.pris(GUSTOS, 2).forEach(function (q) { T.push(A.choix({ c: q[1], oye: q[0], l: 'fr', cols: 3, dit: q[0], trad: q[4], regle: q[3] }, q[2][0], q[2].slice(1).map(function (x) { return [x, 'Écoute encore\u00a0: ' + g(q[0])]; }))); });
      T.push(frase(A, 'gustar')); return T;
    },
    viajes: function (A) {
      var T = [{ t: 'fiche', fiche: 'g_viajes' }], V = conj('ir', 'presente');
      A.pris(IRREGULARES, 3).forEach(function (q) { T.push(verbe(A, q, 'presente', TRAMPAS[q[0] + q[1]])); });
      A.pris(FUTURO, 2).forEach(function (q) {
        var p = q[0], bon = V[p] + ' a ' + q[2], p2 = A.un([0, 1, 2, 3, 4, 5].filter(function (x) { return x !== p; })), ph = q[1] + ' ' + bon + ' ' + q[3];
        T.push(A.choix({ c: 'C’est pour demain\u00a0: touche ce qui manque.', es: q[1] + ' ___ ' + q[3], fr: q[4], dit: ph, trad: q[4], cols: 2, futur: [p, q[2]], regle: g(V[p]) + ', puis ' + g('a') + ', puis le verbe entier\u00a0: ' + g(q[2]) + '.' }, bon, A.mel([[V[p] + ' ' + q[2], 'Il manque le petit mot ' + g('a') + '.'], [V[p] + ' a ' + conj(q[2], 'presente')[p], 'Après ' + g(V[p] + ' a') + ', le verbe reste entier\u00a0: il finit par ' + q[2].slice(-2) + '.'], [V[p2] + ' a ' + q[2], vaCon(V[p2], p2)]])));
      });
      A.pris(LUGARES, 2).forEach(function (q) {
        var ge = q[3] === 'm' ? 'masculin' : 'féminin', vers = /^a/.test(q[1]);
        T.push(A.choix({ c: 'Touche ce qui manque devant le lieu.', es: q[0] + ' ___ ' + q[2] + '.', fr: q[4], dit: q[0] + ' ' + q[1] + ' ' + q[2] + '.', trad: q[4], cols: 4, genre: q[3], regle: q[3] === 'm' ? g(vers ? 'a' : 'de') + ' et ' + g('el') + ' se collent\u00a0: ' + g(q[1]) + '.' : 'Devant un nom féminin, on garde les deux mots\u00a0: ' + g(q[1]) + '.' }, q[1], ['al', 'a la', 'del', 'de la'].map(function (x) {
          var v2 = /^a/.test(x) !== vers, g2 = /la$/.test(x) !== (q[3] === 'f'); return [x, (v2 ? g('a') + ' dit où l’on va, ' + g('de') + ' dit d’où l’on vient. ' : '') + (g2 ? g(q[2]) + ' est ' + ge + '.' : '')]; })));
      });
      T.push(frase(A, 'viajes')); T.push(dicta(A, 'viajes')); return T;
    },
    pasado: function (A) {
      var T = [{ t: 'fiche', fiche: 'g_pasado' }];
      A.pris(PASADO, 3).forEach(function (q) { T.push(verbe(A, q, 'pasado')); });
      A.pris(CUANDO, 1).forEach(function (q) { T.push(A.choix({ c: 'Regarde le verbe, et touche le bon moment.', es: '___ ' + q[0], fr: '', dit: q[1] + ' ' + q[0], trad: q[4], cols: 3, regle: g(q[1]) + ', c’est ' + MOMENTO[q[1]] + '.' }, q[1], [q[2], q[3]].map(function (x) { return [x, g(x) + ', c’est ' + MOMENTO[x] + '.']; }))); });
      A.pris(ACENTO, 2).forEach(function (q) {
        var pr = conj(q[0], 'presente'), pa = conj(q[0], 'pasado'), l = [[pr[0], 'moi, maintenant'], [pa[2], 'lui ou elle, hier'], [pa[0], 'moi, hier'], [pr[2], 'lui ou elle, maintenant']], bon = l.filter(function (x) { return x[0] === q[2]; })[0], ph = q[1] + ' ' + q[2] + ' ' + q[3];
        T.push(A.choix({ c: 'Un accent change tout\u00a0! Touche la bonne forme.', es: q[1] + ' ___ ' + q[3], fr: q[4], dit: ph, trad: q[4], acento: q[0], regle: g(q[2]) + '\u00a0: ' + bon[1] + '.' }, q[2], l.map(function (x) { return [x[0], g(x[0]) + '\u00a0: ' + x[1] + '.']; })));
      });
      A.pris(TIEMPOS, 3).forEach(function (q) { T.push(A.choix({ c: 'Écoute bien le verbe. Quand cela se passe-t-il\u00a0?', lis: 'Lis bien le verbe. Quand cela se passe-t-il\u00a0?', oye: q[0], l: 'fr', cols: 3, dit: q[0], trad: q[2], regle: ['La fin du verbe est celle du passé.', 'Le verbe est au présent.', 'On entend ' + g('ir a') + ' et le verbe entier\u00a0: c’est pour plus tard.'][q[1]] }, CUANDOS[q[1]], CUANDOS.map(function (x, i) { return [x, ['Au passé, on dirait\u00a0: ' + g('comí') + ', ' + g('fui') + ', ' + g('canté') + '.', 'Au présent, on dirait\u00a0: ' + g('como') + ', ' + g('voy') + ', ' + g('canto') + '.', 'Pour plus tard, on dirait\u00a0: ' + g('voy a comer') + ', ' + g('voy a ir') + '.'][i]]; }))); });
      T.push(frase(A, 'pasado')); T.push(dicta(A, 'pasado')); return T;
    },
    misterio: function (A) {
      var T = [{ t: 'fiche', fiche: 'g_misterio' }];
      A.pris(TEXTOS, 4).forEach(function (x, i) {
        [x[2], x[3]].forEach(function (q, j) { T.push(A.choix({ c: q[0], texto: x[0], oculto: i === 3, l: q[1], cols: q[1] === 'fr' ? 0 : 3, long: q[1] === 'fr' || q[2].length > 14, dit: j ? '' : x[0], trad: j ? x[1] : '', regle: q[5] }, q[2], [q[3], q[4]])); });
      });
      T.push(frase(A, 'misterio')); T.push({ t: 'dialogo', nom: 'misterio' }); return T;
    }
  };

  var ETAPES = [
    { id: 'numeros', nom: 'La grande tombola', sujet: 'compter jusqu’à cent', icone: 'n20', f: '#3f8fe0' }, { id: 'presente', nom: 'La ronde', sujet: 'les verbes au présent', icone: 'hermano', f: '#2fa8a0' },
    { id: 'plural', nom: 'Le grand marché', sujet: 'tout accorder', icone: 'fresa', f: '#3fae5a' }, { id: 'preguntas', nom: 'Le stand des questions', sujet: 'demander et répondre', icone: 'raton', f: '#8a4fd0' },
    { id: 'hora', nom: 'L’horloge du village', sujet: 'dire l’heure', icone: 'buenasnoches', f: '#e0a21a' }, { id: 'serestar', nom: 'Les deux miroirs', sujet: 'ser et estar', icone: 'mano', f: '#6a56d6' },
    { id: 'gustar', nom: 'La table des goûts', sujet: 'à chacun ses goûts', icone: 'megusta', f: '#ff6fa5' }, { id: 'viajes', nom: 'Le petit train', sujet: 'aller, vouloir, pouvoir', icone: 'montana', f: '#f08a24' },
    { id: 'pasado', nom: 'Le mur des souvenirs', sujet: 'raconter hier', icone: 'abuelo', f: '#c9366f' }, { id: 'misterio', nom: 'Le détective', sujet: 'lire et écouter une histoire', icone: 'sombrero', f: '#e8423c' }
  ];
  var AGES = [8.4, 8.8, 9.2, 9.6, 10, 10.4, 10.8, 11.2, 11.6, 12];      // le niveau où chaque stand s'apprend d'habitude
  function prepara(id, alea) { return FABRICA[id](outils(alea || Math.random)); }

  var api = { ETAPES: ETAPES, AGES: AGES, FICHAS: FICHAS, DIALOGOS: DIALOGOS, DICTADOS: DICTADOS, FRASES: FRASES, prepara: prepara, num: num, esHora: esHora, conj: conj,
    brut: { PRESENTE: PRESENTE, QUIEN: QUIEN, IRREGULARES: IRREGULARES, TRAMPAS: TRAMPAS, FUTURO: FUTURO, LUGARES: LUGARES, SERESTAR: SERESTAR, DOBLE: DOBLE, RAZON: RAZON, PREGUNTAS: PREGUNTAS, CUANTOS: CUANTOS, AL_REVES: AL_REVES, OIDO: OIDO, GUSTAR: GUSTAR, GUSTOS: GUSTOS, TAMBIEN: TAMBIEN, PASADO: PASADO, CUANDO: CUANDO, ACENTO: ACENTO, TIEMPOS: TIEMPOS, TEXTOS: TEXTOS, MEZCLA: MEZCLA, PLURAL: PLURAL, TODO: TODO } };
  if (typeof module !== 'undefined' && module.exports) module.exports = api; else window.FiestaGrandes = api;
})();
