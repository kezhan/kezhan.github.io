#!/usr/bin/env node
// node jeu-espagnol/verifier.js : contrôle tout l'espagnol du jeu et la cohérence des défis. Sort avec le code 1 au moindre souci.
//   1. le vocabulaire : chaque nom est comparé à un dictionnaire écrit à la main ci-dessous (genre et pluriel), indépendant de donnees.js ;
//   2. l'orthographe : chaque mot de chaque phrase espagnole (données, phrases fabriquées par le jeu, phrases écrites dans jeu.js) doit être dans le lexique ;
//   3. la ponctuation : tout « ? » a son « ¿ », tout « ! » a son « ¡ », les phrases commencent par une majuscule ;
//   4. les accords : article et nom, « un / una », couleur et nom, « gusta / gustan », « cuesta / cuestan » ;
//   5. le sens de chaque mot, et sa prononciation écrite, qui doit suivre l'accent d'Espagne (« ç » pour z et c doux, « ss » pour s) ;
//   6. la série des grands stands (grands.js) : chaque question est fabriquée des centaines de fois et sa réponse recalculée ici, avec d'autres tables ;
//   7. les défis : une seule bonne réponse, des pièges tous différents d'elle, des images qui existent, des mots qu'on peut écrire avec le clavier du jeu.
'use strict';
var fs = require('fs'), path = require('path');
var E = require('./donnees.js'), G = require('./dessins.js'), GR = require('./grands.js'), M = E.MOTS, TH = E.THEMES;
var soucis = 0, faits = 0;
function dit(ok, texte) { faits++; if (!ok) { soucis++; console.log('  ECHEC ' + texte); } return !!ok; }

// ───────── le dictionnaire, écrit à la main : nom → [genre, pluriel] ('' : pas de pluriel dans le jeu) ─────────
var NOMS = {
  'perro': ['m', 'perros'], 'gato': ['m', 'gatos'], 'caballo': ['m', 'caballos'], 'vaca': ['f', 'vacas'], 'cerdo': ['m', 'cerdos'], 'gallina': ['f', 'gallinas'], 'pato': ['m', 'patos'], 'conejo': ['m', 'conejos'],
  'oveja': ['f', 'ovejas'], 'burro': ['m', 'burros'], 'pájaro': ['m', 'pájaros'], 'pez': ['m', 'peces'], 'ratón': ['m', 'ratones'],
  'mamá': ['f', 'mamás'], 'papá': ['m', 'papás'], 'hermano': ['m', 'hermanos'], 'hermana': ['f', 'hermanas'], 'abuelo': ['m', 'abuelos'], 'abuela': ['f', 'abuelas'], 'bebé': ['m', 'bebés'],
  'manzana': ['f', 'manzanas'], 'plátano': ['m', 'plátanos'], 'naranja': ['f', 'naranjas'], 'fresa': ['f', 'fresas'], 'pera': ['f', 'peras'], 'limón': ['m', 'limones'], 'sandía': ['f', 'sandías'], 'piña': ['f', 'piñas'],
  'melocotón': ['m', 'melocotones'], 'uvas': ['f', ''],
  'pan': ['m', 'panes'], 'queso': ['m', 'quesos'], 'leche': ['f', ''], 'huevo': ['m', 'huevos'], 'tomate': ['m', 'tomates'], 'agua': ['f', ''], 'arroz': ['m', ''], 'pollo': ['m', 'pollos'], 'chocolate': ['m', 'chocolates'],
  'zumo': ['m', 'zumos'], 'pastel': ['m', 'pasteles'], 'helado': ['m', 'helados'],
  'globo': ['m', 'globos'], 'sombrero': ['m', 'sombreros'], 'flor': ['f', 'flores'], 'camiseta': ['f', 'camisetas'],
  'niño': ['m', 'niños'], 'niña': ['f', 'niñas'], 'araña': ['f', 'arañas'], 'montaña': ['f', 'montañas'], 'España': ['f', ''],
  'guitarra': ['f', 'guitarras'], 'elefante': ['m', 'elefantes'], 'tigre': ['m', 'tigres'], 'león': ['m', 'leones'], 'música': ['f', ''], 'mano': ['f', 'manos'],
  // les grands stands
  'libro': ['m', ''], 'parque': ['m', ''], 'mercado': ['m', ''], 'cine': ['m', ''], 'playa': ['f', ''], 'escuela': ['f', ''], 'plaza': ['f', ''], 'estación': ['f', ''], 'puerta': ['f', ''], 'película': ['f', ''], 'carta': ['f', ''], 'cama': ['f', ''], 'clase': ['f', ''], 'tren': ['m', ''], 'médico': ['m', ''],
  'billete': ['m', ''], 'plato': ['m', ''], 'cola': ['f', ''], 'capital': ['f', ''], 'paella': ['f', ''], 'fiebre': ['f', ''], 'hambre': ['f', ''], 'hora': ['f', ''], 'color': ['m', ''], 'animal': ['m', 'animales'],
  'lunes': ['m', ''], 'martes': ['m', ''], 'miércoles': ['m', ''], 'jueves': ['m', ''], 'viernes': ['m', ''], 'sábado': ['m', ''], 'domingo': ['m', ''],
  'enero': ['m', ''], 'febrero': ['m', ''], 'marzo': ['m', ''], 'abril': ['m', ''], 'mayo': ['m', ''], 'junio': ['m', ''], 'julio': ['m', ''], 'agosto': ['m', ''], 'septiembre': ['m', ''], 'octubre': ['m', ''], 'noviembre': ['m', ''], 'diciembre': ['m', '']
};
// d'autres noms qui apparaissent dans les phrases, avec leur genre (pour contrôler l'article placé devant)
var AUTRES_NOMS = { 'fiesta': 'f', 'años': 'm', 'euros': 'm', 'amigo': 'm', 'casa': 'f', 'árbol': 'm', 'mesa': 'f', 'vaso': 'm', 'nombre': 'm', 'tabla': 'f', 'número': 'm', 'vuelta': 'f', 'tiempo': 'm', 'cumpleaños': 'm', 'gusto': 'm', 'noches': 'f', 'días': 'm', 'palmas': 'f', 'manos': 'f', 'patas': 'f' };
var COULEURS = { 'rojo': 'roja', 'azul': 'azul', 'verde': 'verde', 'amarillo': 'amarilla', 'naranja': 'naranja', 'rosa': 'rosa', 'morado': 'morada', 'blanco': 'blanca', 'negro': 'negra', 'marrón': 'marrón' };
var NOMBRES = ['uno', 'dos', 'tres', 'cuatro', 'cinco', 'seis', 'siete', 'ocho', 'nueve', 'diez', 'once', 'doce', 'trece', 'catorce', 'quince', 'dieciséis', 'diecisiete', 'dieciocho', 'diecinueve', 'veinte'];
// tous les autres mots permis (en minuscules), avec leurs accents
var MOTS_OUTILS = ('son hola adiós gracias por favor buenos buenas sí no me te gusta gustan el la los las un una y a de del al en es mi tu ' +
  'soy eres tengo tienes tiene llamo llamas quiero cuesta cuestan cuánto cuántos cómo qué tal hace hoy mañana está nublado llueve nieva sol calor frío viento ' +
  'yo tú él ella muy bien bravo genial perfecto otra vez mucho muchas hasta luego nada aquí algo más vamos feliz luz leo doy arriba abajo ' +
  // les grands stands : verbes, questions, adjectifs, petits mots
  'hablo hablas habla hablamos habláis hablan como comes come comemos coméis comen vivo vives vive vivimos vivís viven bebo bebes bebe bebemos bebéis beben canto cantas canta cantamos cantáis cantan bailo bailas baila bailamos bailáis bailan escribo escribes escribe escribimos escribís escriben ' +
  'canté cantaste cantó cantasteis cantaron comí comiste comió comisteis comieron fui fuiste fue fuimos fuisteis fueron hablé habló bailé escribí escribiste escribió bebió voy vas va van vais hago haces hacemos hacéis hacen quieres quiere queremos queréis quieren puedo puedes puede podemos podéis pueden juego juegas juega jugamos jugáis juegan ' +
  'mí o fiestas ellas día mis amiga amigos hacer vivir minutos español mucha rojos rojas negros negras blancos blancas amarillos amarillas azules verdes ' +
  'somos sois estoy estás estamos estáis están cantar bailar comer beber hablar jugar escribir ir visitar gustar querer poder estar ' +
  'veintiuno veintidós veintitrés veinticuatro veinticinco veintiséis veintisiete veintiocho veintinueve treinta cuarenta cincuenta sesenta setenta ochenta noventa cien más menos cuarto media ' +
  'quién dónde cuándo cuál cuántas con para porque pero debajo ese ayer anoche pasado ahora también tampoco nosotros vosotros ellos les le nos os ti todos su que ' +
  'cansado cansada contentos contento enfermos enfermo abierta simpática aburrido aburrida lista listos triste pequeño pequeña pequeños pequeñas grande grandes bonitas gris larga vacío alta pobre ' +
  'vamos vengo venimos hay sale empieza llama llaman compran mira luna ana maría pablo luis leo madrid melocotones quieres euros se ' +
  'largo subir salir ancho ser tener méxico argentina colombia perú chile cuba').split(' ');
var LEXIQUE = {};
Object.keys(NOMS).forEach(function (n) { LEXIQUE[n.toLowerCase()] = 1; if (NOMS[n][1]) LEXIQUE[NOMS[n][1]] = 1; });
Object.keys(AUTRES_NOMS).concat(NOMBRES, MOTS_OUTILS).forEach(function (n) { LEXIQUE[n] = 1; });
Object.keys(COULEURS).forEach(function (c) { LEXIQUE[c] = 1; LEXIQUE[COULEURS[c]] = 1; });
function genreDe(nom) { var n = nom, k; if (NOMS[n]) return NOMS[n][0]; if (AUTRES_NOMS[n]) return AUTRES_NOMS[n]; for (k in NOMS) if (NOMS[k][1] === n) return NOMS[k][0]; return ''; }
function estPluriel(nom) { if (nom === 'uvas' || /^(años|euros|noches|días|palmas|manos|patas|amigos|minutos)$/.test(nom)) return true; for (var k in NOMS) if (NOMS[k][1] === nom) return true; return false; }

// ───────── une phrase espagnole : orthographe, ponctuation, article et nom ─────────
var vues = {}, nbPhrases = 0;
function mots(t) { return t.replace(/[¿?¡!.,…—→=·]/g, ' ').split(/\s+/).filter(Boolean); }
function phrase(t, ou, o) {
  o = o || {};
  if (typeof t !== 'string' || !t) { dit(false, ou + ' : phrase vide'); return; }
  if (vues[t + '|' + (o.entiere ? 1 : 0)]) return; vues[t + '|' + (o.entiere ? 1 : 0)] = 1; nbPhrases++;
  var l = mots(t), i, w, g, art;
  l.forEach(function (w) { dit(LEXIQUE[w.toLowerCase()] || LEXIQUE[w], ou + ' : mot inconnu « ' + w + ' » dans « ' + t + ' »'); });
  // les signes vont par deux, dans l'ordre
  var pile = [], ok = true;
  Array.from(t).forEach(function (c) { if (c === '¿' || c === '¡') pile.push(c); else if (c === '?') ok = ok && pile.pop() === '¿'; else if (c === '!') ok = ok && pile.pop() === '¡'; });
  dit(ok && !pile.length, ou + ' : signes ¿ ? ¡ ! mal appariés dans « ' + t + ' »');
  dit(!/\s[?!.,]|[¿¡]\s|\s\s|^\s|\s$/.test(t), ou + ' : espace mal placée dans « ' + t + ' »');
  if (o.entiere) {
    dit(/[.?!]$/.test(t), ou + ' : pas de ponctuation finale dans « ' + t + ' »');
    t.split(/(?<=[.?!])\s+/).forEach(function (s) { var c = s.replace(/^[¿¡]/, '').charAt(0); dit(c === c.toUpperCase() && c !== c.toLowerCase(), ou + ' : pas de majuscule au début de « ' + s + ' »'); });
  }
  // l'article (ou « mi », un nombre) et le nom qui suit
  for (i = 0; i < l.length - 1; i++) {
    art = l[i].toLowerCase(); w = l[i + 1]; g = genreDe(w) || genreDe(w.toLowerCase()); if (!g) continue;
    if (art === 'el' || art === 'la' || art === 'los' || art === 'las') {
      if (w === 'agua') dit(art === 'el', ou + ' : on dit « el agua » dans « ' + t + ' »');
      else dit(art === (estPluriel(w) ? (g === 'm' ? 'los' : 'las') : (g === 'm' ? 'el' : 'la')), ou + ' : article « ' + art + ' » devant « ' + w + ' » (' + g + (estPluriel(w) ? ', pluriel' : '') + ') dans « ' + t + ' »');
    }
    if (art === 'un' || art === 'una') dit(!estPluriel(w) && art === (g === 'm' ? 'un' : 'una'), ou + ' : « ' + art + ' » devant « ' + w + ' » dans « ' + t + ' »');
    if (NOMBRES.indexOf(art) >= 1) dit(estPluriel(w), ou + ' : après « ' + art + ' », le nom doit être au pluriel dans « ' + t + ' »');
  }
  // gusta / gustan, cuesta / cuestan : le verbe suit le nombre de ce qu'on aime ou de ce qu'on achète
  var v = /\b(gusta|gustan|cuesta|cuestan) (el|la|los|las) /.exec(t.toLowerCase());
  if (v) dit(/n$/.test(v[1]) === /s$/.test(v[2]), ou + ' : « ' + v[1] + ' » ne va pas avec « ' + v[2] + ' » dans « ' + t + ' »');
  // une couleur juste après un nom s'accorde avec lui
  for (i = 1; i < l.length; i++) {
    var avant = l[i - 1].toLowerCase(), c = l[i].toLowerCase(), base = Object.keys(COULEURS).filter(function (k) { return k === c || COULEURS[k] === c; })[0];
    if (!base || !NOMS[avant] && !NOMS[l[i - 1]]) { if (base && avant === 'es' && i >= 2) { g = genreDe(l[i - 2]); if (g) dit(c === (g === 'm' ? base : COULEURS[base]), ou + ' : la couleur « ' + c + ' » ne s’accorde pas dans « ' + t + ' »'); } continue; }
    if (c === 'naranja' && i + 1 === l.length && false) continue;
    g = genreDe(l[i - 1]) || genreDe(avant); dit(c === (g === 'm' ? base : COULEURS[base]), ou + ' : la couleur « ' + c + ' » ne s’accorde pas avec « ' + l[i - 1] + ' » dans « ' + t + ' »');
  }
}

console.log('Le vocabulaire');
var ids = Object.keys(M), parEs = {};
ids.forEach(function (id) {
  var m = M[id], n = NOMS[m.es];
  dit(m.id === id && m.es && m.fr && m.pron && m.theme, id + ' : fiche incomplète');
  dit(m.es === m.es.normalize('NFC') && !/[’'`´]/.test(m.es), id + ' : écriture douteuse « ' + m.es + ' »');
  if (m.g) {
    if (dit(!!n, id + ' : « ' + m.es + ' » n’est pas dans le dictionnaire du vérificateur')) {
      dit(n[0] === m.g, id + ' : genre « ' + m.g + ' » dans le jeu, « ' + n[0] + ' » dans le dictionnaire');
      dit(n[1] === m.pl, id + ' : pluriel « ' + m.pl + ' » dans le jeu, « ' + n[1] + ' » dans le dictionnaire');
      if (m.pl) dit(E.plurielDe(m.es) === m.pl, id + ' : la règle du pluriel donne « ' + E.plurielDe(m.es) + ' », pas « ' + m.pl + ' »');
    }
    dit((id === 'agua') === (m.el === 'el'), id + ' : seule « agua » prend « el » en étant féminin');
    dit(E.pluriel(m) === (id === 'uvas'), id + ' : pluriel inattendu');
    phrase(E.conArt(id), 'conArt(' + id + ')'); if (!E.pluriel(m) && id !== 'agua' && !m.nu) phrase(E.conUn(id), 'conUn(' + id + ')');
  } else {
    dit(!NOMS[m.es] || m.theme === 'colores' || m.theme === 'enie', id + ' : « ' + m.es + ' » est un nom, son genre manque');
    phrase(m.es, 'mot ' + id, { entiere: m.theme === 'tiempo' });
  }
  if (m.theme === 'colores') { dit(COULEURS[m.es] === m.f, id + ' : féminin « ' + m.f + ' », attendu « ' + COULEURS[m.es] + ' »'); dit(/^#[0-9a-f]{6}$/.test(m.hex), id + ' : teinte'); }
  if (m.theme === 'numeros') dit(NOMBRES[m.n - 1] === m.es, id + ' : le nombre ' + m.n + ' s’écrit « ' + NOMBRES[m.n - 1] + ' »');
  if (m.img) dit(G.existe(m.img), id + ' : dessin « ' + m.img + ' » absent');
  // la prononciation : dans chaque mot de plusieurs syllabes, une syllabe appuyée (en capitales) et une seule
  m.pron.split(' ').forEach(function (w) {
    var syl = w.split('-'), fortes = syl.filter(function (s) { return s === s.toUpperCase() && s !== s.toLowerCase(); }).length;
    dit(syl.length === 1 ? fortes <= 1 : fortes === 1, id + ' : prononciation « ' + m.pron + ' », syllabe appuyée de « ' + w + ' »');
  });
  dit(!parEs[m.es + '|' + m.theme], id + ' : en double dans son thème'); parEs[m.es + '|' + m.theme] = 1;
});
dit(ids.filter(function (id) { return M[id].g; }).length >= 70, 'moins de 70 noms');
Object.keys(TH).forEach(function (t) { TH[t].forEach(function (id) { dit(M[id] && M[id].theme === t, 'thème ' + t + ' : ' + id); }); });
// les accents : les mots du jeu qui en portent un doivent le porter (liste écrite à la main)
['adiós', 'buenos días', 'sí', 'marrón', 'dieciséis', 'pájaro', 'ratón', 'mamá', 'papá', 'bebé', 'plátano', 'limón', 'sandía', 'piña', 'melocotón', 'Hace frío.', 'Está nublado.', 'miércoles', 'sábado', 'niño', 'niña', 'araña', 'montaña', 'España', 'mañana', 'león', 'música'].forEach(function (w) {
  dit(ids.some(function (id) { return M[id].es === w; }), 'le mot « ' + w + ' » manque ou a perdu son accent');
});
dit(!ids.some(function (id) { return /^[A-ZÁÉÍÓÚÑ]/.test(M[id].es) && M[id].theme !== 'tiempo' && id !== 'espana'; }), 'majuscule en trop : en espagnol, les jours et les mois s’écrivent en minuscules');

// ───────── le sens de chaque mot, relu dans les dictionnaires (voir outils-jeux/sources.md) ─────────
var SENS = {}; ('hola=bonjour, salut|adios=au revoir|gracias=merci|porfavor=s’il te plaît|buenosdias=bonjour (le matin)|buenasnoches=bonne nuit|si=oui|no=non|rojo=rouge|azul=bleu|verde=vert|amarillo=jaune|' +
  'naranja_c=orange|rosa=rose|morado=violet|blanco=blanc|negro=noir|marron=marron|n1=un|n2=deux|n3=trois|n4=quatre|n5=cinq|n6=six|n7=sept|n8=huit|n9=neuf|n10=dix|n11=onze|n12=douze|n13=treize|' +
  'n14=quatorze|n15=quinze|n16=seize|n17=dix-sept|n18=dix-huit|n19=dix-neuf|n20=vingt|perro=le chien|gato=le chat|caballo=le cheval|vaca=la vache|cerdo=le cochon|gallina=la poule|pato=le canard|' +
  'conejo=le lapin|oveja=la brebis|burro=l’âne|pajaro=l’oiseau|pez=le poisson|raton=la souris|mama=maman|papa=papa|hermano=le frère|hermana=la sœur|abuelo=le grand-père|abuela=la grand-mère|' +
  'bebe=le bébé|manzana=la pomme|platano=la banane|naranja=l’orange|fresa=la fraise|pera=la poire|limon=le citron|sandia=la pastèque|pina=l’ananas|melocoton=la pêche|uvas=le raisin|pan=le pain|' +
  'queso=le fromage|leche=le lait|huevo=l’œuf|tomate=la tomate|agua=l’eau|arroz=le riz|pollo=le poulet|chocolate=le chocolat|zumo=le jus de fruits|pastel=le gâteau|helado=la glace|' +
  'sol=Il y a du soleil.|calor=Il fait chaud.|frio=Il fait froid.|viento=Il y a du vent.|llueve=Il pleut.|nieva=Il neige.|nublado=Il y a des nuages.|lunes=lundi|martes=mardi|miercoles=mercredi|' +
  'jueves=jeudi|viernes=vendredi|sabado=samedi|domingo=dimanche|enero=janvier|febrero=février|marzo=mars|abril=avril|mayo=mai|junio=juin|julio=juillet|agosto=août|septiembre=septembre|' +
  'octubre=octobre|noviembre=novembre|diciembre=décembre|globo=le ballon|sombrero=le chapeau|flor=la fleur|camiseta=le tee-shirt|nino=le petit garçon|nina=la petite fille|arana=l’araignée|' +
  'montana=la montagne|espana=l’Espagne|manana=demain|guitarra=la guitare|elefante=l’éléphant|tigre=le tigre|leon=le lion|musica=la musique|megusta=j’aime|nomegusta=je n’aime pas|mano=la main').split('|').forEach(function (x) { x = x.split('='); SENS[x[0]] = x[1]; });
ids.forEach(function (id) { dit(SENS[id] === M[id].fr, id + ' : « ' + M[id].es + ' » traduit « ' + M[id].fr + ' », sens relu « ' + SENS[id] + ' »'); });

// ───────── la prononciation écrite suit l'orthographe, avec l'accent d'Espagne : on ramène les deux à la même suite de sons ─────────
function sonsEcrits(t) {       // « A-çé BIÈNN-to » → aθebiento
  return t.toLowerCase().replace(/[-,.!¡ ]/g, '').replace(/tch/g, 'C').replace(/gn/g, 'ñ').replace(/rh/g, 'X').replace(/gu(?=[eiéè])/g, 'g').replace(/ou/g, 'u').replace(/ç/g, 'Z').replace(/ss/g, 's').replace(/nn/g, 'n').replace(/mm/g, 'm').replace(/rr/g, 'r')
    .replace(/[éè]/g, 'e').replace(/[ïy]/g, 'i');
}
function sonsEspagnols(t) {    // « Hace viento. » → aθebiento
  return t.toLowerCase().replace(/méxico/, 'méjico').replace(/[-,.!¡¿? ]/g, '').replace(/á/g, 'a').replace(/é/g, 'e').replace(/í/g, 'i').replace(/ó/g, 'o').replace(/ú/g, 'u').replace(/ch/g, 'C').replace(/h/g, '').replace(/qu/g, 'k')
    .replace(/z|c(?=[ei])/g, 'Z').replace(/c/g, 'k').replace(/j|g(?=[ei])/g, 'X').replace(/gu(?=[ei])/g, 'g').replace(/ll|y/g, 'i').replace(/v/g, 'b').replace(/rr/g, 'r');
}
function prononce(es, pron, ou) { dit(sonsEcrits(pron) === sonsEspagnols(es), ou + ' : « ' + es + ' » écrit « ' + pron + ' » (on lit ' + sonsEcrits(pron) + ', on attend ' + sonsEspagnols(es) + ')'); }
ids.forEach(function (id) { prononce(M[id].es, M[id].pron, id); });
E.FALSOS.forEach(function (q) { prononce(q.es, q.pron, 'faux ami'); });
E.PAISES.forEach(function (p) { prononce(p[1], p[3], 'pays'); });
E.COMPTINE.forEach(function (l) { prononce(l.es, l.pron, 'comptine'); });

console.log('Les phrases des données');
Object.keys(E.FRASES).forEach(function (k) { E.FRASES[k].forEach(function (q) { phrase(q[0], 'frase ' + k, { entiere: true }); dit(q[1] && q[0].split(' ').length >= 2 && q[0].split(' ').length <= 6, 'frase ' + k + ' : « ' + q[0] + ' » (de 2 à 6 mots, avec sa traduction)'); }); dit(E.FRASES[k].length >= 3, 'frases ' + k + ' : au moins trois'); });
Object.keys(E.DIALOGOS).forEach(function (k) {
  var d = E.DIALOGOS[k], t = d.l.map(function (x) { return x[0]; });
  dit(d.titre && d.l.length >= 3 && d.l.length <= 4, 'dialogue ' + k + ' : de 3 à 4 répliques');
  d.l.forEach(function (x) { phrase(x[0], 'dialogue ' + k, { entiere: true }); dit(!!x[1], 'dialogue ' + k + ' : traduction'); });
  dit(t.filter(function (x, i) { return t.indexOf(x) === i; }).length === t.length, 'dialogue ' + k + ' : deux répliques identiques, l’ordre ne serait plus unique');
  dit(/[?]$/.test(t[0]) || /¿/.test(t[0]) || k === 'mercado', 'dialogue ' + k + ' : la première réplique doit lancer l’échange');
});
E.CONJ.forEach(function (q) {
  var v = E.VERBOS[q[0]]; if (!dit(v && v.f.length === 3 && q[1] >= 0 && q[1] <= 2, 'conjugaison : verbe ' + q[0])) return;
  phrase(q[2] + ' ' + v.f[q[1]] + ' ' + q[3], 'conjugaison', { entiere: true });
  dit(q[2] === ['Yo', 'Tú', q[2]][q[1]] && (q[1] < 2 || q[2] === 'Él' || q[2] === 'Ella'), 'conjugaison : « ' + q[2] + ' » avec la personne ' + q[1]);
  dit(v.f.filter(function (f, i) { return v.f.indexOf(f) === i; }).length === 3, 'conjugaison : formes en double');
});
dit(E.VERBOS.ser.f.join() === 'soy,eres,es' && E.VERBOS.tener.f.join() === 'tengo,tienes,tiene', 'ser : soy, eres, es ; tener : tengo, tienes, tiene');
dit(E.CONJ.filter(function (q) { return q[0] === 'ser'; }).length >= 3 && E.CONJ.filter(function (q) { return q[0] === 'tener'; }).length >= 3, 'conjugaison : assez de phrases pour chaque verbe');
E.SIGNOS.forEach(function (q) {
  var t = q[0], a = t.charAt(0), z = t.slice(-1);
  phrase(t, 'signes', { entiere: true });
  dit((a === '¿' && z === '?') || (a === '¡' && z === '!'), 'signes : « ' + t + ' » doit commencer et finir par ses deux signes');
  dit(!/[¿¡?!]/.test(t.slice(1, -1)), 'signes : « ' + t + ' » ne doit avoir qu’une paire de signes (les pièges sont fabriqués à partir d’elle)');
});
dit(E.SIGNOS.length >= 8, 'signes : au moins huit phrases');
E.ENIES.forEach(function (q) {
  var m = M[q[3]], autre = q[1] === 'ñ' ? 'n' : 'ñ';
  if (!dit(!!m, 'n / ñ : mot ' + q[3])) return;
  dit(q[0] + q[1] + q[2] === m.es, 'n / ñ : ' + q[0] + '[' + q[1] + ']' + q[2] + ' ne redonne pas « ' + m.es + ' »');
  dit(!LEXIQUE[(q[0] + autre + q[2]).toLowerCase()], 'n / ñ : avec l’autre lettre, « ' + q[0] + autre + q[2] + ' » serait aussi un mot');
});
dit(E.ENIES.filter(function (q) { return q[1] === 'ñ'; }).length >= 3 && E.ENIES.filter(function (q) { return q[1] === 'n'; }).length >= 3, 'n / ñ : au moins trois de chaque');
E.FALSOS.forEach(function (q) { phrase(q.es, 'faux ami'); dit(q.vrai && q.piege && q.vrai !== q.piege && q.note && q.pron, 'faux ami ' + q.es + ' : fiche incomplète'); dit(!q.img || G.existe(q.img), 'faux ami ' + q.es + ' : dessin'); (q.note.match(/«\s([^»]+?)\s»/g) || []).forEach(function (x) { phrase(x.replace(/[«»]/g, '').trim(), 'faux ami ' + q.es + ' (note)'); }); });
dit(E.FALSOS.length >= 5, 'faux amis : au moins cinq');
E.GEMELOS.forEach(function (id) { dit(M[id] && M[id].img && G.existe(M[id].img), 'mot transparent ' + id + ' : il lui faut une image'); });
dit(E.GEMELOS.length >= 5, 'mots transparents : au moins cinq (il en faut quatre par question)');
E.CULTURA.forEach(function (q) {
  var l = [q.bon].concat(q.x);
  dit(q.q && q.bon && q.dit && q.x.length === 2, 'culture : fiche incomplète « ' + q.q + ' »');
  dit(l.filter(function (x, i) { return l.indexOf(x) === i; }).length === 3, 'culture : réponses en double « ' + q.q + ' »');
  dit(!q.img || G.existe(q.img), 'culture : dessin ' + q.img);
  (q.dit.match(/«\s([^»]+?)\s»/g) || []).forEach(function (x) { var t = x.replace(/[«»]/g, '').trim(); if (/^(Los Reyes Magos|La tortilla de patatas|Churros con chocolate|el Día de Muertos)$/.test(t)) return; phrase(t, 'culture (citation)'); });
});
dit(E.CULTURA.length >= 8, 'culture : au moins huit questions');
E.PAISES.forEach(function (p) { dit(G.existe(p[0]) && p[1] && p[2] && p[3], 'pays ' + p[1]); phrase(p[1], 'pays'); });
dit(E.PAISES.map(function (p) { return p[1]; }).join() === 'España,México,Argentina,Colombia,Perú,Chile,Cuba', 'pays : noms et accents (España, México, Perú)');
Object.keys(E.FICHAS).forEach(function (k) {
  var f = E.FICHAS[k]; dit(f.titre && f.texte && f.ex.length >= 1, 'fiche ' + k + ' : incomplète'); dit(!f.img || G.existe(f.img), 'fiche ' + k + ' : dessin');
  f.ex.forEach(function (x) { x.split(/[→=,]/).forEach(function (b) { b = b.trim(); if (b && !/^(le |la |l’)/.test(b) || /^la (vaca|flor|música|guitarra)/.test(b)) phrase(b.replace(/…$/, ''), 'fiche ' + k); }); });
  (f.texte.match(/«\s([^»]+?)\s»/g) || []).forEach(function (x) { var t = x.replace(/[«»]/g, '').trim(); if (/^(o|a|s|es|ces|z|gn|montagne)$/.test(t)) return; phrase(t, 'fiche ' + k + ' (texte)'); });
});
E.COMPTINE.forEach(function (l, i) { phrase(l.es, 'comptine ' + (i + 1)); dit(l.fr && l.pron && l.geste && G.existe(l.img) && l.notes.length >= 5, 'comptine ' + (i + 1) + ' : incomplète'); });
dit(E.COMPTINE.length === 6, 'comptine : six lignes');
E.BRAVOS.forEach(function (b) { phrase(b, 'bravo', { entiere: true }); });

console.log('Les phrases fabriquées par le jeu');
var noms = ids.filter(function (id) { return M[id].g; });
noms.concat(['megusta']).forEach(function (id) {
  if (id === 'megusta') return;
  var m = M[id];
  if (m.theme === 'frutas' || m.theme === 'comida') {
    [0, 1].forEach(function (non) { phrase(E.gusta(id, non), 'gusta(' + id + ')', { entiere: true }); });
    phrase(E.teGusta(id), 'teGusta', { entiere: true }); phrase(E.siGusta(id), 'siGusta', { entiere: true }); phrase(E.noGusta(id), 'noGusta', { entiere: true });
    phrase(E.cuesta(id), 'cuesta(' + id + ')', { entiere: true }); for (var n = 2; n <= 10; n++) phrase(E.precio(id, n), 'precio(' + id + ')', { entiere: true });
    dit(/^(¿Te gustan|¿Te gusta) /.test(E.teGusta(id)) && (E.pluriel(m) === /gustan/.test(E.gusta(id))) && (E.pluriel(m) === /cuestan/.test(E.cuesta(id))) && (E.pluriel(m) === /Cuestan/.test(E.precio(id, 3))), id + ' : gusta / gustan, cuesta / cuestan');
  }
  if (m.theme === 'frutas' && m.pl) for (var k = 2; k <= 6; k++) { phrase(E.pide(id, k), 'pide(' + id + ')', { entiere: true }); phrase(E.pide(id, k, true), 'pide tous(' + id + ')', { entiere: true }); phrase(E.cestaFin(id, k), 'cestaFin(' + id + ')', { entiere: true }); }
  if (m.theme === 'animales') [0, 1].forEach(function (k) { phrase(E.fraseAnimal(id, k), 'fraseAnimal(' + id + ')', { entiere: true }); });
});
TH.cosas.forEach(function (nom) { TH.colores.forEach(function (c) {
  var t = E.acuerdo(nom, c), g = NOMS[M[nom].es][0];
  phrase(t, 'acuerdo'); phrase(E.fraseColor(nom, c), 'fraseColor', { entiere: true });
  dit(t === (g === 'm' ? 'el ' : 'la ') + M[nom].es + ' ' + (g === 'm' ? M[c].es : COULEURS[M[c].es]), 'accord : « ' + t + ' »');
}); });
// les phrases écrites en dur dans jeu.js : ES('…')
var source = fs.readFileSync(path.join(__dirname, 'jeu.js'), 'utf8'), dur = source.match(/ES\('([^'\\]+)'\)/g) || [];
dur.forEach(function (x) { phrase(/ES\('([^']+)'\)/.exec(x)[1], 'jeu.js', { entiere: true }); });
(source.match(/'(¡[^'\\]+!|¿[^'\\]+\?)'/g) || []).forEach(function (x) { phrase(x.slice(1, -1), 'jeu.js', { entiere: true }); });
dit(dur.length >= 3, 'jeu.js : phrases espagnoles introuvables');
var page = fs.readFileSync(path.join(__dirname, 'index.html'), 'utf8');
(page.match(/lang="es">([^<]+)</g) || []).forEach(function (x) { phrase(x.replace(/^[^>]+>|<$/g, ''), 'index.html', { entiere: true }); });

console.log('Les grands stands');
(function () {
  // les verbes, écrits à la main (la Real Academia Española les donne ainsi) : aucun n'est repris de grands.js
  var PR = { hablar: 'hablo hablas habla hablamos habláis hablan', cantar: 'canto cantas canta cantamos cantáis cantan', bailar: 'bailo bailas baila bailamos bailáis bailan', comer: 'como comes come comemos coméis comen', beber: 'bebo bebes bebe bebemos bebéis beben',
    vivir: 'vivo vives vive vivimos vivís viven', escribir: 'escribo escribes escribe escribimos escribís escriben', ser: 'soy eres es somos sois son', estar: 'estoy estás está estamos estáis están', ir: 'voy vas va vamos vais van', hacer: 'hago haces hace hacemos hacéis hacen',
    querer: 'quiero quieres quiere queremos queréis quieren', poder: 'puedo puedes puede podemos podéis pueden', jugar: 'juego juegas juega jugamos jugáis juegan' };
  var PA = { hablar: 'hablé hablaste habló hablamos hablasteis hablaron', cantar: 'canté cantaste cantó cantamos cantasteis cantaron', bailar: 'bailé bailaste bailó bailamos bailasteis bailaron', comer: 'comí comiste comió comimos comisteis comieron', beber: 'bebí bebiste bebió bebimos bebisteis bebieron',
    escribir: 'escribí escribiste escribió escribimos escribisteis escribieron', ir: 'fui fuiste fue fuimos fuisteis fueron' };
  Object.keys(PR).forEach(function (v) { dit(GR.conj(v, 'presente').join(' ') === PR[v], 'présent de ' + v); }); Object.keys(PA).forEach(function (v) { dit(GR.conj(v, 'pasado').join(' ') === PA[v], 'passé de ' + v); });
  Object.keys(PR).forEach(function (v) { PR[v].split(' ').forEach(function (x) { LEXIQUE[x] = 1; }); }); Object.keys(PA).forEach(function (v) { PA[v].split(' ').forEach(function (x) { LEXIQUE[x] = 1; }); });
  // les nombres et l'heure, relus dans l'autre sens : du mot espagnol au nombre
  var UN = {}; NOMBRES.forEach(function (w, i) { UN[w] = i + 1; }); 'veintiuno veintidós veintitrés veinticuatro veinticinco veintiséis veintisiete veintiocho veintinueve'.split(' ').forEach(function (w, i) { UN[w] = 21 + i; });
  var DIX = { treinta: 30, cuarenta: 40, cincuenta: 50, sesenta: 60, setenta: 70, ochenta: 80, noventa: 90 };
  function valeur(t) { if (UN[t]) return UN[t]; if (t === 'cien') return 100; var p = t.split(' y '); return DIX[p[0]] && (p.length === 1 || p.length === 2 && UN[p[1]] >= 1 && UN[p[1]] <= 9) ? DIX[p[0]] + (p[1] ? UN[p[1]] : 0) : NaN; }
  for (var n = 1; n <= 100; n++) dit(valeur(GR.num(n)) === n, 'nombre ' + n + ' : ' + GR.num(n));
  function minutes(t) {          // « Son las cinco menos cuarto. » → 285 (de 0 à 719)
    var m = /^(?:Es|Son|es|son)? ?(la|las) (\S+?)(?: (y|menos) (\S+?))?\.?$/.exec(t); if (!m) return NaN; var h = m[2] === 'una' ? 1 : UN[m[2]], q = { cuarto: 15, media: 30 }[m[4]] || UN[m[4]] || 0;
    if (!h || h > 12 || (m[1] === 'la') !== (h === 1) || (/^[Ee]s /.test(t)) !== (h === 1) && /^(es|son) /i.test(t) || m[3] === 'menos' && q >= 30 || m[4] === 'treinta' || m[4] === 'quince') return NaN;
    return ((h * 60 + (m[3] === 'menos' ? -q : q)) % 720 + 720) % 720;
  }
  function plat(t) { return String(t).replace(/<[^>]+>/g, ''); }
  function personne(s) {          // la personne d'un sujet, d'après ses mots
    s = s.replace(/^(Ayer|Anoche|Mañana|El domingo pasado|El lunes pasado) /, '').replace(/ no$/, '').toLowerCase();
    if (s === 'yo') return 0; if (s === 'tú') return 1; if (s === 'nosotros' || / y yo$/.test(s)) return 3; if (s === 'vosotros' || /^tú y /.test(s)) return 4; if (/ y /.test(s) || /^(los|las|mis) /.test(s)) return 5; return 2;
  }
  var B = GR.brut, GENRES = function (x) { return NOMS[M[x].es][0]; };
  ['PRESENTE', 'IRREGULARES', 'PASADO'].forEach(function (k) { B[k].forEach(function (q) { dit(personne(q[2]) === q[1], k + ' : « ' + q[2] + ' » avec la personne ' + q[1]); }); });
  B.FUTURO.forEach(function (q) { dit(personne(q[1]) === q[0], 'futur : ' + q[1]); }); B.SERESTAR.concat(B.DOBLE).forEach(function (q) { dit(personne(q[1]) === q[0], 'ser / estar : ' + q[1]); });
  // ser ou estar : le bon verbe de chaque phrase, relu à la main
  var SE = { 'de México.': 'ser', 'en el parque.': 'estar', 'cansado.': 'estar', 'lunes.': 'ser', 'la capital de España.': 'ser', 'en España.': 'estar', 'contentos.': 'estar', 'simpática.': 'ser', 'enfermos.': 'estar', 'abierta.': 'estar', 'animales grandes.': 'ser', 'hermanos.': 'ser', 'debajo de la mesa.': 'estar', 'de Perú.': 'ser', 'aburrido.': 'estar', 'aburrida.': 'ser', 'lista.': 'ser', 'listos.': 'estar' };
  B.SERESTAR.concat(B.DOBLE).forEach(function (q) { dit(B.RAZON[q[3]][0] === SE[q[2]], 'ser / estar : « ' + q[2] + ' »'); });
  // gustar : le pronom d'après la personne, le nombre d'après la chose aimée
  B.GUSTAR.forEach(function (q) { var s = q[0], p = /mí$/.test(s) ? (/ y /.test(s) ? 'nos' : 'me') : / ti\b/.test(s) ? (/ y /.test(s) ? 'os' : 'te') : { 'A nosotros': 'nos', 'A vosotros': 'os' }[s] || (/ y |^A (mis|los|las) /.test(s) ? 'les' : 'le'); dit(q[1] === p && !!q[3] === /^(los|las) /.test(q[2]), 'gustar : ' + q.join(' ')); phrase(q[0] + ' ' + q[1] + ' ' + (q[3] ? 'gustan ' : 'gusta ') + q[2] + '.', 'gustar', { entiere: true }); });
  var LIEUX = { mercado: 'm', playa: 'f', parque: 'm', escuela: 'f', cine: 'm', 'montaña': 'f' }; B.LUGARES.forEach(function (q) { var g = LIEUX[q[2]], de = /^Ven/.test(q[0]); dit(g === q[3] && q[1] === (g === 'm' ? (de ? 'del' : 'al') : (de ? 'de la' : 'a la')) && de === /venons|viens/.test(q[4]), 'lieu : ' + q.join(' ')); });
  B.CUANTOS.forEach(function (q) { dit(genreDe(q[1]) === q[0] && estPluriel(q[1]), 'cuántos : ' + q[1]); });
  B.PREGUNTAS.forEach(function (q) {      // la réponse correspond au mot de la question, et à lui seul
    var r = q[2], c = /^Porque /.test(r) ? 'Por qué' : /^Es (en julio|el domingo)/.test(r) ? 'Cuándo' : /( en Madrid|debajo de)/.test(r) ? 'Dónde' : /(mi abuela|mi hermano)\.$/.test(r) ? 'Quién' : /^(Me llamo|Estoy muy bien)/.test(r) ? 'Cómo' : 'Qué'; dit(c === q[0], 'question : ' + q[0] + ' … ' + r); });
  B.TAMBIEN.forEach(function (q) { dit(q[1] === (/gusta/.test(q[0]) ? 'A mí ' : 'Yo ') + (/^No /.test(q[0]) ? 'tampoco.' : 'también.') && /non plus/.test(q[2]) === /^No /.test(q[0]), 'también : ' + q[0]); });
  var QUAND = { 'Fuimos al mercado.': 0, 'Vamos a ir al mercado.': 2, 'Estamos en el mercado.': 1, 'Escribí una carta.': 0, 'Voy a escribir una carta.': 2, 'Escribo una carta.': 1, 'Mi hermano va a comer un helado.': 2, 'Mi hermano comió un helado.': 0 };
  B.TIEMPOS.forEach(function (q) { dit(QUAND[q[0]] === q[1], 'moment : ' + q[0]); }); dit(B.TIEMPOS.length === 8, 'moments : huit phrases');
  B.CUANDO.forEach(function (q) { dit(q[1] === (/^(comí|fuimos)/.test(q[0]) ? 'Ayer' : /^(voy|vamos) a /.test(q[0]) ? 'Mañana' : 'Ahora') && [q[2], q[3]].indexOf(q[1]) < 0 && (q[1] !== 'Mañana' || q[2] + q[3] === 'AyerAnoche'), 'moment : ' + q[0]); });
  B.ACENTO.forEach(function (q) { var hier = /^(Ayer|Anoche)/.test(q[1]), l = (hier ? PA : PR)[q[0]].split(' '); dit(l[personne(q[1])] === q[2] && (hier || /todos los días/.test(q[3])), 'accent : ' + q.join(' ')); });

  Object.keys(GR.FICHAS).forEach(function (k) { var f = GR.FICHAS[k]; dit(f.titre && f.texte && f.signe && f.ex.length >= 1, 'fiche ' + k); f.ex.forEach(function (x) { phrase(x, 'fiche ' + k); }); (f.texte.match(/«\s([^»]+?)\s»/g) || []).forEach(function (x) { var t = x.replace(/[«»]/g, '').trim(); if (!/^(ar|er|ir|le fromage me plaît)$/.test(t)) phrase(t, 'fiche ' + k + ' (texte)'); }); });
  Object.keys(GR.FRASES).forEach(function (k) { GR.FRASES[k].forEach(function (q) {
    phrase(q[0], 'grands, ' + k, { entiere: true }); var p = q[0].split(' '); dit(q[1] && p.length >= 4 && p.length <= 8, 'grands, ' + k + ' : longueur de « ' + q[0] + ' »'); dit(q[2].length >= 1 && q[2].every(function (x) { return p.indexOf(x[0]) < 0 && plat(x[1]).length > 12 && !/undefined/.test(x[1]); }), 'grands, ' + k + ' : le mot en trop de « ' + q[0] + ' » a sa raison');
  }); });
  Object.keys(GR.DIALOGOS).forEach(function (k) { var d = GR.DIALOGOS[k], t = d.l.map(function (x) { return x[0]; }); dit(d.titre && t.length === 4 && new Set(t).size === 4, 'grands, dialogue ' + k); d.l.forEach(function (x) { phrase(x[0], 'grands, dialogue ' + k, { entiere: true }); dit(x[1], 'traduction'); }); });
  Object.keys(GR.DICTADOS).forEach(function (k) { GR.DICTADOS[k].forEach(function (q) { phrase(q[0], 'dictée ' + k); prononce(q[0], q[2], 'dictée ' + k); q[2].split(' ').forEach(function (w) { var y = w.split('-'), f = y.filter(function (s) { return s === s.toUpperCase(); }).length; dit(y.length === 1 ? f <= 1 : f === 1, 'dictée ' + q[0] + ' : syllabe appuyée'); }); }); });
  B.TEXTOS.forEach(function (x) { phrase(x[0], 'texte', { entiere: true }); dit(x[1].split(/[.!]/).length === x[0].split(/[.!]/).length, 'texte : une phrase française par phrase espagnole : ' + x[0]); });
  B.AL_REVES.forEach(function (q) { phrase(q[0], 'à l’envers', { entiere: true }); [q[1], q[2][0], q[3][0]].forEach(function (t) { phrase(t, 'à l’envers', { entiere: true }); }); }); B.OIDO.forEach(function (q) { [q[0], q[1], q[2][0], q[3][0]].forEach(function (t) { phrase(t, 'écoute', { entiere: true }); }); dit(q[2][1] !== q[3][1] && q[0].indexOf(q[2][1].replace(/[¿?]/g, '')) < 0 && q[0].indexOf(q[3][1].replace(/[¿?]/g, '')) < 0, 'écoute : les fausses réponses répondent à une autre question que « ' + q[0] + ' »'); });

  // une question fabriquée : la réponse retrouvée ici, sans regarder laquelle est marquée juste ; rend null quand les tables ci-dessus l'ont déjà prouvée
  function solution(id, q) {
    var c = q.opts.map(function (o) { return o.h; }), t, x, g;
    if (q.calcul) { x = /^(.+) (más|menos) (.+)$/.exec(q.es); t = x[2] === 'más' ? valeur(x[1]) + valeur(x[3]) : valeur(x[1]) - valeur(x[3]); return c.filter(function (y) { return valeur(y) === t; }); }
    if (q.suite) { x = q.es.replace('…', '').split(', ').map(valeur); dit(x[1] - x[0] === x[2] - x[1], 'suite régulière'); return c.filter(function (y) { return valeur(y) === 2 * x[2] - x[1]; }); }
    if (id === 'numeros') return c.filter(function (y) { return q.oye ? +y === valeur(q.oye) : valeur(y) === +q.gros; });
    if (q.hora) return c.filter(function (y) { return minutes(y) === (q.hora[0] * 60 + q.hora[1]) % 720; });
    if (id === 'hora' && q.oye) return c.filter(function (y) { y = y.split(':'); return (y[0] * 60 + +y[1]) % 720 === minutes(q.oye); });
    if (q.de) { x = /^Ahora ((?:es|son) .+?)\. .+ a (las? .+)\.$/.exec(q.es); t = (minutes(x[2]) - minutes(x[1]) + 720) % 720; return c.filter(function (y) { var z = /^(?:(\d+)\u00a0heures?|(\d+)\u00a0minutes|(\d+)\u00a0h\u00a0(\d+))$/.exec(y); return t === (z[1] ? z[1] * 60 : z[2] ? +z[2] : z[3] * 60 + +z[4]); }); }
    if (q.forme) return c.filter(function (y) { return PR[q.verbe].split(' ')[['yo', 'tú', 'él', 'nosotros', 'vosotros', 'ellos'].indexOf(y)] === q.forme; });
    if (q.futur) return c.filter(function (y) { return y === PR.ir.split(' ')[personne(q.es.split(' ___')[0])] + ' a ' + q.futur[1]; });
    if (q.noms) { g = q.noms.some(function (y) { return GENRES(y) === 'm'; }) ? 'm' : 'f'; return c.filter(function (y) { return y === (g === 'm' ? q.adj : COULEURS[q.adj]) + 's'; }); }
    if (q.nom) { var A2 = { pequeno: ['pequeños', 'pequeñas'], grande: ['grandes', 'grandes'], azul: ['azules', 'azules'], verde: ['verdes', 'verdes'] }[q.adj] || [q.adj + 's', COULEURS[q.adj] + 's']; g = GENRES(q.nom); x = NOMS[M[q.nom].es][1]; t = (g === 'm' ? 'los ' : 'las ') + x + ' ' + (q.es ? 'son ' : '') + A2[g === 'm' ? 0 : 1] + (q.es ? '.' : ''); return c.filter(function (y) { return y.toLowerCase() === t; }); }
    return null;
  }
  var alea = (function () { var s = 20261224; return function () { s = (s * 1103515245 + 12345) % 2147483648; return s / 2147483648; }; })(), total = 0;
  dit(GR.ETAPES.length === 10 && GR.AGES.length === 10 && GR.AGES.every(function (a, i) { return !i || a > GR.AGES[i - 1]; }), 'dix grands stands, de plus en plus difficiles');
  GR.ETAPES.forEach(function (s) {
    dit(s.nom && s.sujet && G.existe(s.icone) && /^#[0-9a-f]{6}$/.test(s.f), 'grand stand ' + s.id);
    for (var k = 0; k < 300; k++) {
      var T = GR.prepara(s.id, alea), notes = 0;
      T.forEach(function (q) {
        if (q.t === 'fiche') { dit(GR.FICHAS[q.fiche], 'fiche ' + q.fiche); return; } notes++; if (q.t === 'dialogo') { dit(GR.DIALOGOS[q.nom], 'dialogue ' + q.nom); return; } if (q.t !== 'choix') return; total++;
        var c = q.opts.map(function (o) { return o.h; }), ou = s.id + ' : ' + (q.es || q.oye || q.c);
        dit(new Set(c).size === c.length && c.length >= 3 && c.length <= 4, ou + ' : réponses ' + c.join(' / ')); dit(c.filter(function (x) { return x === q.bon; }).length === 1, ou + ' : une seule bonne réponse');
        q.opts.forEach(function (o) { if (o.h !== q.bon) dit(o.pq && plat(o.pq).length > 8 && !/undefined|NaN/.test(o.pq), ou + ' : pourquoi « ' + o.h + ' » est faux'); }); dit(q.c && q.regle && !/undefined|NaN/.test(q.c + q.regle + q.dit + q.trad + (q.fr || '')), ou + ' : consigne et règle');
        if (q.dit) phrase(q.dit, ou, { entiere: !/^\d/.test(q.dit) }); if (q.oye) phrase(q.oye, ou); if (q.es && q.es.indexOf('___') >= 0 && !/^—/.test(q.es)) dit(q.es.replace('___', q.bon).toLowerCase() === q.dit.toLowerCase(), ou + ' : la phrase complétée');
        // les vraies formes espagnoles des autres réponses, et les citations des explications
        [q.regle].concat(q.opts.map(function (o) { return o.pq || ''; })).forEach(function (t) { (t.match(/<b lang="es">[^<]+/g) || []).forEach(function (x) { phrase(x.slice(13).replace('más… que', 'más que'), ou + ' (explication)'); }); });
        var bonnes = solution(s.id, q); if (bonnes) dit(bonnes.length === 1 && bonnes[0] === q.bon, ou + ' : on trouve « ' + bonnes.join(' / ') + ' », le jeu dit « ' + q.bon + ' »');
        // un verbe à trouver : la forme de la bonne personne, et d'elle seule
        if (/verbe qui va avec le sujet|bonne forme du verbe/.test(q.c)) { var pa = /passé/.test(q.c), tab = pa ? PA : PR, l = q.es.split(' ___'), v = Object.keys(tab).filter(function (y) { return tab[y].split(' ').indexOf(q.bon) >= 0; }), juste = tab[v[0]].split(' ')[personne(l[0])]; dit(v.length === 1 && juste === q.bon && c.filter(function (y) { return y === juste; }).length === 1, ou + ' : « ' + q.bon + ' »'); }
      });
      dit(notes >= 8 && T.length <= 13, s.id + ' : ' + notes + ' questions');
    }
  });
  console.log('  ' + total + ' questions fabriquées et relues');
})();

console.log('Les défis');
['3', '4', '7'].forEach(function (a) {
  var l = E.ETAPES[a]; dit(l.length === { '3': 6, '4': 8, '7': 10 }[a], a + ' ans : nombre de stands');
  l.forEach(function (s) {
    var ms = E.MOTS_ETAPE[a][s.id];
    dit(s.id && s.nom && s.sujet && /^#[0-9a-f]{6}$/.test(s.f) && G.existe(s.icone), a + ' ans, stand ' + s.id + ' : fiche incomplète');
    dit(a === '7' || !!s.dit, a + ' ans, stand ' + s.id + ' : phrase d’accueil');
    if (!dit(ms && (a === '3' ? ms.length === 3 : ms.length >= 4), a + ' ans, stand ' + s.id + ' : trois ou quatre mots au moins')) return;
    ms.forEach(function (id) { dit(M[id] && M[id].img && G.existe(M[id].img), a + ' ans, stand ' + s.id + ' : le mot ' + id + ' doit exister et avoir une image'); });
    dit(ms.filter(function (x, i) { return ms.indexOf(x) === i; }).length === ms.length, a + ' ans, stand ' + s.id + ' : mot en double');
    // deux images d'un même stand ne doivent pas se confondre : pas deux fois le même dessin
    var dessins = ms.map(function (id) { return M[id].img + '|' + (M[id].teinte || ''); }); dit(dessins.filter(function (x, i) { return dessins.indexOf(x) === i; }).length === ms.length, a + ' ans, stand ' + s.id + ' : deux mots ont la même image');
  });
});
// 4 ans : jamais de lecture obligatoire, donc que des mots à image, et pas de « uvas » (un pluriel qui changerait la phrase « me gusta »)
Object.keys(E.MOTS_ETAPE['3']).forEach(function (k) { E.MOTS_ETAPE['3'][k].forEach(function (id) { dit(!E.pluriel(M[id]) && E.MOTS_ETAPE['4'][{ saluda: 'puerta', colores: 'pinata', amigos: 'animales', casa: 'familia', merienda: 'frutas', cuenta: 'loteria' }[k]].indexOf(id) >= 0, '3 ans, ' + k + ' : ' + id + ' doit revenir dans la fête suivante'); }); });
Object.keys(E.MOTS_ETAPE['4']).forEach(function (k) { E.MOTS_ETAPE['4'][k].forEach(function (id) { dit(!E.pluriel(M[id]), '4 ans, ' + k + ' : ' + id + ' est un pluriel'); }); });
dit(E.MOTS_ETAPE['4'].frutas.filter(function (id) { return M[id].pl; }).length >= 5 && E.MOTS_ETAPE['4'].gusto.filter(function (id) { return M[id].pl; }).length >= 5, '4 ans : assez de fruits qui se comptent pour le panier');
dit(E.MOTS_ETAPE['4'].pinata.every(function (id) { return M[id].theme === 'colores' && id !== 'blanco'; }) && E.MOTS_ETAPE['4'].pinata.length >= 5, '4 ans : les couleurs de la piñata');
dit(E.MOTS_ETAPE['4'].loteria.map(function (id) { return M[id].n; }).join() === '1,2,3,4,5,6,7,8,9,10', '4 ans : les nombres de 1 à 10');
dit(['hola', 'adios', 'gracias', 'porfavor'].every(function (id) { return E.MOTS_ETAPE['4'].puerta.indexOf(id) >= 0; }), '4 ans : hola, adiós, gracias, por favor');
// le pluriel : les deux pièges fabriqués par le jeu ne sont jamais la bonne réponse
noms.forEach(function (id) { var m = M[id]; if (!m.pl) return; var faux = [m.es + (/[aeiouáéó]$/.test(m.es) ? 'es' : 's'), m.es]; dit(faux.indexOf(m.pl) < 0 && faux[0] !== faux[1], 'pluriel de ' + id + ' : un piège est juste'); });
// l'accord : les couleurs proposées changent bien au féminin (sinon deux étiquettes seraient identiques)
['rojo', 'amarillo', 'morado', 'blanco', 'negro'].forEach(function (c) { dit(M[c].f !== M[c].es, 'accord : ' + c + ' ne change pas au féminin'); });
dit(TH.cosas.filter(function (id) { return M[id].g === 'm'; }).length === 2 && TH.cosas.filter(function (id) { return M[id].g === 'f'; }).length === 2, 'accord : deux objets masculins et deux féminins');
// la suite des jours et des mois
dit(TH.dias.map(function (id) { return M[id].es; }).join(' ') === 'lunes martes miércoles jueves viernes sábado domingo', 'les jours, dans l’ordre');
dit(TH.meses.map(function (id) { return M[id].es; }).join(' ') === 'enero febrero marzo abril mayo junio julio agosto septiembre octubre noviembre diciembre', 'les mois, dans l’ordre');
dit(TH.dias.map(function (id) { return M[id].fr; }).join(' ') === 'lundi mardi mercredi jeudi vendredi samedi dimanche' && TH.meses.map(function (id) { return M[id].fr; })[7] === 'août', 'les jours et les mois en français');
// la dictée et les lettres à remettre en ordre : tout doit pouvoir s'écrire avec le clavier du jeu
var touches = {}; E.TECLAS.join(' ').split(' ').forEach(function (c) { touches[c] = 1; }); touches[' '] = 1;
dit(['ñ', 'á', 'é', 'í', 'ó', 'ú', 'ü', '¿', '¡', '?', '!'].every(function (c) { return touches[c]; }) && 'abcdefghijklmnopqrstuvwxyz'.split('').every(function (c) { return touches[c]; }), 'clavier : toutes les lettres, la ñ, les accents et les signes');
ids.forEach(function (id) { Array.from(M[id].es.toLowerCase().replace(/[.]/g, '')).forEach(function (c) { dit(touches[c], 'clavier : « ' + c + ' » de « ' + M[id].es + ' » ne peut pas s’écrire'); }); });
(source.match(/tire\(\[([^\]]+)\], \d\)/g) || []).concat(source.match(/unParmi\(\[([^\]]+)\]\)/g) || []).forEach(function (x) { (x.match(/'([a-z_0-9]+)'/g) || []).forEach(function (q) { var id = q.slice(1, -1); dit(!!M[id], 'jeu.js : mot inconnu ' + id); }); });
// chaque dessin nommé dans les données existe, et se dessine sans erreur
G.noms().forEach(function (n) { var s = ''; try { s = G.dessin(n); } catch (e) { } dit(/^<svg[\s\S]+<\/svg>$/.test(s) && !/NaN|undefined/.test(s), 'dessin ' + n + ' : il ne se dessine pas'); });
for (var n = 1; n <= 20; n++) dit(!/NaN|undefined/.test(G.dessin('n' + n)), 'dessin du nombre ' + n);
dit(!/NaN|undefined/.test(G.luz() + G.pinata('#fff') + G.puesto('#fff', 'perro', true) + G.guirlande(1000, 12, 30)), 'Luz, la piñata, le stand ou la guirlande ne se dessinent pas');
// rien d'extérieur : ni image, ni son, ni émoji
['index.html', 'style.css', 'jeu.js', 'donnees.js', 'grands.js', 'dessins.js'].forEach(function (f) {
  var t = fs.readFileSync(path.join(__dirname, f), 'utf8');
  dit(!/\.(png|jpe?g|gif|webp|mp3|ogg|wav|m4a)\b/i.test(t), f + ' : fichier image ou son extérieur');
  dit(!/[\u{1F000}-\u{1FAFF}\u{2600}-\u{27BF}\u{2B50}]/u.test(t), f + ' : émoji');
});

console.log('\n' + ids.length + ' mots, ' + nbPhrases + ' phrases et groupes de mots contrôlés, ' + faits + ' contrôles, ' + soucis + ' souci' + (soucis > 1 ? 's' : ''));
process.exit(soucis ? 1 : 0);
