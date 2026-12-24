#!/usr/bin/env node
// node jeu-espagnol/verifier.js : contrôle tout l'espagnol du jeu et la cohérence des défis. Sort avec le code 1 au moindre souci.
//   1. le vocabulaire : chaque nom est comparé à un dictionnaire écrit à la main ci-dessous (genre et pluriel), indépendant de donnees.js ;
//   2. l'orthographe : chaque mot de chaque phrase espagnole (données, phrases fabriquées par le jeu, phrases écrites dans jeu.js) doit être dans le lexique ;
//   3. la ponctuation : tout « ? » a son « ¿ », tout « ! » a son « ¡ », les phrases commencent par une majuscule ;
//   4. les accords : article et nom, « un / una », couleur et nom, « gusta / gustan », « cuesta / cuestan » ;
//   5. le sens de chaque mot, et sa prononciation écrite, qui doit suivre l'accent d'Espagne (« ç » pour z et c doux, « ss » pour s) ;
//   6. les défis : une seule bonne réponse, des pièges tous différents d'elle, des images qui existent, des mots qu'on peut écrire avec le clavier du jeu.
'use strict';
var fs = require('fs'), path = require('path');
var E = require('./donnees.js'), G = require('./dessins.js'), M = E.MOTS, TH = E.THEMES;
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
  'lunes': ['m', ''], 'martes': ['m', ''], 'miércoles': ['m', ''], 'jueves': ['m', ''], 'viernes': ['m', ''], 'sábado': ['m', ''], 'domingo': ['m', ''],
  'enero': ['m', ''], 'febrero': ['m', ''], 'marzo': ['m', ''], 'abril': ['m', ''], 'mayo': ['m', ''], 'junio': ['m', ''], 'julio': ['m', ''], 'agosto': ['m', ''], 'septiembre': ['m', ''], 'octubre': ['m', ''], 'noviembre': ['m', ''], 'diciembre': ['m', '']
};
// d'autres noms qui apparaissent dans les phrases, avec leur genre (pour contrôler l'article placé devant)
var AUTRES_NOMS = { 'fiesta': 'f', 'años': 'm', 'euros': 'm', 'amigo': 'm', 'casa': 'f', 'árbol': 'm', 'mesa': 'f', 'vaso': 'm', 'nombre': 'm', 'tabla': 'f', 'número': 'm', 'vuelta': 'f', 'tiempo': 'm', 'cumpleaños': 'm', 'gusto': 'm', 'noches': 'f', 'días': 'm', 'palmas': 'f', 'manos': 'f' };
var COULEURS = { 'rojo': 'roja', 'azul': 'azul', 'verde': 'verde', 'amarillo': 'amarilla', 'naranja': 'naranja', 'rosa': 'rosa', 'morado': 'morada', 'blanco': 'blanca', 'negro': 'negra', 'marrón': 'marrón' };
var NOMBRES = ['uno', 'dos', 'tres', 'cuatro', 'cinco', 'seis', 'siete', 'ocho', 'nueve', 'diez', 'once', 'doce', 'trece', 'catorce', 'quince', 'dieciséis', 'diecisiete', 'dieciocho', 'diecinueve', 'veinte'];
// tous les autres mots permis (en minuscules), avec leurs accents
var MOTS_OUTILS = ('son hola adiós gracias por favor buenos buenas sí no me te gusta gustan el la los las un una y a de del al en es mi tu ' +
  'soy eres tengo tienes tiene llamo llamas quiero cuesta cuestan cuánto cuántos cómo qué tal hace hoy mañana está nublado llueve nieva sol calor frío viento ' +
  'yo tú él ella muy bien bravo genial perfecto otra vez mucho muchas hasta luego nada aquí algo más vamos feliz luz leo doy arriba abajo ' +
  'largo subir salir ancho ser tener méxico argentina colombia perú chile cuba').split(' ');
var LEXIQUE = {};
Object.keys(NOMS).forEach(function (n) { LEXIQUE[n.toLowerCase()] = 1; if (NOMS[n][1]) LEXIQUE[NOMS[n][1]] = 1; });
Object.keys(AUTRES_NOMS).concat(NOMBRES, MOTS_OUTILS).forEach(function (n) { LEXIQUE[n] = 1; });
Object.keys(COULEURS).forEach(function (c) { LEXIQUE[c] = 1; LEXIQUE[COULEURS[c]] = 1; });
function genreDe(nom) { var n = nom, k; if (NOMS[n]) return NOMS[n][0]; if (AUTRES_NOMS[n]) return AUTRES_NOMS[n]; for (k in NOMS) if (NOMS[k][1] === n) return NOMS[k][0]; return ''; }
function estPluriel(nom) { if (nom === 'uvas' || /^(años|euros|noches|días|palmas|manos)$/.test(nom)) return true; for (var k in NOMS) if (NOMS[k][1] === nom) return true; return false; }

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

console.log('Les défis');
['4', '7'].forEach(function (a) {
  var l = E.ETAPES[a]; dit(l.length === (a === '4' ? 8 : 10), a + ' ans : nombre de stands');
  l.forEach(function (s) {
    var ms = E.MOTS_ETAPE[a][s.id];
    dit(s.id && s.nom && s.sujet && /^#[0-9a-f]{6}$/.test(s.f) && G.existe(s.icone), a + ' ans, stand ' + s.id + ' : fiche incomplète');
    dit(a !== '4' || !!s.dit, a + ' ans, stand ' + s.id + ' : phrase d’accueil');
    if (!dit(ms && ms.length >= 4, a + ' ans, stand ' + s.id + ' : au moins quatre mots')) return;
    ms.forEach(function (id) { dit(M[id] && M[id].img && G.existe(M[id].img), a + ' ans, stand ' + s.id + ' : le mot ' + id + ' doit exister et avoir une image'); });
    dit(ms.filter(function (x, i) { return ms.indexOf(x) === i; }).length === ms.length, a + ' ans, stand ' + s.id + ' : mot en double');
    // deux images d'un même stand ne doivent pas se confondre : pas deux fois le même dessin
    var dessins = ms.map(function (id) { return M[id].img + '|' + (M[id].teinte || ''); }); dit(dessins.filter(function (x, i) { return dessins.indexOf(x) === i; }).length === ms.length, a + ' ans, stand ' + s.id + ' : deux mots ont la même image');
  });
});
// 4 ans : jamais de lecture obligatoire, donc que des mots à image, et pas de « uvas » (un pluriel qui changerait la phrase « me gusta »)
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
['index.html', 'style.css', 'jeu.js', 'donnees.js', 'dessins.js'].forEach(function (f) {
  var t = fs.readFileSync(path.join(__dirname, f), 'utf8');
  dit(!/\.(png|jpe?g|gif|webp|mp3|ogg|wav|m4a)\b/i.test(t), f + ' : fichier image ou son extérieur');
  dit(!/[\u{1F000}-\u{1FAFF}\u{2600}-\u{27BF}\u{2B50}]/u.test(t), f + ' : émoji');
});

console.log('\n' + ids.length + ' mots, ' + nbPhrases + ' phrases et groupes de mots contrôlés, ' + faits + ' contrôles, ' + soucis + ' souci' + (soucis > 1 ? 's' : ''));
process.exit(soucis ? 1 : 0);
