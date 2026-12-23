// node verifier.js : tire TOUS les exercices des deux âges (chaque exercice de base, plusieurs tirages des réponses proposées)
// et prouve que chacun a exactement une bonne réponse. Rien n'est repris du jeu pour juger : genres, familles, rimes, contraires,
// pluriels, féminins, accords, conjugaisons, temps et ponctuation sont recalculés ici, avec les tables et les règles de ce fichier.
// Sort avec le code 1 au premier souci.
'use strict';
var D = require('./donnees.js');
var soucis = 0, vus = 0;

function hasard(graine) { var a = graine >>> 0; return function () { a = (a + 0x6D2B79F5) >>> 0; var t = Math.imul(a ^ (a >>> 15), 1 | a); t = (t + Math.imul(t ^ (t >>> 7), 61 | t)) ^ t; return ((t ^ (t >>> 14)) >>> 0) / 4294967296; }; }
var dits = {};
function souci(q, texte) { soucis++; if (dits[texte]) return; dits[texte] = 1; if (Object.keys(dits).length <= 40) console.log('  ECHEC ' + texte + '\n        ' + JSON.stringify({ consigne: q.consigne, support: q.support, options: q.options, bonne: q.bonne })); }

/* ───────────── ce que le vérificateur sait de son côté ───────────── */
var MASCULINS = 'chat lapin poisson lion hibou mouton citron raisin chapeau pantalon manteau gant pull ballon bateau gâteau tambour sapin soleil cœur nuage fromage vélo train chocolat'.split(' ');
var FEMININS = 'jupe souris poule girafe tortue pomme banane fraise poire cerise prune chaussette robe botte lune étoile trompette échelle maison fleur voiture chaise'.split(' ');
var FAMILLE = {};
'chat lapin poisson lion souris poule girafe tortue hibou mouton'.split(' ').forEach(function (m) { FAMILLE[m] = 'animaux'; });
'pomme banane fraise poire citron cerise raisin prune'.split(' ').forEach(function (m) { FAMILLE[m] = 'fruits'; });
'chapeau chaussette pantalon robe manteau jupe gant pull'.split(' ').forEach(function (m) { FAMILLE[m] = 'habits'; });
function genre(m) { var a = MASCULINS.indexOf(m) >= 0, b = FEMININS.indexOf(m) >= 0; if (a === b) throw new Error('genre inconnu : ' + m); return a ? 'm' : 'f'; }
// la fin du mot telle qu'on l'entend, retrouvée d'après l'orthographe : [terminaison écrite, son final, dernière voyelle]
var FINS = [['ette', 'èt', 'è'], ['elle', 'èl', 'è'], ['aise', 'èz', 'è'], ['eil', 'èy', 'è'], ['oile', 'oal', 'a'], ['oire', 'oar', 'a'], ['age', 'aj', 'a'], ['afe', 'af', 'a'], ['ane', 'an', 'a'],
  ['une', 'un', 'u'], ['upe', 'up', 'u'], ['oule', 'oul', 'ou'], ['ull', 'ul', 'u'], ['our', 'our', 'ou'], ['ure', 'ur', 'u'], ['tue', 'u', 'u'], ['eur', 'eur', 'eu'], ['œur', 'eur', 'eu'], ['omme', 'om', 'o'], ['obe', 'ob', 'o'],
  ['otte', 'ot', 'o'], ['ise', 'iz', 'i'], ['ris', 'i', 'i'], ['bou', 'ou', 'ou'], ['ain', 'IN', 'IN'], ['in', 'IN', 'IN'], ['ant', 'AN', 'AN'], ['on', 'ON', 'ON'], ['eau', 'o', 'o'], ['lo', 'o', 'o'], ['at', 'a', 'a']];
function fin(m) { for (var i = 0; i < FINS.length; i++) if (m.slice(-FINS[i][0].length) === FINS[i][0]) return FINS[i]; throw new Error('fin inconnue : ' + m); }
var OPPOSE = { grand: 'petit', petit: 'grand', long: 'court', court: 'long', 'en haut': 'en bas', 'en bas': 'en haut', jour: 'nuit', nuit: 'jour', chaud: 'froid', froid: 'chaud', plein: 'vide', vide: 'plein',
  ouvert: 'fermé', 'fermé': 'ouvert', content: 'triste', triste: 'content' };
// mots trop voisins pour être proposés ensemble (une grande chose est souvent longue ou haute, le jour il fait chaud…)
var VOISINS = [['grand', 'petit', 'long', 'court', 'en haut', 'en bas'], ['jour', 'nuit', 'chaud', 'froid']];
function plurielAttendu(m) { if (/[sxz]$/.test(m)) return m; if (/al$/.test(m)) return m.replace(/al$/, 'aux'); if (/(eau|eu)$/.test(m) || m === 'hibou') return m + 'x'; return m + 's'; }

// 7 ans
var DETERMINANTS = ['le', 'la', 'les', 'un', 'une', 'des', 'ce', 'mon', 'ma', 'son', 'leurs'];
var VERBES_CONJUGUES = { lance: 3, sautent: 6, attrape: 3, traverse: 3, joue: 3, galopent: 6, cache: 3, jonglent: 6, marche: 3, applaudissent: 6, 'soulève': 3, remplit: 3, adore: 3, porte: 3, 'préparent': 6, dort: 3, salue: 3, caresse: 3, rangent: 6, dessine: 3 };
var ADJECTIFS = ['petit', 'rouge', 'grand', 'dorées', 'courageux', 'joyeuse', 'blancs', 'blanc', 'long', 'énorme', 'petite', 'drôles', 'brillant', 'jolie', 'vieux', 'fatigués'];
var NOMS_COMMUNS = ['clown', 'balle', 'acrobates', 'trampoline', 'jongleuse', 'quilles', 'lion', 'cerceau', 'soir', 'fanfare', 'musique', 'chevaux', 'piste', 'magicien', 'lapin', 'chapeau', 'otaries', 'ballon', 'funambule', 'fil',
  'enfants', 'artistes', 'éléphant', 'souris', 'public', 'chapiteau', 'cousin', 'clowns', 'trapéziste', 'costume', 'musiciens', 'instruments', 'cage', 'tigre', 'écuyère', 'dompteur', 'spectacle', 'matériel', 'sœur'];
var AUTRES = ['sur', 'trois', 'autour', 'de', 'dans', 'deux', 'avec', 'chaque', 'tranquillement', 'après'];
function nature(mot) {
  var m = mot.toLowerCase(), n = [];
  if (DETERMINANTS.indexOf(m) >= 0) n.push('déterminant');
  if (VERBES_CONJUGUES[m]) n.push('verbe');
  if (ADJECTIFS.indexOf(m) >= 0) n.push('adjectif');
  if (NOMS_COMMUNS.indexOf(m) >= 0) n.push('nom');
  if (AUTRES.indexOf(m) >= 0) n.push('autre');
  if (n.length !== 1) throw new Error('nature incertaine : ' + mot + ' → ' + n.join('/'));
  return n[0];
}
var PLURIELS_SUJET = ['les', 'deux', 'mes', 'des'];
var FEMININ_DE = { lion: 'lionne', chien: 'chienne', magicien: 'magicienne', musicien: 'musicienne', chat: 'chatte', danseur: 'danseuse', jongleur: 'jongleuse', chanteur: 'chanteuse', acteur: 'actrice', directeur: 'directrice',
  spectateur: 'spectatrice', ami: 'amie', voisin: 'voisine', cousin: 'cousine', marchand: 'marchande', boulanger: 'boulangère', cavalier: 'cavalière', 'écuyer': 'écuyère', prince: 'princesse', tigre: 'tigresse' };
var GENRE7 = { clown: 'm', tigre: 'm', cheval: 'm', balle: 'f', drapeau: 'm', chapeau: 'm', danseuse: 'f', musicien: 'm', souris: 'f', 'lumière': 'f', jongleur: 'm', 'trapéziste': 'f',
  robe: 'f', costume: 'm', 'éléphant': 'm', baguette: 'f', botte: 'f', fille: 'f', chaussure: 'f', ballon: 'm', 'étoile': 'f', cape: 'f',
  lion: 'm', piste: 'f', trompette: 'f', cerceau: 'm', chapiteau: 'm', 'gâteau': 'm', rideau: 'm', animal: 'm', journal: 'm', bocal: 'm', nez: 'm', tapis: 'm', prix: 'm', jeu: 'm', cheveu: 'm', feu: 'm' };
function singulier(m) { if (GENRE7[m]) return m; if (/aux$/.test(m) && GENRE7[m.replace(/aux$/, 'al')]) return m.replace(/aux$/, 'al'); if (GENRE7[m.slice(0, -1)]) return m.slice(0, -1); throw new Error('nom inconnu : ' + m); }
var FEMININ_ADJ = { long: 'longue', blanc: 'blanche' };
function accordAttendu(masc, g, n) { var f = g === 'f' ? (FEMININ_ADJ[masc] || masc + 'e') : masc; return n === 'p' ? f + 's' : f; }
var PERSONNE = { 'Je': 1, 'J’': 1, 'Tu': 2, 'Il': 3, 'Elle': 3, 'Nous': 4, 'Vous': 5, 'Ils': 6, 'Elles': 6, 'Le clown': 3, 'La jongleuse': 3, 'Les clowns': 6, 'Les danseuses': 6, 'Léa et Tom': 6, 'Mon frère et moi': 4 };
var FIN_ER = { 1: 'e', 2: 'es', 3: 'e', 4: 'ons', 5: 'ez', 6: 'ent' };
var CONJ = { 'être': { 1: 'suis', 2: 'es', 3: 'est', 4: 'sommes', 5: 'êtes', 6: 'sont' }, 'avoir': { 1: 'ai', 2: 'as', 3: 'a', 4: 'avons', 5: 'avez', 6: 'ont' } };
var SEULEMENT_AVOIR = ['faim', 'de la chance', 'peur du tigre'], SEULEMENT_ETRE = ['sur la piste', 'en retard', 'dans les gradins', 'sous le chapiteau', 'au cirque', 'à l’heure'];
var INDICES = { 'hier': 'passé', 'hier soir': 'passé', 'la semaine dernière': 'passé', 'autrefois': 'passé', 'l’année dernière': 'passé', 'il y a longtemps': 'passé',
  'en ce moment': 'présent', 'maintenant': 'présent', 'aujourd’hui': 'présent', 'demain': 'futur', 'bientôt': 'futur', 'la semaine prochaine': 'futur', 'plus tard': 'futur', 'dans une heure': 'futur' };
function tempsDe(phrase) {
  var mots = phrase.replace(/[.,!?]/g, '').replace(/[jJ]’/g, '').split(' '), vus = {}, i;
  for (i = 0; i < mots.length; i++) {
    if (/^(ai|as|a|avons|avez|ont)$/.test(mots[i]) && (/(é|i|u|is)$/.test(mots[i + 1] || '') || (mots[i + 1] === 'beaucoup' && /(é|i|u|is)$/.test(mots[i + 2] || '')))) vus['passé'] = 1;   // passé composé
    if (/(ait|aient)$/.test(mots[i])) vus['passé'] = 1;                                                                                                                  // imparfait
    if (/(era|ira|rai|ras|rons|ront)$/.test(mots[i])) vus['futur'] = 1;                                                                                                   // futur simple
  }
  var t = Object.keys(vus);
  if (t.length > 1) throw new Error('temps ambigu : ' + phrase);
  return t[0] || 'présent';
}
function typePhrase(p) {
  if (/^(Où|Combien|Est-ce que|Pourquoi|À quelle|Qui|Comment|Quand) /.test(p) || /-(tu|il|elle|vous|ils|elles)$/.test(p) || /-(tu|il|elle|vous|ils|elles) /.test(p)) return 'question';
  if (/^(Quel|Quelle|Quels|Quelles|Comme|Que) /.test(p)) return 'exclamation';
  return 'déclaration';
}
// signes qu'un lecteur pourrait accepter à la fin : on est large exprès, pour être sûr qu'un seul est proposé
var ACCEPTES = { question: ['?'], exclamation: ['!', '.'], 'déclaration': ['.', '!'] };

/* ───────────── le juge : quelles réponses proposées sont bonnes ? ───────────── */
function textes(q) { return q.options.map(function (o) { return o.t; }); }
var JUGES = {
  unune: function (q) { var m = q.support.img, a = genre(m) === 'm' ? 'un' : 'une'; return textes(q).map(function (t) { return t === a; }); },
  lela: function (q) {
    var m = q.support.img, a = genre(m) === 'm' ? 'le' : 'la';
    if (/^[aeiouyéèêàâîôûœh]/.test(m) && m !== 'hibou') throw new Error('il faudrait « l’ » devant ' + m);
    return textes(q).map(function (t) { return t === a; });
  },
  plusieurs: function (q) {
    var c = /^Touche : (un|une|des) (.+)\.$/.exec(q.consigne), plur = c[1] === 'des', m = q.options[0].img;
    if (q.options[0].img !== q.options[1].img) throw new Error('deux images différentes');
    if (plur ? c[2] !== plurielAttendu(m) : (c[2] !== m || c[1] !== (genre(m) === 'm' ? 'un' : 'une'))) throw new Error('mot mal écrit : ' + c[0]);
    return q.options.map(function (o) { return (o.n > 1) === plur; });
  },
  familles: function (q) { var f = FAMILLE[q.support.img]; if (!f) throw new Error('sans famille'); return q.options.map(function (o) { return o.malle === f; }); },
  contraires: function (q) {
    var mot = q.support.mot, t = textes(q);
    t.forEach(function (x) { VOISINS.forEach(function (v) { if (x !== OPPOSE[mot] && v.indexOf(x) >= 0 && v.indexOf(mot) >= 0) throw new Error('« ' + x + ' » est trop voisin de « ' + mot + ' »'); }); });
    return t.map(function (x) { return x === OPPOSE[mot]; });
  },
  intrus: function (q) {
    var f = textes(q).map(function (m) { return FAMILLE[m]; });
    return f.map(function (x) { return f.filter(function (y) { return y === x; }).length === 1 && f.filter(function (y) { return y !== x; }).every(function (y, i, a) { return y === a[0]; }); });
  },
  lelales: function (q) {
    var m = q.support.img, n = q.support.n, a = n > 1 ? 'les' : genre(m) === 'm' ? 'le' : 'la';
    if (q.support.mot !== '… ' + (n > 1 ? plurielAttendu(m) : m)) throw new Error('mot mal écrit : ' + q.support.mot);
    return textes(q).map(function (t) { return t === a; });
  },
  rimes: function (q) {
    var m = q.support.img, f = fin(m);
    return textes(q).map(function (t) {
      var g = fin(t), rime = g[1] === f[1];
      if (!rime && g[2] === f[2]) throw new Error('« ' + t + ' » ne rime pas avec « ' + m + ' » mais finit par la même voyelle');
      return rime;
    });
  },

  signe: function (q) { var a = ACCEPTES[typePhrase(q.support.avant)]; return textes(q).map(function (t) { return a.indexOf(t) >= 0; }); },
  virgule: function (q) { if (!/ et /.test(q.support.apres) || /[.,!?]$/.test(q.support.avant)) throw new Error('ce n’est pas une liste'); return textes(q).map(function (t) { return t === ','; }); },
  majuscule: function (q) { return textes(q).map(function (t) { return /^[A-ZÀÉ]/.test(t) && /\.$/.test(t); }); },
  nature: function (q) {
    var vifs = q.support.phrase.filter(function (m) { return m.vif; });
    if (vifs.length !== 1) throw new Error('il faut un seul mot en couleur');
    q.support.phrase.forEach(function (m) { if (!m.p) nature(m.t); });
    var n = nature(vifs[0].t);
    return textes(q).map(function (t) { return t === n; });
  },
  verbe: function (q) { return textes(q).map(function (t) { return nature(t) === 'verbe'; }); },
  sujet: function (q) {
    var o = q.options, iv = -1;
    o.forEach(function (x, i) { var m = x.t.split(' '); if (m.length === 1 && VERBES_CONJUGUES[m[0]]) { if (iv >= 0) throw new Error('deux verbes'); iv = i; } });
    if (iv < 1) throw new Error('pas de verbe, ou pas de sujet devant lui');
    return o.map(function (x, i) {
      var m = x.t.split(' '), premier = m[0].toLowerCase();
      var groupeNominal = !x.apres && (DETERMINANTS.indexOf(premier) >= 0 || premier === 'deux') && m.some(function (w) { return NOMS_COMMUNS.indexOf(w.toLowerCase()) >= 0; });
      if (!(groupeNominal && i === iv - 1)) return false;
      var pluriel = PLURIELS_SUJET.indexOf(premier) >= 0, verbePluriel = VERBES_CONJUGUES[o[iv].t] === 6;
      if (pluriel !== verbePluriel) throw new Error('le sujet et le verbe ne s’accordent pas');
      return true;
    });
  },
  feminin: function (q) {
    var m = /^un (.+)$/.exec(q.support.paire[0])[1], f = FEMININ_DE[m];
    if (!f || q.support.paire[1] !== 'une') throw new Error('féminin inconnu : ' + m);
    textes(q).forEach(function (t) { Object.keys(FEMININ_DE).forEach(function (k) { if (t !== f && (t === FEMININ_DE[k] || t === k)) throw new Error('« ' + t + ' » est un vrai mot'); }); });
    return textes(q).map(function (t) { return t === f; });
  },
  pluriel: function (q) {
    var c = /^(un|une) (.+)$/.exec(q.support.paire[0]), m = c[2];
    if (c[1] !== (GENRE7[m] === 'm' ? 'un' : 'une') || q.support.paire[1] !== 'des') throw new Error('déterminant faux');
    return textes(q).map(function (t) { return t === plurielAttendu(m); });
  },
  determinant: function (q) {
    var mots = q.support.apres.split(' '), nom = mots[0], verbe = mots[1], plur = /ent$/.test(verbe), s = singulier(nom), g = GENRE7[s];
    if (q.support.avant !== '' || !/e$|ent$/.test(verbe)) throw new Error('phrase inattendue');
    if (nom !== (plur ? plurielAttendu(s) : s)) throw new Error('le nom ne s’accorde pas avec le verbe');
    if (/^[aeiouyéèêh]/.test(nom)) throw new Error('il faudrait « l’ »');
    var bons = plur ? ['Les', 'Des', 'Ces', 'Mes'] : g === 'm' ? ['Le', 'Un', 'Ce', 'Mon'] : ['La', 'Une', 'Cette', 'Ma'];
    return textes(q).map(function (t) { return bons.indexOf(t) >= 0; });
  },
  accord: function (q) {
    var av = q.support.avant.split(' '), ap = q.support.apres.replace(/[.!]/g, '').trim().split(' '), dernier = av[av.length - 1].toLowerCase(), det, nom;
    if (['un', 'une', 'le', 'la', 'les', 'des'].indexOf(dernier) >= 0) { det = dernier; nom = ap[0]; } else { nom = av[av.length - 1]; det = av[av.length - 2].toLowerCase(); }
    var n = det === 'les' || det === 'des' ? 'p' : det === 'un' || det === 'une' || det === 'le' || det === 'la' ? 's' : null, s = singulier(nom), g = GENRE7[s];
    if (!n) throw new Error('déterminant inconnu : ' + det);
    if ((det === 'un' || det === 'le') && g !== 'm' || (det === 'une' || det === 'la') && g !== 'f') throw new Error('le déterminant contredit le genre de ' + nom);
    if (nom !== (n === 'p' ? plurielAttendu(s) : s)) throw new Error('le nom ne porte pas le bon nombre : ' + nom);
    var t = textes(q), masc = t.slice().sort(function (a, b) { return a.length - b.length; })[0];           // la forme la plus courte est le masculin singulier
    if ([accordAttendu(masc, 'm', 's'), accordAttendu(masc, 'f', 's'), accordAttendu(masc, 'm', 'p'), accordAttendu(masc, 'f', 'p')].sort().join() !== t.slice().sort().join()) throw new Error('les quatre formes ne sont pas celles de ' + masc);
    return t.map(function (x) { return x === accordAttendu(masc, g, n); });
  },
  present: function (q) {
    var inf = /^verbe (.+)$/.exec(q.support.note)[1], p = PERSONNE[q.support.avant];
    if (!p || !/er$/.test(inf) || /(ger|cer|yer|eler|eter|e.er|é.er)$/.test(inf)) throw new Error('sujet ou verbe inattendu : ' + q.support.avant + ' / ' + inf);
    if ((q.support.avant === 'J’') !== (p === 1 && /^[aeiouéè]/.test(inf)) || (q.support.avant === 'Je' && /^[aeiouéè]/.test(inf))) throw new Error('élision fautive');
    return textes(q).map(function (t) { return t === inf.slice(0, -2) + FIN_ER[p]; });
  },
  etreavoir: function (q) {
    var p = PERSONNE[q.support.avant], suite = q.support.apres.replace(/\.$/, ''), note = q.support.note, verbes;
    if (!p) throw new Error('sujet inconnu');
    if (note === 'verbe être' || note === 'verbe avoir') verbes = [note.slice(6)];
    else { verbes = []; if (SEULEMENT_AVOIR.indexOf(suite) >= 0) verbes.push('avoir'); if (SEULEMENT_ETRE.indexOf(suite) >= 0) verbes.push('être'); if (verbes.length !== 1) throw new Error('la suite « ' + suite + ' » ne dit pas quel verbe il faut'); }
    var forme = CONJ[verbes[0]][p];
    if ((q.support.avant === 'J’') !== (p === 1 && forme === 'ai')) throw new Error('élision fautive');
    return textes(q).map(function (t) { return t === forme; });
  },
  temps: function (q) {
    var p = q.support.phrase[0].t, t = tempsDe(p), bas = p.toLowerCase();
    Object.keys(INDICES).forEach(function (k) { if (bas.indexOf(k + ',') === 0 && INDICES[k] !== t) throw new Error('l’indice « ' + k + ' » contredit le verbe'); });
    return textes(q).map(function (x) { return x === t; });
  }
};

/* ───────────── la tenue des textes ───────────── */
function tenue(q) {
  var t = [q.consigne, q.aide, q.bilan, q.dire || ''], s = q.support || {};
  [s.mot, s.avant, s.apres, s.note].concat(s.paire || []).concat((s.phrase || []).map(function (m) { return m.t; })).concat(q.options.map(function (o) { return o.t || ''; })).forEach(function (x) { if (x) t.push(x); });
  t.forEach(function (x) {
    if (/undefined|null|NaN|\[object/.test(x)) throw new Error('texte cassé : ' + x);
    if (/ {2}|^ | $/.test(x)) throw new Error('espace en trop : « ' + x + ' »');
    if (/'/.test(x)) throw new Error('apostrophe droite : ' + x);
    if (/ [.,]/.test(x)) throw new Error('espace avant un point ou une virgule : ' + x);
    if (/[^ «…]([?!:;])/.test(x.replace(/ [?!:;]/g, '')) ) throw new Error('il manque l’espace avant ? ! : ; dans : ' + x);
    if (/(^|[ «])(le|la|de|je|ne|que|ce) (?!ou )[aeiouyéèêàâîôû]/i.test(x.replace(/« [^»]* »/g, '« »').replace(/ce est/g, '')) && !/(Le|le) (un|onze)/.test(x)) throw new Error('élision manquante : ' + x);
  });
  if (!q.consigne || !q.aide || !q.bilan) throw new Error('consigne, aide ou bilan manquant');
}

/* ───────────── on tire tout ───────────── */
[4, 7].forEach(function (age) {
  console.log(age + ' ans');
  D.MISSIONS[age].forEach(function (m, im) {
    var base = m.base(), avant = soucis, n = 0, types = {};
    base.forEach(function (it, i) {
      for (var graine = 0; graine < 12; graine++) {
        var q = D.question(it, hasard(1000 * i + graine + 7919 * im)), juge = JUGES[it.k];
        n++; vus++; types[it.k] = 1;
        try {
          if (!juge) throw new Error('pas de juge pour ' + it.k);
          tenue(q);
          var cles = q.options.map(function (o) { return [o.t, o.img, o.n, o.malle].join('|'); });
          if (q.options.length < 2 || q.forme !== 'tuiles' && cles.some(function (c, j) { return cles.indexOf(c) !== j; })) throw new Error('réponses en double ou trop peu de réponses');
          var bons = juge(q), nb = bons.filter(Boolean).length;
          if (nb !== 1) throw new Error(nb + ' bonne(s) réponse(s) au lieu d’une seule');
          if (bons.indexOf(true) !== q.bonne) throw new Error('le jeu désigne « ' + (q.options[q.bonne].t || q.bonne) + ' », le vérificateur « ' + (q.options[bons.indexOf(true)].t || bons.indexOf(true)) + ' »');
          var rep = q.options[q.bonne].t;
          if (rep && rep.length > 1 && (q.aide + ' ' + q.bilan).toLowerCase().indexOf(rep.toLowerCase()) < 0) throw new Error('l’aide ne donne pas la bonne réponse « ' + rep + ' »');
        } catch (e) { souci(q, m.id + ' : ' + e.message); }
      }
    });
    // les tirages d'une partie : le bon nombre d'exercices, sans doublon
    var regle = D.REGLES[age];
    for (var g = 0; g < 200; g++) {
      var t = m.tirage(hasard(g * 31 + im), regle.lot), js = t.map(function (x) { return JSON.stringify(x); });
      if (t.length !== regle.lot) { soucis++; console.log('  ECHEC ' + m.id + ' : tirage de ' + t.length + ' exercices'); break; }
      if (m.id !== 'spectacle' && js.some(function (x, j) { return js.indexOf(x) !== j; })) { soucis++; console.log('  ECHEC ' + m.id + ' : doublon dans un tirage'); break; }
    }
    console.log((soucis === avant ? '  ok    ' : '  ECHEC ') + (im + 1) + '. ' + m.titre + ' : ' + base.length + ' exercices de base, ' + n + ' tirages jugés (' + Object.keys(types).join(', ') + ')');
  });
});

// réussir au hasard : chance de gagner une étape en touchant n'importe quoi (il faut `objectif` réussites du premier coup sur `total`)
function binome(n, k) { var r = 1, i; for (i = 1; i <= k; i++) r = r * (n - k + i) / i; return r; }
function auHasard(age, p) { var r = D.REGLES[age], s = 0, k; for (k = r.objectif; k <= r.total; k++) s += binome(r.total, k) * Math.pow(p, k) * Math.pow(1 - p, r.total - k); return (100 * s).toFixed(1) + ' %'; }
[4, 7].forEach(function (age) {
  var r = D.REGLES[age];
  console.log('Au hasard, à ' + age + ' ans (' + r.objectif + ' sur ' + r.total + ') : ' + auHasard(age, 1 / 2) + ' avec 2 réponses, ' + auHasard(age, 1 / 3) + ' avec 3, ' + auHasard(age, 1 / 4) + ' avec 4.');
  if (r.objectif / r.total < 0.74) { soucis++; console.log('  ECHEC la règle des ' + age + ' ans laisse trop de place au hasard'); }
});
console.log(soucis ? soucis + ' SOUCI(S) sur ' + vus + ' exercices' : 'Tout est bon : ' + vus + ' exercices tirés, chacun a exactement une bonne réponse.');
process.exit(soucis ? 1 : 0);
