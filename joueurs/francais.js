/* Le français de chaque joueur : ce qu'il sait déjà, ce qu'il apprend, et ce que vaut une réponse. Même principe que calcul.js.
 *   <script src="../joueurs/francais.js"></script>  après joueurs.js
 *   Francais.dit('muettes', juste, millisecondes)  : la réponse du joueur actif ; une seule fois par question, au premier essai.
 *     Deux précisions facultatives : le texte de la question (la même ne paie pas deux fois) et le nombre de choix proposés.
 *
 * Les savoirs vont de « reconnaître un mot entendu » à la fin du lycée. L'âge ne ferme aucune porte : dès qu'un savoir tient, ceux qui s'appuient dessus arrivent.
 * Pour chacun, m (0 à 1) dit à quel point il est su : au départ, m vient du niveau de l'enfant (joueurs.js, « le niveau ») ; une réponse juste le monte, une erreur le baisse.
 * Presque toutes les questions de français se répondent en choisissant : on peut tomber juste par hasard. Moins il y a de choix, moins une réponse juste fait monter m.
 * Une réponse juste rapporte de 0 à 5 points selon h, le plus haut niveau déjà atteint : un savoir maîtrisé ne rapporte plus rien. Après trois semaines sans y revenir, h baisse un peu.
 * Une erreur ne coûte rien quand on apprend, 1 à 3 points quand c'était censé être su (1 au plus avant 6 ans).
 *
 * Gardé dans joueurs-francais-ID : { s: { savoir: [m, h, jour, justes, erreurs] }, r: dernières questions, e: série en cours, f: réponses justes d'affilée }.
 * Les questions de l'entraînement sont dans jeu-orthographe/exercices.js. */
(function (monde) {
  'use strict';
  var J = monde.Joueurs, CLE = 'joueurs-francais-';
  // identifiant, nom, âge où il s'apprend d'habitude (arrondi, choisi par nous : ce n'est pas un repère officiel), savoirs d'avant
  var SAVOIRS = [
    // avant la lecture
    ['mots', 'Reconnaître un mot entendu', 3, ''],
    ['familles', 'Ranger les mots par familles', 3.8, 'mots'],
    ['nombre', 'Un seul ou plusieurs', 4.3, 'mots'],
    ['genre', 'Un ou une, le ou la', 4.4, 'mots'],
    ['lettre', 'La première lettre d’un mot écrit', 4.4, 'mots'],
    ['motpareil', 'Retrouver un mot écrit', 4.5, 'lettre'],
    ['contraires', 'Les contraires', 4.6, 'mots'],
    ['syllo', 'Compter les syllabes d’un mot', 4.7, 'mots'],
    ['copie', 'Écrire un mot avec un modèle', 4.9, 'motpareil'],
    ['rimes', 'Les rimes', 5, 'syllo'],
    ['voyelles', 'Les voyelles et leur son', 5.2, 'lettre'],
    ['premier', 'Le premier son d’un mot', 5.3, 'syllo'],
    ['consonnes', 'Les consonnes et leur son', 5.7, 'voyelles premier'],
    // apprendre à lire
    ['syllabe', 'Lire une syllabe simple', 6.2, 'consonnes'],
    ['motsimple', 'Lire un mot', 6.4, 'syllabe'],
    ['ecrire', 'Écrire un mot simple', 6.5, 'syllabe'],
    ['ouonoi', 'Les sons ou, on, oi', 6.6, 'motsimple'],
    ['anin', 'Les sons an et in', 6.8, 'motsimple'],
    ['chgnill', 'Les sons ch, gn, ill et ph', 6.8, 'motsimple'],
    ['eauai', 'Les sons eau, au, ai et ei', 6.9, 'motsimple'],
    ['phrase', 'Lire une phrase', 6.9, 'motsimple'],
    ['ordre', 'Remettre une phrase en ordre', 7, 'phrase'],
    ['frequents', 'Écrire les mots fréquents', 7.2, 'motsimple'],
    ['ponctuation', 'La majuscule et la ponctuation', 7.2, 'phrase'],
    // orthographe et grammaire de l'école
    ['temps', 'Passé, présent ou futur', 7.4, 'phrase'],
    ['muettes', 'Les lettres muettes', 7.6, 'ouonoi'],
    ['mbp', 'm devant m, b, p', 7.6, 'anin'],
    ['verbe', 'Trouver le verbe', 7.7, 'phrase'],
    ['valeurs', 's ou ss, c ou ç, g ou gu', 7.8, 'ouonoi'],
    ['pluriel', 'Le pluriel des noms', 7.8, 'nombre frequents'],
    ['feminin', 'Le féminin', 7.9, 'genre frequents'],
    ['etreavoir', 'Être et avoir au présent', 7.9, 'phrase'],
    ['graphies', 'Choisir l’écriture d’un son', 8, 'eauai anin'],
    ['present', 'Le présent des verbes en -er', 8.1, 'verbe'],
    ['sujet', 'Trouver le sujet', 8.1, 'verbe'],
    ['homo1', 'a ou à, et ou est, on ou ont, son ou sont', 8.2, 'etreavoir'],
    ['invariables', 'Les mots invariables', 8.2, 'frequents'],
    ['infinitif', 'L’infinitif d’un verbe', 8.3, 'verbe'],
    ['nature', 'Nom, verbe, adjectif, déterminant', 8.4, 'verbe'],
    ['accord', 'Accorder l’adjectif', 8.4, 'pluriel feminin'],
    ['pronom', 'Remplacer par un pronom', 8.5, 'sujet'],
    ['accordsv', 'Accorder le verbe avec son sujet', 8.5, 'sujet present'],
    ['present3', 'Le présent des verbes irréguliers', 8.7, 'present'],
    ['futur', 'Le futur', 8.8, 'present temps'],
    ['imparfait', 'L’imparfait', 8.9, 'present temps'],
    ['prefixe', 'Les contraires avec un préfixe', 9, 'invariables'],
    ['pcompose', 'Le passé composé', 9.4, 'etreavoir infinitif'],
    ['homo2', 'ou ou où, ce ou se, mais ou mes', 9.6, 'homo1'],
    ['erinf', 'Écrire -er ou -é', 9.7, 'pcompose'],
    ['nature2', 'Adverbe, préposition, pronom, conjonction', 10.5, 'nature'],
    ['ppetre', 'Le participe passé avec être', 10.5, 'pcompose accord'],
    ['psimple', 'Le passé simple', 10.7, 'imparfait'],
    ['pqp', 'Le plus-que-parfait', 10.8, 'pcompose imparfait'],
    ['complement', 'COD, COI, complément circonstanciel', 10.8, 'sujet nature'],
    ['homo3', 'c’est ou s’est, leur ou leurs, sans ou s’en', 10.9, 'homo2'],
    ['imperatif', 'L’impératif', 11, 'present3'],
    ['attribut', 'L’attribut du sujet', 11.3, 'complement'],
    // collège
    ['condit', 'Le conditionnel présent', 11.9, 'futur imparfait'],
    ['passif', 'La phrase au passif', 12.4, 'complement ppetre'],
    ['subj', 'Le subjonctif présent', 12.6, 'condit imperatif'],
    ['ppavoir', 'Le participe passé avec avoir', 12.8, 'ppetre complement'],
    ['adverbes', 'Les adverbes en -ment', 13, 'nature2 feminin'],
    ['phrasecx', 'Juxtaposition, coordination, subordination', 13.5, 'nature2 verbe'],
    ['figures', 'Comparaison, métaphore, personnification', 13.8, 'nature2'],
    ['pprelatif', 'Le participe passé après « que »', 14.5, 'ppavoir'],
    ['conditp', 'Si j’avais su, je serais venu', 14.7, 'condit pqp'],
    ['subordonnees', 'Relative, complétive, circonstancielle', 14.8, 'phrasecx'],
    ['schemarimes', 'Rimes suivies, croisées, embrassées', 15, 'figures'],
    // lycée
    ['relatifs', 'qui, que, dont, où, auquel', 15.5, 'subordonnees'],
    ['discours', 'Le discours indirect', 15.7, 'conditp'],
    ['quelque', 'quel que ou quelque, quoi que ou quoique', 15.9, 'homo3 subj'],
    ['circonst', 'Cause, but, conséquence, concession', 16.3, 'subordonnees'],
    ['figures2', 'Oxymore, litote, anaphore, chiasme', 16.4, 'schemarimes'],
    ['pppronom', 'Le participe passé des verbes pronominaux', 16.8, 'pprelatif']
  ].map(function (s) { return { id: s[0], nom: s[1], age: s[2], avant: s[3] ? s[3].split(' ') : [] }; });
  var PAR = {}; SAVOIRS.forEach(function (s) { PAR[s.id] = s; });

  /* ---------- ce que sait un joueur ---------- */
  function lire(id) { var d = J.lire(CLE + id, {}); return { s: d.s && typeof d.s === 'object' ? d.s : {}, r: Array.isArray(d.r) ? d.r : [], e: d.e && typeof d.e === 'object' ? d.e : null, f: Math.max(0, Math.floor(+d.f) || 0) }; }
  // le niveau de l'enfant dans les jeux de français, qui a remplacé son âge le 24/12/2026 : l'âge ne donne que le point de départ (joueurs.js, « le niveau »)
  var DOMAINE = ['jeu-orthographe', 'jeu-lecture', 'jeu-grammaire', 'jeu-lettres', 'jeu-ecriture', 'jeu-histoires'];
  function niveau(j) { return j ? J.force(j, DOMAINE) : 7; }
  function depart(s, age) { return 0.95 / (1 + Math.exp(-2 * (age - s.age - 0.2))); }
  var JOUR = 864e5, ELAN = 6;      // l'élan : après six réponses justes d'affilée, un savoir jamais raté monte plus vite
  function etat(d, s, age) {
    var x = d.s[s.id], m, h, jours; if (!Array.isArray(x)) { m = depart(s, age); return { m: m, h: m, j: 0, ok: 0, ko: 0 }; }
    m = Math.max(0, Math.min(1, +x[0] || 0)); h = Math.max(m, Math.min(1, +x[1] || 0)); jours = Math.max(0, Date.now() / JOUR - (+x[2] || 0));
    return { m: m, h: Math.max(0, h - Math.min(0.25, Math.max(0, jours - 21) * 0.008)), j: +x[2] || 0, ok: +x[3] || 0, ko: +x[4] || 0 };
  }
  function range(d, s, e) { d.s[s.id] = [+e.m.toFixed(3), +Math.max(e.h, e.m).toFixed(3), +(Date.now() / JOUR).toFixed(2), e.ok, e.ko]; }
  function gain(h) { return Math.round(5 * Math.pow(1 - h, 1.3)); }
  function perte(m, age) { var p = m >= 0.8 ? 3 : m >= 0.55 ? 2 : m >= 0.35 ? 1 : 0; return age < 6 ? Math.min(1, p) : p; }
  function poids(choix) { choix = +choix || 3; return Math.min(1, (1 - 1 / Math.max(2, choix)) / 0.75); }      // deux choix : 0,67 ; trois : 0,89 ; quatre et plus : 1
  function noter(id, savoir, juste, ms, quoi, choix) {
    var j = J.un(id), s = PAR[savoir]; if (!j || !s) return { points: 0, su: 0, neuf: false };
    var age = niveau(j), d = lire(id), e = etat(d, s, age), elan = d.f >= ELAN && !e.ko, redite = !!quoi && d.r.indexOf(quoi) >= 0, avant = e.m, p;
    if (juste) {
      p = redite ? 0 : gain(e.h);
      e.m += (1 - e.m) * poids(choix) * (redite ? 0.06 : elan ? 0.5 : ms > 45000 ? 0.15 : 0.24); e.ok++;
      s.avant.forEach(function (k) { var y = etat(d, PAR[k], age), m = y.m + (1 - y.m) * 0.12; if (m <= 0.93) { y.m = m; y.h = Math.max(y.h, m); range(d, PAR[k], y); } });
    } else {
      p = e.ok ? -perte(e.m, +j.age) : -Math.min(1, perte(e.m, +j.age));      // supposé su, jamais montré : un point au plus
       e.m *= 0.65; e.ko++;
      // la descente : raté deux fois et pas su ; ce qui vient avant, supposé su d'après l'âge mais jamais demandé, est à vérifier d'abord
      if (e.ko >= 2 && e.m < 0.5) s.avant.forEach(function (k) { var y = etat(d, PAR[k], age); if (y.ok + y.ko || y.m <= 0.5) return; y.m = 0.5; y.h = Math.min(y.h, 0.65); range(d, PAR[k], y); });
    }
    d.f = juste ? Math.min(999, d.f + (redite ? 0 : 1)) : 0; range(d, s, e); if (J.actif() && J.actif().id === id) J.resultat(juste);
    if (quoi) { d.r.push(quoi); d.r = d.r.slice(-40); }
    if (!d.e) d.e = { g: 0, p: 0, ok: 0, n: 0, m: '' };
    d.e.n++; if (juste) d.e.ok++; if (p > 0) d.e.g += p; else d.e.p -= p; d.e.m = (monde.document && document.title || 'Français').split(' | ')[0].split(/ [—–:·-] /).pop().slice(0, 40);
    J.ecrire(CLE + id, d);
    return { points: p, su: e.m, neuf: juste && avant < 0.8 && e.m >= 0.8, savoir: s };
  }
  // la série entre dans le livre de comptes : une ligne pour les points gagnés, une pour les points perdus
  function solder(id) {
    var d = lire(id), e = d.e, r = { gagne: 0, perdu: 0, justes: 0, total: 0 }; if (!e) return r;
    d.e = null; if (!J.ecrire(CLE + id, d)) return r;
    var x = e.g > 0 && J.mouvement(id, e.g, 'jeu', e.m + ' : ' + e.ok + (e.ok > 1 ? ' justes' : ' juste') + ' sur ' + e.n), y = e.p > 0 && J.mouvement(id, -e.p, 'faute', e.m + ' : erreurs sur ce qui était déjà su');
    if (x && x.habit) J.annoncer(J.un(id), x.p, x.habit);                       // un nouvel habit : on le montre, porté
    return { gagne: x ? x.p : 0, perdu: y ? -y.p : 0, justes: e.ok, total: e.n };
  }

  /* ---------- la question suivante ----------
   * banque : { savoir: fonction qui tire une question }. On reste deux ou trois questions sur le même savoir, puis on change. Une fois sur cinq, et plus souvent après trois erreurs d'affilée,
   * on révise un savoir su. Le reste du temps, on prend parmi les quatre premiers savoirs pas encore sus dont ceux d'avant tiennent. */
  var cours = { id: '', s: '', n: 0, ok: 0 }, rates = 0, derniers = [];      // derniers : les trois derniers savoirs demandés se reposent, pour ne pas buter dix fois sur le même
  function parmi(l) { return l[Math.floor(Math.random() * l.length)]; }
  function suivante(id, banque) {
    var j = J.un(id), age = niveau(j), d = lire(id), v = {}, l, s = null, q, k; SAVOIRS.forEach(function (x) { v[x.id] = etat(d, x, age); }); var sommet = SAVOIRS.reduce(function (m, x) { return v[x.id].ok > 1 && v[x.id].m >= 0.8 ? Math.max(m, x.age) : m; }, age);
    var dispo = SAVOIRS.filter(function (x) { return !!banque[x.id]; });
    if (cours.id === id && cours.s && cours.n < 3 && cours.ok < 2 && v[cours.s].m < 0.85) s = PAR[cours.s];
    if (!s) {
      var sus = dispo.filter(function (x) { return v[x.id].m >= 0.8 && derniers.indexOf(x.id) < 0 && x.age > sommet - 3; }), neufs = dispo.filter(function (x) { return v[x.id].m < 0.8 && derniers.indexOf(x.id) < 0 && x.avant.every(function (a) { return v[a].m >= 0.55; }); });
      neufs.sort(function (a, b) { return a.age - b.age; });
      if (sus.length && (Math.random() < (rates > 2 ? 0.6 : 0.2) || !neufs.length)) { sus.sort(function (a, b) { return v[a.id].j - v[b.id].j; }); s = parmi(sus.slice(0, 4)); }
      else { l = neufs.slice(0, 4); s = l.length ? l[Math.floor(Math.pow(Math.random(), 1.4) * l.length)] : dispo.filter(function (x) { return x.age <= age + 1; }).pop(); }
      if (cours.id !== id) derniers = []; derniers = derniers.concat(s.id).slice(-3); cours = { id: id, s: s.id, n: 0, ok: 0 };
    }
    for (k = 0; k < 40; k++) { q = banque[s.id](); if (d.r.indexOf(q.cle) < 0) break; }
    q.savoir = s.id; q.nom = s.nom; q.gain = d.r.indexOf(q.cle) >= 0 ? 0 : gain(v[s.id].h); q.risque = (v[s.id].ok ? perte(v[s.id].m, +(j || {}).age || 7) : Math.min(1, perte(v[s.id].m, 7))); q.petit = s.age < 6.3; cours.n++;
    return q;
  }
  function repondre(id, q, juste, ms) { if (juste) { cours.ok++; rates = 0; } else { cours.ok = 0; rates++; } return noter(id, q.savoir, juste, ms, q.cle, q.choix.length); }
  function bilan(id) { var j = J.un(id), d = lire(id), age = niveau(j); return SAVOIRS.map(function (s) { var e = etat(d, s, age); return { id: s.id, nom: s.nom, age: s.age, m: e.m, h: e.h, justes: e.ok, erreurs: e.ko, vu: !!d.s[s.id] && e.ok + e.ko > 0 }; }); }

  monde.Francais = { SAVOIRS: SAVOIRS, suivante: suivante, repondre: repondre, solder: solder, bilan: bilan, noter: noter, gain: gain, perte: perte,
    dit: function (savoir, juste, ms, quoi, choix) { var j = J && J.possible && J.actif(); if (!j || !PAR[savoir]) return null; var x = noter(j.id, savoir, !!juste, ms || 0, quoi || '', choix); if (x.points) J.annoncer(j, x.points, 0); return x; } };
  if (J && J.possible) {
    J.liste().forEach(function (j) { solder(j.id); });                          // une série interrompue la dernière fois
    if (monde.addEventListener) monde.addEventListener('pagehide', function () { var j = J.actif(); if (j) solder(j.id); });
  }
})(window);
