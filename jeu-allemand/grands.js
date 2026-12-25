// Guten Tag ! de 9 à 12 ans : neuf grandes gares où l'on réfléchit à la langue (articles, pluriels, verbes, heure, accusatif, ordre des mots, enquêtes).
// Chaque gare a deux règles et leurs mots à découvrir, puis deux fois cinq questions fabriquées au hasard, de plus en plus difficiles.
// Une question porte tout : ce qu'on voit (lignes, fr), ce qu'on entend (bulle), une aide par erreur possible (pq ou conseil), la règle (apres), et « encore » pour en refaire une pareille.
// {accolades} = de l'allemand. verifier.js refait chaque réponse avec ses propres tableaux.
(function (racine) {
  'use strict';
  var A = typeof module !== 'undefined' && module.exports ? require('./donnees.js') : racine.Allemand, M = A.MOTS, melange = A.melange, maj = A.maj;
  function un(t) { return t[A.alea(t.length)]; }
  function de(t) { return '{' + t + '}'; }
  function min(t) { return t.charAt(0).toLowerCase() + t.slice(1); }

  // ═════════ les cartes : une règle, ou un tableau de mots qui s'écoutent ═════════
  function regle(id, titre, texte, dit) { A.CARTES[id] = { id: id, genre: 'regle', titre: titre, texte: texte, dit: dit || [], montre: [id] }; }
  function tableau(id, titre, lignes, texte) { A.CARTES[id] = { id: id, genre: 'tableau', titre: titre, lignes: lignes, texte: texte || '', montre: [id] }; }

  regle('g_ein', 'Le chien, un chien', '{ein} va avec {der} et avec {das} : {der Hund}, {ein Hund} ; {das Pferd}, {ein Pferd}. {eine} va avec {die} : {die Katze}, {eine Katze}.');
  regle('g_er', 'Il ou elle ?', 'Pour ne pas répéter le nom, {der} devient {er}, {die} devient {sie} et {das} devient {es}. Même pour une chose : {Wo ist der Schuh? Er ist da.}');
  tableau('g_adj', 'Comment est-il ?', [['müde', 'fatigué'], ['klein', 'petit'], ['groß', 'grand'], ['schnell', 'rapide'], ['lustig', 'drôle'], ['im Garten', 'dans le jardin']], '{er ist}, {sie ist}, {es ist} : un seul. {sie sind} : plusieurs.');
  regle('g_pl1', 'Un, plusieurs', 'Au pluriel, {der}, {die} et {das} deviennent tous {die}. Mais la fin du nom change de plusieurs façons : {‑e}, {‑n}, {‑er}, {‑s}, ou rien du tout !');
  tableau('g_pl2', 'Les deux points', [['Maus, Mäuse', 'souris'], ['Haus, Häuser', 'maison'], ['Hand, Hände', 'main'], ['Baum, Bäume', 'arbre'], ['Frosch, Frösche', 'grenouille'], ['Buch, Bücher', 'livre']], 'Souvent, {a}, {o} et {u} prennent deux points au pluriel.');
  tableau('g_pl3', 'Sans les deux points', [['Hund, Hunde', 'chien'], ['Katze, Katzen', 'chat'], ['Biene, Bienen', 'abeille'], ['Baby, Babys', 'bébé'], ['Igel, Igel', 'hérisson'], ['Kuchen, Kuchen', 'gâteau']], 'Pour {Igel} et {Kuchen}, rien ne change : c’est l’article ou le verbe qui dit s’il y en a plusieurs.');
  tableau('g_verbe', 'Jouer', [['ich spiele', 'je joue'], ['du spielst', 'tu joues'], ['er spielt', 'il joue'], ['wir spielen', 'nous jouons'], ['ihr spielt', 'vous jouez'], ['sie spielen', 'ils jouent']], 'La fin du verbe change avec la personne.');
  tableau('g_vmots', 'Des verbes', [['lernen', 'apprendre'], ['kaufen', 'acheter'], ['trinken', 'boire'], ['hören', 'écouter'], ['machen', 'faire'], ['wohnen', 'habiter']]);
  tableau('g_sein', 'Être et avoir', [['ich bin, ich habe', 'je suis, j’ai'], ['du bist, du hast', 'tu es, tu as'], ['er ist, er hat', 'il est, il a'], ['wir sind, wir haben', 'nous sommes, nous avons'], ['ihr seid, ihr habt', 'vous êtes, vous avez'], ['sie sind, sie haben', 'ils sont, ils ont']], 'Pour l’âge, on dit « je suis » : {Ich bin zehn Jahre alt.}');
  regle('g_h1', 'Après, avant', '{nach} veut dire « après » et {vor} « avant ». {Viertel nach drei} : 3 h 15. {Viertel vor drei} : 2 h 45. {zehn vor drei} : 2 h 50.');
  regle('g_h2', 'Le piège de halb', '{halb vier}, ce n’est pas 4 h 30 ! C’est « la moitié du chemin vers quatre heures » : 3 h 30.');
  regle('g_h3', 'De une heure à l’autre', 'Pour savoir combien de temps il reste, écris les deux heures en français, puis compte les minutes. {um halb acht} veut dire « à 7 h 30 ».');
  regle('g_acc', 'Ein devient einen', 'Après {ich habe}, {ich sehe} ou {ich möchte}, les noms en {der} prennent {einen} : {Ich habe einen Hund.} Avec {die} et {das}, rien ne change : {eine Katze}, {ein Pferd}.');
  regle('g_kein', 'Pas de…', '{kein} veut dire « pas de ». Il finit comme {ein} : {keinen Hund}, {keine Katze}, {kein Pferd}.');
  regle('g_den', 'Der devient den', '{der} devient {den} pour celui qu’on voit, qu’on cherche ou qu’on mange. Le sujet garde {der}, même à la fin : {Den Fisch sieht der Bär.} C’est l’ours qui voit le poisson.');
  regle('g_v2', 'Le verbe en deuxième', 'Le verbe garde toujours la deuxième place. Si on commence par {heute}, la personne passe derrière le verbe : {Ich spiele heute. Heute spiele ich.}');
  tableau('g_temps', 'Quand ?', [['heute', 'aujourd’hui'], ['morgen', 'demain'], ['jetzt', 'maintenant'], ['am Montag', 'lundi'], ['am Abend', 'le soir'], ['im Sommer', 'en été']]);
  regle('g_ouinon', 'Oui ou non ?', 'Pour une question à laquelle on répond oui ou non, le verbe passe devant tout le monde : {Spielst du Fußball?}');
  tableau('g_q1', 'Les mots des questions', [['wo?', 'où ? (on y est)'], ['wohin?', 'où ? (on y va)'], ['woher?', 'd’où ?'], ['wann?', 'quand ?'], ['warum?', 'pourquoi ?'], ['wie viele?', 'combien ?']], '{weil} veut dire « parce que ».');
  regle('g_voy', 'Des voyelles qui changent', 'Dans certains verbes, avec {du} et {er}, le a devient ä et le e devient i ou ie. Avec {ich}, {wir} et {ihr}, rien ne change.');
  tableau('g_voy2', 'Avec lui, avec nous', [['er fährt, wir fahren', 'il va, nous allons (en train, en voiture)'], ['er schläft, wir schlafen', 'il dort, nous dormons'], ['er liest, wir lesen', 'il lit, nous lisons'], ['er isst, wir essen', 'il mange, nous mangeons'], ['er sieht, wir sehen', 'il voit, nous voyons'], ['er spricht, wir sprechen', 'il parle, nous parlons']]);
  regle('g_sep', 'Des verbes en deux morceaux', 'Certains verbes se coupent : leur premier morceau part tout au bout de la phrase. {aufstehen}, se lever : {Ich stehe um sieben Uhr auf.}');
  tableau('g_sep2', 'Ils se coupent en deux', [['aufstehen', 'se lever'], ['einkaufen', 'faire les courses'], ['mitkommen', 'venir avec quelqu’un'], ['fernsehen', 'regarder la télévision'], ['anrufen', 'téléphoner à quelqu’un'], ['aufräumen', 'ranger']]);
  tableau('g_mod', 'Pouvoir, devoir, vouloir', [['ich kann, er kann', 'je peux, il peut'], ['ich muss, er muss', 'je dois, il doit'], ['ich will, er will', 'je veux, il veut'], ['du kannst, du musst, du willst', 'tu peux, tu dois, tu veux'], ['wir können, wir müssen', 'nous pouvons, nous devons'], ['wir wollen', 'nous voulons']], '{ich} et {er} ont la même forme, sans t à la fin.');
  regle('g_mod2', 'L’autre verbe au bout', 'Avec {können}, {müssen} et {wollen}, l’autre verbe attend tout au bout, sans changer : {Ich muss heute lernen.} {können} veut aussi dire « savoir faire » : {Er kann schwimmen}, il sait nager.');
  regle('g_weil', 'Parce que', 'Après {weil}, « parce que », le verbe part au bout de la phrase : {Ich bleibe hier, weil ich müde bin.}');
  tableau('g_enq1', 'Mots d’enquête', [['aber', 'mais'], ['nicht', 'ne… pas'], ['ihr Bruder', 'son frère (à elle)'], ['sein Bruder', 'son frère (à lui)'], ['zuerst, dann', 'd’abord, ensuite'], ['er bleibt zu Hause', 'il reste à la maison']]);
  tableau('g_enq2', 'Pour comparer', [['später', 'plus tard'], ['jünger als', 'plus jeune que'], ['größer als', 'plus grand que'], ['nicht um neun, sondern um zehn', 'pas à neuf heures, mais à dix heures'], ['nicht in der Tasche', 'pas dans le sac'], ['unter dem Baum', 'sous l’arbre']]);
  tableau('g_enq3', 'Pour répondre', [['Schade!', 'Dommage !'], ['Ja, gern!', 'Oui, volontiers !'], ['vielleicht', 'peut-être'], ['noch', 'encore'], ['Geschwister', 'des frères et sœurs'], ['zu spät', 'trop tard']], 'Pour trouver la réplique qui manque, lis aussi celle d’après !');

  function gloses(l) { return l.map(function (id) { return A.complet(id) + ' : ' + M[id].fr; }).join(', '); }

  // ═════════ les fabriques ═════════
  // qcm : lignes à lire ([qui, texte] avec ___ pour le trou), un indice en français, une bonne réponse, et des fausses avec leur explication
  function qcm(o) {
    var L = 'abcd', opts = [{ id: 'a' }], pq = {}, cle = o.enfr ? 'fr' : 'de', faux = melange(o.faux).slice(0, o.n || 2); opts[0][cle] = o.bon;
    faux.forEach(function (f, i) { var x = { id: L.charAt(i + 1) }; x[cle] = f[0]; opts.push(x); pq[x.id] = f[1]; });
    return { type: o.type || 'trou', consigne: o.consigne, lignes: o.lignes || [], fr: o.fr || '', horloge: o.horloge || '', bulle: o.entendu ? { de: o.entendu, cache: true } : null, bonne: 'a', bon: o.bon, opts: melange(opts), pq: pq, mots: [o.carte], apres: o.apres, preuve: o.preuve };
  }
  function rang(o) {      // des wagons à remettre dans l'ordre, plus un wagon faux
    var s = o.suite, t; do { t = melange(s.concat(o.trop.map(function (x) { return x[0]; }))); } while (t.slice(0, s.length).join() === s.join());
    return { type: 'rang', consigne: o.consigne || 'Accroche les wagons dans l’ordre. Un wagon est en trop !', modele: o.fr, bulle: { de: s.join(' '), cache: true }, suite: s, tuiles: t, mots: [o.carte], apres: o.apres, preuve: o.preuve,
      conseil: function (x, k) { var f = o.trop.filter(function (y) { return y[0] === x; })[0]; return f ? f[1] : k === 0 ? 'Cherche le wagon qui commence par une majuscule de début de phrase : {' + s[0] + '}.' : o.places[k]; } };
  }
  function faute(o) {     // une phrase, un mot faux à toucher
    return { type: 'faute', consigne: o.consigne, tokens: o.tokens, fr: o.fr || '', bonne: o.i, corrige: o.corrige, mots: [o.carte], apres: o.apres, preuve: o.preuve, conseil: function (i) { return o.aide(+i); } };
  }
  function lis(o) { o.type = 'lis'; o.enfr = true; return qcm(o); }

  // ----- 1. articles et pronoms -----
  var DER = ['hund', 'fuchs', 'schuh', 'apfel', 'ball', 'fisch', 'zug'], DIE = ['katze', 'eule', 'maus', 'tasche', 'birne', 'tuer', 'kuh'], DAS = ['pferd', 'schwein', 'buch', 'haus', 'boot', 'geschenk'];
  var PRON = { der: 'er', die: 'sie', das: 'es' }, G = {};
  function art(id) { return M[id].art; }
  function indef(fr) { return fr.replace(/^le /, 'un ').replace(/^la /, 'une '); }
  G.ein = function () {
    var id = un(un([DER, DIE, DAS])), f = art(id) === 'die', bon = f ? 'eine' : 'ein', autre = f ? 'ein' : 'eine', N = M[id].de;
    return qcm({ carte: 'g_ein', consigne: 'Le ou un ? Trouve le petit mot qui manque.', lignes: [['', A.complet(id)], ['', '___ ' + N]], fr: M[id].fr + ' → ' + indef(M[id].fr), bon: bon,
      faux: [[autre, de(autre) + ' va avec ' + (f ? '{der} et {das}' : '{die}') + '. Ici, on part de ' + de(A.complet(id)) + '.'], ['einen', '{einen} sert après {ich habe} ou {ich sehe}. Ici, on nomme seulement : pars de ' + de(A.complet(id)) + '.']], apres: de(A.complet(id)) + ' donne ' + de(bon + ' ' + N) + '.', preuve: { k: 'ein', id: id } });
  };
  G.die = function () {
    var id = un(DIE), N = M[id].de;
    return qcm({ carte: 'g_ein', consigne: 'Un petit mot en cache un autre. Lequel ?', lignes: [['', 'eine ' + N], ['', '___ ' + N]], fr: indef(M[id].fr) + ' → ' + M[id].fr, bon: 'die',
      faux: [['der', '{der} donnerait {ein}. Ici, on lit ' + de('eine ' + N) + '.'], ['das', '{das} donnerait {ein}. Ici, on lit ' + de('eine ' + N) + '.']], apres: 'Seul {die} donne {eine} : ' + de('eine ' + N) + ', donc ' + de('die ' + N) + '.', preuve: { k: 'die', id: id } });
  };
  G.er = function () {
    var id = un(un([['schuh', 'apfel', 'hund', 'zug'], ['katze', 'tasche', 'maus', 'birne'], ['buch', 'boot', 'pferd', 'geschenk']])), a = art(id), bon = PRON[a], N = M[id].de;
    return qcm({ carte: 'g_er', consigne: 'Il, elle… Quel mot remplace le nom ?', lignes: [['h', 'Wo ist ' + A.complet(id) + '?'], ['e', '___ ist da.']], fr: 'Où est ' + M[id].fr + ' ?', bon: maj(bon),
      faux: ['der', 'die', 'das'].filter(function (x) { return x !== a; }).map(function (x) { return [maj(PRON[x]), de(maj(PRON[x])) + ' remplace un nom en ' + de(x) + '. Ne te fie pas au français : en allemand, c’est ' + de(A.complet(id)) + '.']; }), apres: de(a) + ' devient ' + de(bon) + ' : ' + de(A.complet(id)) + ', ' + de(maj(bon) + ' ist da.'), preuve: { k: 'er', id: id } });
  };
  G.tri = function () {
    var l = melange([un(DER), un(DIE), un(DAS), un(DER.concat(DIE, DAS))]), v = {}; l = l.filter(function (x) { return !v[x] && (v[x] = 1); });
    return { type: 'tri', consigne: 'Quel wagon remplace ce nom ?', bacs: ['er', 'sie', 'es'], objets: l.map(function (x) { return { id: x, bac: PRON[art(x)] }; }), mots: ['g_er'], article: true, bravo: '', conseil: function (x) { return 'Regarde son petit mot : ' + de(A.complet(x)) + ', donc ' + de(PRON[art(x)]) + '.'; }, preuve: { k: 'tri' } };
  };
  var DUOS = [['hund', 'katze'], ['fuchs', 'eule'], ['pferd', 'kuh'], ['vater', 'mutter'], ['bruder', 'schwester'], ['opa', 'oma'], ['schwein', 'maus'], ['frosch', 'ente']], ADJ = [['müde', 'fatigué'], ['klein', 'petit'], ['groß', 'grand'], ['schnell', 'rapide'], ['lustig', 'drôle']];
  G.qui = function () {
    var d = un(DUOS), a = un(ADJ), k = A.alea(3), x = d[0], y = d[1], p = PRON[art(x)], debut = k ? [y, x] : [x, y], t = maj(A.complet(debut[0])) + ' und ' + A.complet(debut[1]) + ' sind im Garten. ', fin = [maj(p) + ' ist ', 'Sie ist ', 'Sie sind '][k] + a[0] + '.', noms1 = [M[x].fr, M[y].fr, 'les deux'];
    var pq = ['Pour ' + M[x].fr + ', on dirait ' + de(maj(p) + ' ist ' + a[0] + '.'), 'Pour ' + M[y].fr + ', on dirait ' + de('Sie ist ' + a[0] + '.'), 'Pour les deux, on dirait ' + de('Sie sind ' + a[0] + '.')];
    return lis({ carte: 'g_er', consigne: 'Écoute, puis mène l’enquête !', entendu: t + fin, lignes: [['q', 'Qui est ' + a[1] + ' ?']], fr: '(' + gloses(d) + ')', bon: maj(noms1[k]), faux: [0, 1, 2].filter(function (i) { return i !== k; }).map(function (i) { return [maj(noms1[i]), pq[i] + ' Écoute la deuxième phrase.']; }),
      apres: de(fin) + ' ' + (k === 2 ? '{sie sind}, c’est plusieurs : les deux.' : de(maj(PRON[art(d[k])])) + ' remplace ' + de(A.complet(d[k])) + '.'), preuve: { k: 'qui', duo: d } });
  };
  G.fauteein = function () {
    var f = un(DIE), m = un(DER.concat(DAS)), tordF = A.alea(2) === 0, t = ['Das', 'ist', tordF ? 'ein' : 'eine', M[f].de, 'und', 'das', 'ist', tordF ? 'ein' : 'eine', M[m].de + '.'], i = tordF ? 2 : 7, bon = tordF ? 'eine' : 'ein', id = tordF ? f : m, ok = tordF ? m : f;
    return faute({ carte: 'g_ein', consigne: 'Un petit mot est faux. Touche-le !', tokens: t, i: i, corrige: bon, fr: '(' + A.complet(f) + ', ' + A.complet(m) + ')', apres: de(A.complet(id)) + ' donne ' + de(bon + ' ' + M[id].de) + '.', preuve: { k: 'fauteein' },
      aide: function (x) { return x === 2 || x === 7 ? 'Celui-là est juste : ' + de(A.complet(ok)) + ' donne ' + de(t[x] + ' ' + M[ok].de) + '.' : 'Ce mot est juste. Regarde les deux petits mots {ein} et {eine} : vont-ils bien avec leur nom ?'; } });
  };

  // ----- 2. pluriels -----
  var PL = { hund: [['Hünde', 'p'], ['Hunder', 'f']], katze: [['Katzes', 'f'], ['Katzer', 'f']], haus: [['Hauser', 'm'], ['Häuse', 'f']], maus: [['Mause', 'm'], ['Mäuser', 'f']], frosch: [['Frosche', 'm'], ['Fröscher', 'f']], buch: [['Bucher', 'm'], ['Büche', 'f']], baby: [['Babyen', 'f'], ['Babyer', 'f']], igel: [['Igels', 'f'], ['Igele', 'f']],
    hand: [['Hande', 'm'], ['Händer', 'f']], baum: [['Baume', 'm'], ['Bäumer', 'f']], biene: [['Bienes', 'f'], ['Biener', 'f']], kuchen: [['Küchen', 'c'], ['Kuchens', 'f']] }, PLIDS = Object.keys(PL);
  function finPl(id) { var s = M[id].de, p = M[id].pl; return p === s ? 'rien ne change' : (/[äöü]/.test(p) && !/[äöü]/.test(s) ? 'deux points, et ' : '') + '{‑' + p.slice(s.length) + '} à la fin'; }
  function pluriel(ids) { return function () {
    var id = un(ids), s = M[id].de, p = M[id].pl, f = PL[id].map(function (x) { return [x[0], x[1] === 'm' ? 'La fin est bonne, mais il manque les deux points. Pense à ' + de(p) + '.' : x[1] === 'c' ? 'Attention, {Küchen}, ce sont des cuisines ! Pour des gâteaux, le mot ne change pas.' : x[1] === 'p' ? 'Non : ici, on n’ajoute pas de deux points. Un seul : ' + de(s) + ', plusieurs : ' + de(p) + '.' : 'Ce n’est pas la bonne fin. Un seul : ' + de(s) + ', plusieurs : ' + de(p) + '.']; });
    if (p !== s) f.push([s, de(s) + ', c’est quand il n’y en a qu’un.']);
    return qcm({ carte: /[äöü]/.test(p) ? 'g_pl2' : 'g_pl3', consigne: 'Un, puis deux. Trouve le pluriel !', lignes: [['', A.un(id) + ' ' + s], ['', 'zwei ___']], fr: M[id].fr, bon: p, faux: f, n: 3, apres: de(A.complet(id)) + ', ' + de('die ' + p) + ' : ' + finPl(id) + '.', preuve: { k: 'pluriel', id: id } });
  }; }
  var POINTS = PLIDS.filter(function (x) { return /[äöü]/.test(M[x].pl) && x !== 'hund'; });
  G.pluriel = pluriel(PLIDS); G.points = pluriel(POINTS);
  G.diepl = function () {
    var id = un(PLIDS.filter(function (x) { return art(x) !== 'die'; })), a = art(id), autre = a === 'der' ? 'das' : 'der';
    return qcm({ carte: 'g_pl1', consigne: 'Et l’article, au pluriel ?', lignes: [['', A.complet(id)], ['', '___ ' + M[id].pl]], fr: M[id].fr, bon: 'die', faux: [[a, de(a) + ', c’est pour un seul : ' + de(A.complet(id)) + '. Ici, il y en a plusieurs.'], [autre, 'Au pluriel, il n’y a plus qu’un seul article, le même pour tous les noms.']], apres: 'Au pluriel, tous les noms prennent {die} : ' + de('die ' + M[id].pl) + '.', preuve: { k: 'diepl', id: id } });
  };
  G.istsind = function () {
    var id = un(['igel', 'kuchen', 'eichhoernchen', 'igel', 'kuchen', 'hund', 'katze', 'maus', 'buch']), pl = A.alea(2) === 1, s = M[id].de, p = M[id].pl, muet = s === p, bon = pl ? 'sind' : 'ist', autre = pl ? 'ist' : 'sind', N = pl ? p : s, a = pl ? 'die' : art(id);
    return qcm({ carte: 'g_pl3', consigne: 'Un seul, ou plusieurs ? Choisis le verbe.', lignes: [['', maj(a) + ' ' + N + ' ___ hier.']], fr: '(' + A.complet(id) + ' : ' + M[id].fr + ')', bon: bon,
      faux: [[autre, muet ? 'Le nom ne change pas : c’est l’article qui parle. Un seul, c’est ' + de(A.complet(id)) + '.' : 'Regarde la fin du nom. Un seul : ' + de(A.complet(id)) + ', plusieurs : ' + de('die ' + p) + '.'], ['bin', '{bin} va seulement avec {ich}.']], apres: de(maj(a) + ' ' + N + ' ' + bon + ' hier.') + ' ' + (pl ? 'Il y en a plusieurs.' : 'Il n’y en a qu’un.'), preuve: { k: 'istsind', id: id, pl: pl } });
  };
  G.entendpl = function (c) {
    if (c && c.audible === false) return G.points(c);
    var id = un(['maus', 'frosch', 'hand', 'baum', 'haus', 'buch', 'katze', 'hund']), pl = A.alea(2) === 1, s = M[id].de, p = M[id].pl, x = ['Hier ist ' + A.un(id) + ' ' + s + '.', 'Hier sind drei ' + p + '.'], b = pl ? 1 : 0;
    return qcm({ carte: 'g_pl2', consigne: 'Écoute bien : quelle phrase entends-tu ?', entendu: x[b], bon: x[b], faux: [[x[1 - b], 'Écoute la fin du nom : ' + de(s) + ' ou ' + de(p) + ' ?'], [pl ? 'Hier sind zwei ' + p + '.' : 'Hier sind zwei ' + p + '.', pl ? 'Le nom est juste, mais écoute le nombre !' : 'Tu entends {ist} : il n’y en a qu’un seul.']], apres: de(s) + ', ' + de(p) + ' : ' + finPl(id) + '.', preuve: { k: 'entend' } });
  };
  G.somme = function () {
    var l = melange(['hund', 'katze', 'igel', 'maus', 'frosch', 'biene']).slice(0, 3), n = [2 + A.alea(3), 2 + A.alea(4), 1], tot = n[0] + n[1] + 1, m = n.map(function (x, i) { return A.plur(x, l[i]); }), t = 'Im Garten sind ' + m[0] + ', ' + m[1] + ' und ' + m[2] + '.';
    return lis({ carte: 'g_pl1', consigne: 'Écoute, puis calcule !', entendu: t, lignes: [['q', 'Combien d’animaux en tout ?']], bon: String(tot), faux: [[String(tot - 1), 'Tu as oublié quelqu’un : ' + de(m[2]) + ', cela compte pour un !'], [String(tot + 1), 'C’est trop. ' + de(m[0]) + ', ' + de(m[1]) + ' et ' + de(m[2]) + '.']], apres: n[0] + ' + ' + n[1] + ' + 1 = ' + tot + '. ' + de(t), preuve: { k: 'somme' } });
  };

  // ----- 3. les verbes -----
  var PERS = ['ich', 'du', 'er', 'wir', 'ihr', 'sie'], SUJ = [['ich', 'je'], ['du', 'tu'], ['Tom', 'Tom'], ['wir', 'nous'], ['ihr', 'vous'], ['Anna und Tom', 'Anna et Tom']];
  var V = {     // forme de base, les six personnes en français, un complément
    spielen: ['spiel', 'joue joues joue jouons jouez jouent', 'Fußball', 'au foot'], lernen: ['lern', 'apprends apprends apprend apprenons apprenez apprennent', 'Deutsch', 'l’allemand'], kaufen: ['kauf', 'achète achètes achète achetons achetez achètent', 'Äpfel', 'des pommes'],
    trinken: ['trink', 'bois bois boit buvons buvez boivent', 'Milch', 'du lait'], hoeren: ['hör', 'écoute écoutes écoute écoutons écoutez écoutent', 'Musik', 'de la musique'], machen: ['mach', 'fais fais fait faisons faites font', 'einen Kuchen', 'un gâteau'], wohnen: ['wohn', 'habite habites habite habitons habitez habitent', 'in Berlin', 'à Berlin'] }, VERBES = Object.keys(V);
  var FINS = ['e', 'st', 't', 'en', 't', 'en'], QUI = { e: 'ich', st: 'du', t: 'er} et {ihr', en: 'wir} et {sie' };
  function forme(v, p) { return V[v][0] + FINS[p]; }
  function je(t) { return t.replace(/^(je|Je) (?=[aeéêhiou])/, function (x, j) { return j.charAt(0) + '’'; }); }
  function phraseFr(v, p) { return maj(je(SUJ[p][1] + ' ' + V[v][1].split(' ')[p] + ' ' + V[v][3])); }
  function vaAvec(v, f) { return de(V[v][0] + f) + ' va avec {' + QUI[f] + '}.'; }
  G.fin = function () {
    var v = un(VERBES), p = A.alea(6), f = FINS[p], s = SUJ[p][0], dit = p === 2 ? '{Tom}, c’est comme {er}. ' : p === 5 ? '{Anna und Tom}, ils sont deux : comme {sie}. ' : '';
    return qcm({ carte: 'g_verbe', consigne: 'Quelle est la bonne fin du verbe ?', lignes: [['', maj(s) + ' ___ ' + V[v][2] + '.']], fr: phraseFr(v, p) + '.', bon: forme(v, p), faux: ['e', 'st', 't', 'en'].filter(function (x) { return x !== f; }).map(function (x) { return [V[v][0] + x, vaAvec(v, x) + ' ' + (dit || 'Ici, c’est ' + de(s) + '.')]; }), n: 3, apres: dit + de(maj(s) + ' ' + forme(v, p) + ' ' + V[v][2] + '.'), preuve: { k: 'fin', v: v, p: p } });
  };
  G.pronom = function () {
    var v = un(VERBES), p = A.alea(4), autres = [0, 1, 2, 3].filter(function (x) { return x !== p; });
    return qcm({ carte: 'g_verbe', consigne: 'Qui parle ? Regarde la fin du verbe.', lignes: [['', '___ ' + forme(v, p) + ' ' + V[v][2] + '.']], bon: maj(PERS[p]), faux: autres.map(function (x) { return [maj(PERS[x]), 'Avec ' + de(PERS[x]) + ', on dirait ' + de(PERS[x] + ' ' + forme(v, x)) + '.']; }), n: 3, apres: de(maj(PERS[p]) + ' ' + forme(v, p) + ' ' + V[v][2] + '.') + ' ' + maj(je(['je', 'tu', 'il', 'nous'][p] + ' ' + V[v][1].split(' ')[p] + ' ' + V[v][3])) + '.', preuve: { k: 'pronom', v: v, p: p } });
  };
  var SEIN = ['bin', 'bist', 'ist', 'sind', 'seid', 'sind'], HABEN = ['habe', 'hast', 'hat', 'haben', 'habt', 'haben'];
  var ETRE = [['müde.', 1, ['Je suis fatigué.', 'Tu es fatigué.', 'Tom est fatigué.', 'Nous sommes fatigués.', 'Vous êtes fatigués.', 'Anna et Tom sont fatigués.']], ['zehn Jahre alt.', 1, ['J’ai dix ans.', 'Tu as dix ans.', 'Tom a dix ans.', 'Nous avons dix ans.', 'Vous avez dix ans.', 'Anna et Tom ont dix ans.']], ['einen Hund.', 0, ['J’ai un chien.', 'Tu as un chien.', 'Tom a un chien.', 'Nous avons un chien.', 'Vous avez un chien.', 'Anna et Tom ont un chien.']], ['Hunger.', 0, ['J’ai faim.', 'Tu as faim.', 'Tom a faim.', 'Nous avons faim.', 'Vous avez faim.', 'Anna et Tom ont faim.']]];
  G.etre = function () {
    var e = un(ETRE), p = A.alea(6), T = e[1] ? SEIN : HABEN, U = e[1] ? HABEN : SEIN, s = SUJ[p][0], q = (p + 1 + A.alea(2)) % 6; if (T[q] === T[p]) q = (p + 1) % 6; var age = /alt/.test(e[0]);
    return qcm({ carte: 'g_sein', consigne: 'Être ou avoir ? À la bonne personne !', lignes: [['', maj(s) + ' ___ ' + e[0]]], fr: e[2][p], bon: T[p], faux: [[U[p], de(U[p]) + ', c’est le verbe ' + (e[1] ? '« avoir »' : '« être »') + '. ' + (age ? 'En allemand, pour l’âge, on dit « être » !' : 'Relis la phrase en français.')], [T[q], de(T[q]) + ' va avec ' + de(PERS[q]) + '.']], apres: de(maj(s) + ' ' + T[p] + ' ' + e[0]) + (age ? ' Pour l’âge, l’allemand dit « être », pas « avoir ».' : ' ' + e[2][p]), preuve: { k: 'etre', p: p, sein: !!e[1] } });
  };
  G.miroir = function () {      // la question dit « tu », la réponse dit « je »
    var v = un(VERBES), pl = A.alea(2) === 1, q = pl ? 4 : 1, r = pl ? 3 : 0, compl = V[v][2], quest = maj(forme(v, q)) + ' ' + PERS[q] + ' ' + compl + '?';
    return qcm({ carte: 'g_verbe', consigne: 'Réponds à la question !', lignes: [['h', quest], ['e', 'Ja, ___ ' + compl + '.']], bon: PERS[r] + ' ' + forme(v, r), faux: [[PERS[q] + ' ' + forme(v, q), 'Là, tu parles de la personne qui demande ! Pour parler de ' + (pl ? 'nous' : 'toi') + ', dis ' + de(PERS[r]) + '.'], [PERS[r] + ' ' + forme(v, q), de(PERS[r]) + ' est juste, mais ' + de(forme(v, q)) + ' va avec ' + de(PERS[q]) + '.']], apres: de(PERS[q]) + ' dans la question, ' + de(PERS[r]) + ' dans la réponse. ' + maj(je((pl ? 'nous ' : 'je ') + V[v][1].split(' ')[r] + ' ' + V[v][3])) + '.', preuve: { k: 'miroir', v: v, r: r } });
  };
  G.fauteverbe = function () {
    var v = melange(VERBES.filter(function (x) { return x !== 'machen'; })).slice(0, 2), p = [0, 1, 3][A.alea(3)], r = p === 1 ? 2 : 1, tordu = A.alea(2), ps = [p, r], f = ps.map(function (x, i) { var bon = FINS[x], faux = un(['e', 'st', 't', 'en'].filter(function (y) { return y !== bon; })); return V[v[i]][0] + (i === tordu ? faux : bon); }), t = [], pos = [];
    [0, 1].forEach(function (i) { if (i) t.push('und'); t.push(i ? SUJ[ps[i]][0] : maj(SUJ[ps[i]][0])); pos.push(t.length); t.push(f[i]); (V[v[i]][2] + (i ? '.' : '')).split(' ').forEach(function (w) { t.push(w); }); });
    var bon = forme(v[tordu], ps[tordu]), S = SUJ[ps[tordu]][0];
    return faute({ carte: 'g_verbe', consigne: 'Un verbe a la mauvaise fin. Touche-le !', tokens: t, i: pos[tordu], corrige: bon, apres: 'On dit ' + de(S + ' ' + bon) + '.', preuve: { k: 'fauteverbe' }, aide: function (i) { var k = pos.indexOf(i); return k >= 0 ? 'Celui-là est juste : ' + de(SUJ[ps[k]][0] + ' ' + f[k]) + '.' : 'Ce n’est pas un verbe. Cherche les deux mots qui disent ce qu’on fait.'; } });
  };

  // ----- 4. l'heure -----
  function h12(h) { return (h + 11) % 12 + 1; }
  function dire(h, m) { h = h12(h); var s = h12(h + 1), n = A.nombre; return m === 0 ? (h === 1 ? 'ein' : n(h)) + ' Uhr' : m === 15 ? 'Viertel nach ' + n(h) : m === 30 ? 'halb ' + n(s) : m === 45 ? 'Viertel vor ' + n(s) : m < 30 ? n(m) + ' nach ' + n(h) : n(60 - m) + ' vor ' + n(s); }
  function hfr(h, m) { return h12(h) + ' h' + (m ? ' ' + (m < 10 ? '0' : '') + m : ''); }
  function pourquoiHeure(h, m) { var s = h12(h + 1); return de(dire(h, m)) + ' : ' + (m === 0 ? hfr(h, 0) : m === 30 ? 'la moitié du chemin vers ' + s + ' heure' + (s > 1 ? 's' : '') + ', donc ' + hfr(h, 30) : m < 30 ? (m === 15 ? 'un quart d’heure' : m + ' minutes') + ' après ' + hfr(h, 0) + ', donc ' + hfr(h, m) : (m === 45 ? 'un quart d’heure' : 60 - m + ' minutes') + ' avant ' + hfr(s, 0) + ', donc ' + hfr(h, m)) + '.'; }
  function pieges(h, m) { return m === 0 ? [[h + 1, 0], [h, 30]] : m === 30 ? [[h + 1, 30], [h + 1, 0]] : m < 30 ? [[h - 1, 60 - m], [h + 1, m]] : [[h + 1, 60 - m], [h + 1, m]]; }
  function hid(h, m) { return 'h' + h12(h) + '_' + m; }
  function minutes(l) { return function () { return un(l); }; }
  function horloges(tire) { return function () {
    var h = 1 + A.alea(12), m = tire(), l = [[h, m]].concat(pieges(h, m)), pq = {}; l.slice(1).forEach(function (x) { pq[hid(x[0], x[1])] = 'Cette horloge montre ' + hfr(x[0], x[1]) + ' : ' + de(dire(x[0], x[1])) + '. ' + (m === 30 ? 'Pense au piège de {halb} !' : m === 0 ? 'Cherche ' + hfr(h, 0) + '.' : m < 30 ? '{nach}, c’est après.' : '{vor}, c’est avant.'); });
    return { type: 'heure', consigne: 'Touche l’horloge qui montre cette heure !', bulle: { de: 'Es ist ' + dire(h, m) + '.' }, bonne: hid(h, m), opts: melange(l).map(function (x) { return { id: hid(x[0], x[1]) }; }), pq: pq, mots: [m === 30 ? 'g_h2' : 'g_h1'], apres: pourquoiHeure(h, m), preuve: { k: 'heure', h: h, m: m } };
  }; }
  function lireHeure(tire) { return function () {
    var h = 1 + A.alea(12), m = tire();
    return qcm({ carte: m === 30 ? 'g_h2' : 'g_h1', consigne: 'Quelle heure est-il ?', horloge: hid(h, m), bon: 'Es ist ' + dire(h, m) + '.', faux: pieges(h, m).map(function (x) { return ['Es ist ' + dire(x[0], x[1]) + '.', de(dire(x[0], x[1])) + ', c’est ' + hfr(x[0], x[1]) + '. Regarde encore l’horloge.']; }), apres: pourquoiHeure(h, m), preuve: { k: 'lireheure', h: h, m: m } });
  }; }
  var TETE = [['Der Zug kommt um ', 'Le train arrive'], ['Der Film beginnt um ', 'Le film commence'], ['Der Bus kommt um ', 'Le bus arrive']];
  G.attente = function () {
    var h = 1 + A.alea(10), m = un([0, 15, 30, 45]), d = un([15, 30, 45]), e = un(TETE), m2 = (m + d) % 60, h2 = h + (m + d >= 60 ? 1 : 0), t = 'Es ist ' + dire(h, m) + '. ' + e[0] + dire(h2, m2) + '.', f = [15, 30, 45, 60].filter(function (x) { return x !== d; });
    return lis({ carte: 'g_h3', consigne: 'Écoute les deux heures, puis calcule !', entendu: t, lignes: [['q', e[1] + ' dans combien de temps ?']], bon: d + ' minutes', faux: f.map(function (x) { return [x + ' minutes', 'Écris les deux heures : ' + de(dire(h, m)) + ', c’est ' + hfr(h, m) + '. ' + de(dire(h2, m2)) + ', c’est ' + hfr(h2, m2) + '.']; }), apres: 'De ' + hfr(h, m) + ' à ' + hfr(h2, m2) + ', il y a ' + d + ' minutes.', preuve: { k: 'attente' } });
  };

  // ----- 5. l'accusatif -----
  var ADER = ['hund', 'ball', 'apfel', 'kuchen', 'fisch', 'regenschirm'], ADIE = ['katze', 'tasche', 'birne', 'banane', 'zitrone'], ADAS = ['buch', 'boot', 'pferd', 'geschenk', 'schwein'], VOIR = [['Ich habe', 'J’ai'], ['Ich sehe', 'Je vois'], ['Ich möchte', 'Je voudrais']];
  function acc(id) { return A.un(id, true); }
  function genreDit(id) { return 'Ici, c’est ' + de(A.complet(id)) + '.'; }
  var EIN = [['einen', '{einen} va avec les noms en {der}. '], ['eine', '{eine} va avec les noms en {die}. '], ['ein', 'Après {ich habe} ou {ich sehe}, {ein} va seulement avec les noms en {das}. ']];
  G.acc = function () {
    var id = un(un([ADER, ADER, ADIE, ADAS])), v = un(VOIR), b = acc(id), f = indef(M[id].fr);
    return qcm({ carte: 'g_acc', consigne: 'Un, une… Quel petit mot manque ?', lignes: [['', v[0] + ' ___ ' + M[id].de + '.']], fr: v[1] + ' ' + f + '. (' + A.complet(id) + ')', bon: b, faux: EIN.filter(function (x) { return x[0] !== b; }).map(function (x) { return [x[0], x[1] + genreDit(id)]; }), apres: de(A.complet(id)) + ', donc ' + de(v[0] + ' ' + b + ' ' + M[id].de + '.'), preuve: { k: 'acc', id: id } });
  };
  G.kein = function () {
    var id = un(un([ADER, ADIE, ADAS])), b = 'k' + acc(id);
    return qcm({ carte: 'g_kein', consigne: 'Pas de… Choisis la bonne fin !', lignes: [['h', 'Hast du ' + acc(id) + ' ' + M[id].de + '?'], ['e', 'Nein, ich habe ___ ' + M[id].de + '.']], fr: '(' + A.complet(id) + ' : ' + M[id].fr + ')', bon: b, faux: ['keinen', 'keine', 'kein'].filter(function (x) { return x !== b; }).map(function (x) { return [x, de(x) + ' finit comme ' + de(x.slice(1)) + '. La question disait ' + de(acc(id) + ' ' + M[id].de) + '.']; }), apres: de(acc(id) + ' ' + M[id].de) + ', ' + de(b + ' ' + M[id].de) + ' : la même fin.', preuve: { k: 'kein', id: id } });
  };
  G.course = function () {
    var a = un(['apfel', 'kuchen', 'fisch', 'ball']), b = un(['birne', 'banane', 'zitrone', 'tasche']), X = M[a].de, Y = M[b].de;
    return qcm({ carte: 'g_acc', consigne: 'Au marché : quelle réponse est bien dite ?', lignes: [['h', 'Was möchtest du?'], ['e', 'Ich möchte ___.']], fr: '(' + A.complet(a) + ', ' + A.complet(b) + ')', bon: 'einen ' + X + ' und eine ' + Y, faux: [['ein ' + X + ' und eine ' + Y, 'Presque ! Mais avec {der}, il faut {einen} : ' + de(A.complet(a)) + ', ' + de('einen ' + X) + '.'], ['einen ' + X + ' und einen ' + Y, 'Presque ! Mais ' + de(A.complet(b)) + ' garde ' + de('eine ' + Y) + '.']], apres: 'Je voudrais ' + indef(M[a].fr) + ' et ' + indef(M[b].fr) + '. Seul {der} change.', preuve: { k: 'course', a: a, b: b } });
  };
  G.derden = function () {
    var id = un(un([['hund', 'fisch', 'ball', 'zug'], ['hund', 'fisch', 'ball', 'zug'], ['katze', 'maus', 'tasche'], ['pferd', 'buch', 'boot']])), a = art(id), sujet = A.alea(2) === 0, N = M[id].de, b = sujet || a !== 'der' ? a : 'den', L = sujet ? '___ ' + N + ' ist hier.' : 'Ich sehe ___ ' + N + '.';
    return qcm({ carte: 'g_den', consigne: 'Le bon article, à la bonne place !', lignes: [['', L]], fr: maj(sujet ? M[id].fr + ' est ici.' : 'je vois ' + M[id].fr + '.') + ' (' + A.complet(id) + ')', bon: sujet ? maj(b) : b, faux: ['der', 'den', 'die', 'das'].filter(function (x) { return x !== b; }).map(function (x) { return [sujet ? maj(x) : x, x === 'den' ? (sujet ? '{den}, c’est pour celui qu’on voit. Ici, le nom est le sujet : il garde son article.' : 'Seul {der} devient {den}. ' + genreDit(id)) : x === a ? 'Ici, on le voit : ce n’est pas le sujet. Alors {der} change.' : 'Ce n’est pas son article. ' + genreDit(id)]; }), apres: de(L.replace('___', sujet ? maj(b) : b)) + ' ' + (b === 'den' ? 'C’est lui qu’on voit : {der} devient {den}.' : sujet ? 'C’est le sujet : il garde ' + de(a) + '.' : de(a) + ' ne change pas.'), preuve: { k: 'derden', id: id, sujet: sujet } });
  };
  G.quivoit = function () {
    var m = un(['hund', 'fuchs', 'baer', 'frosch', 'igel']), x = un(['katze', 'maus', 'kuh', 'ente', 'pferd', 'schwein']), k = A.alea(3), D1 = M[m].de, X = M[x].de, t = [('Den ' + D1 + ' sieht ' + A.complet(x) + '.'), (maj(A.complet(x)) + ' sieht der ' + D1 + '.'), ('Der ' + D1 + ' sieht ' + A.complet(x) + '.')][k], mVoit = k > 0;
    var r1 = maj(M[m].fr) + ' voit ' + M[x].fr, r2 = maj(M[x].fr) + ' voit ' + M[m].fr, fin = mVoit ? de('der ' + D1) + ' est le sujet, où qu’il soit : ' + min(r1) + '.' : de('den ' + D1) + ' : c’est lui qu’on voit. ' + r2 + '.';
    return lis({ carte: 'g_den', consigne: 'Qui voit qui ? L’article le dit !', entendu: t, lignes: [['q', 'Que se passe-t-il ?']], fr: '(' + gloses([m, x]) + ')', bon: mVoit ? r1 : r2, faux: [[mVoit ? r2 : r1, 'La première place ne suffit pas ! Cherche ' + de('der ' + D1) + ' ou ' + de('den ' + D1) + ' : {den}, c’est celui qu’on voit.'], ['Ils se voient tous les deux', 'La phrase parle d’un seul regard. Qui a {der}, qui a {den} ?']], apres: de(t) + ' ' + fin, preuve: { k: 'quivoit', m: m, x: x } });
  };
  G.fauteacc = function () {
    var a = un(ADER), b = un(ADIE.concat(ADAS)), v = un(VOIR), ordre = A.alea(2), ids = ordre ? [b, a] : [a, b], tord = un([a, a, b]), faux = tord === a ? 'ein' : 'einen', t = v[0].split(' '), pos = [];
    ids.forEach(function (id, i) { if (i) t.push('und'); pos.push(t.length); t.push(id === tord ? faux : acc(id)); t.push(M[id].de + (i ? '.' : '')); }); var i0 = pos[ids.indexOf(tord)];
    return faute({ carte: 'g_acc', consigne: 'Un petit mot est faux. Touche-le !', tokens: t, i: i0, corrige: acc(tord), fr: '(' + A.complet(ids[0]) + ', ' + A.complet(ids[1]) + ')', apres: de(A.complet(tord)) + ', donc ' + de(v[0] + ' ' + acc(tord) + ' ' + M[tord].de) + '.', preuve: { k: 'fauteacc' },
      aide: function (i) { var k = pos.indexOf(i); return k >= 0 ? 'Celui-là est juste : ' + de(A.complet(ids[k])) + ' donne ici ' + de(acc(ids[k]) + ' ' + M[ids[k]].de) + '.' : 'Ce mot est juste. Regarde les petits mots devant les noms.'; } });
  };

  // ----- 6. l'ordre des mots et les questions -----
  var TPS = [['Heute', 'aujourd’hui'], ['Morgen', 'demain'], ['Jetzt', 'maintenant'], ['Am Montag', 'lundi'], ['Am Abend', 'le soir'], ['Im Sommer', 'en été']], VO = ['spielen', 'lernen', 'kaufen', 'trinken', 'hoeren', 'machen'];
  function tps(qui) { var v = un(VO), t = un(TPS), p = un(qui || [0, 1, 2, 3, 5]); return { v: v, t: t, p: p, s: SUJ[p][0], f: forme(v, p), c: V[v][2], fr: maj(t[1]) + ', ' + min(phraseFr(v, p)).replace(/^(tom|anna)/, maj) + '.' }; }
  function autreFin(v, p) { return un(['e', 'st', 't', 'en'].filter(function (x) { return x !== FINS[p]; })); }
  G.verbe2 = function () {
    var x = tps([0, 1, 3]), g = autreFin(x.v, x.p);
    return rang({ carte: 'g_v2', fr: x.fr, suite: [x.t[0], x.f, x.s, x.c + '.'], trop: [[V[x.v][0] + g, 'Ce wagon est en trop : ' + vaAvec(x.v, g)]], places: ['', 'Le verbe garde la deuxième place, juste après ' + de(x.t[0]) + ' : ' + de(x.f) + '.', 'Après le verbe vient la personne : ' + de(x.s) + '.', 'Il ne reste que la fin de la phrase : ' + de(x.c + '.')], apres: de(x.t[0] + ' ' + x.f + ' ' + x.s + ' ' + x.c + '.') + ' Le verbe est en deuxième.', preuve: { k: 'verbe2', v: x.v, p: x.p } });
  };
  G.juste = function () {
    var x = tps(), a = x.t[0];
    return qcm({ carte: 'g_v2', consigne: 'Une seule phrase est bien rangée. Laquelle ?', fr: x.fr, bon: a + ' ' + x.f + ' ' + x.s + ' ' + x.c + '.', faux: [[a + ' ' + x.s + ' ' + x.f + ' ' + x.c + '.', 'C’est l’ordre du français ! En allemand, le verbe vient juste après ' + de(a) + '.'], [a + ' ' + x.s + ' ' + x.c + ' ' + x.f + '.', 'Le verbe est trop loin : il lui faut la deuxième place, juste après ' + de(a) + '.']], apres: 'Le verbe garde la deuxième place : ' + de(a + ' ' + x.f + ' ' + x.s + ' ' + x.c + '.'), preuve: { k: 'juste', v: x.v, p: x.p } });
  };
  G.ouinon = function () {
    var v = un(VO), p = un([1, 4]), f = maj(forme(v, p)), g = autreFin(v, p), fr = 'Est-ce que ' + min(phraseFr(v, p)) + ' ?';
    return rang({ carte: 'g_ouinon', consigne: 'Fabrique la question ! Un wagon est en trop.', fr: fr, suite: [f, PERS[p], V[v][2] + '?'], trop: [[maj(V[v][0] + g), 'Ce wagon est en trop : ' + vaAvec(v, g)]], places: ['', 'Après le verbe vient la personne : ' + de(PERS[p]) + '.', 'Il ne reste que la fin de la question : ' + de(V[v][2] + '?')], apres: 'On répond oui ou non, alors le verbe passe en premier : ' + de(f + ' ' + PERS[p] + ' ' + V[v][2] + '?'), preuve: { k: 'ouinon', v: v, p: p } });
  };
  var MOTQ = { Wo: 'demande où l’on est', Wohin: 'demande où l’on va', Woher: 'demande d’où l’on vient', Wann: 'demande quand', Warum: 'demande pourquoi', Wer: 'demande qui', Was: 'demande quoi', 'Wie viele': 'demande combien', Wie: 'demande comment' };
  var QUEST = [['Wo', 'wohnst du?', 'In Berlin.', 'Où habites-tu ? À Berlin.', ['Wohin', 'Wann', 'Wer']], ['Woher', 'kommst du?', 'Aus Frankreich.', 'D’où viens-tu ? De France.', ['Wann', 'Warum', 'Wohin']], ['Wohin', 'fährst du?', 'Nach Berlin.', 'Où vas-tu ? À Berlin.', ['Woher', 'Wo', 'Warum']], ['Wann', 'kommt der Zug?', 'Um acht Uhr.', 'Quand arrive le train ? À huit heures.', ['Wo', 'Warum', 'Woher']], ['Warum', 'lernst du Deutsch?', 'Weil ich nach Berlin fahre.', 'Pourquoi apprends-tu l’allemand ? Parce que je vais à Berlin.', ['Wann', 'Wo', 'Wohin']],
    ['Wer', 'ist das?', 'Das ist mein Bruder.', 'Qui est-ce ? C’est mon frère.', ['Wo', 'Wann', 'Warum']], ['Was', 'trinkst du?', 'Milch.', 'Que bois-tu ? Du lait.', ['Wo', 'Wann', 'Warum']], ['Wie viele', 'Katzen hast du?', 'Zwei.', 'Combien de chats as-tu ? Deux.', ['Wer', 'Woher', 'Wann']], ['Wann', 'spielst du Fußball?', 'Am Montag.', 'Quand joues-tu au foot ? Lundi.', ['Wo', 'Warum', 'Wer']], ['Warum', 'bist du müde?', 'Weil es spät ist.', 'Pourquoi es-tu fatigué ? Parce qu’il est tard.', ['Wann', 'Wo', 'Wer']]];
  G.motq = function () {
    var q = un(QUEST);
    return qcm({ carte: 'g_q1', consigne: 'Lis la réponse, et trouve le mot de la question !', lignes: [['h', '___ ' + q[1]], ['e', q[2]]], bon: q[0], faux: q[4].map(function (x) { return [x, de(x) + ' ' + MOTQ[x] + '. Regarde la réponse : ' + de(q[2])]; }), apres: de(q[0]) + ' ' + MOTQ[q[0]] + '. ' + q[3], preuve: { k: 'motq' } });
  };

  // ----- 7. les verbes malins -----
  var VOY = { fahren: ['fahr', 'fährst', 'fährt', 'nach Berlin', 'va vas va allons à Berlin', 'fahrst', 'fähren', 'a devient ä'], schlafen: ['schlaf', 'schläfst', 'schläft', 'gut', 'dors dors dort dormons bien', 'schlafst', 'schläfen', 'a devient ä'], lesen: ['les', 'liest', 'liest', 'ein Buch', 'lis lis lit lisons un livre', 'lest', 'liesen', 'e devient ie'],
    essen: ['ess', 'isst', 'isst', 'einen Apfel', 'mange manges mange mangeons une pomme', 'esst', 'issen', 'e devient i'], sehen: ['seh', 'siehst', 'sieht', 'den Zug', 'vois vois voit voyons le train', 'sehst', 'siehen', 'e devient ie'], sprechen: ['sprech', 'sprichst', 'spricht', 'Deutsch', 'parle parles parle parlons allemand', 'sprechst', 'sprichen', 'e devient i'] }, VOYS = Object.keys(VOY);
  function voyForme(v, p) { return p === 1 ? VOY[v][1] : p === 2 ? VOY[v][2] : v; }
  function voyFr(v, p) { var t = VOY[v][4].split(' '); return ['Je', 'Tu', 'Tom', 'Nous'][p] + ' ' + t[p] + ' ' + t.slice(4).join(' ') + '.'; }
  function regulier(v, p) { return VOY[v][0] + (p === 1 ? (/ss?$/.test(VOY[v][0]) ? 't' : 'st') : 't'); }
  G.voyelle = function () {
    var v = un(VOYS), p = un([1, 2, 2, 3]), S = SUJ[p][0], b = voyForme(v, p), x = VOY[v], f;
    if (p === 3) f = [[x[6], 'Avec {wir}, la voyelle ne change pas : c’est comme dans le dictionnaire, ' + de(v) + '.'], [x[2], de(x[2]) + ' va avec {er}. Ici, c’est {wir}.']];
    else f = [[regulier(v, p), 'Presque ! Mais avec {du} et {er}, la voyelle change : ' + x[7] + '.'], [v, de(v) + ' va avec {wir}. Ici, c’est ' + de(S) + '.']];
    return qcm({ carte: 'g_voy', consigne: 'La voyelle change, ou pas ?', lignes: [['', maj(S) + ' ___ ' + x[3] + '.']], fr: voyFr(v, p) + ' (' + v + ')', bon: b, faux: f, apres: de(maj(S) + ' ' + b + ' ' + x[3] + '.') + ' ' + (p === 3 ? 'Avec {wir}, rien ne change.' : 'Avec {du} et {er}, ' + x[7] + '.'), preuve: { k: 'voyelle', v: v, p: p } });
  };
  var DICO = [['Du liest ein Buch.', 'lesen', ['liesen', 'lernen'], 'lire'], ['Er fährt nach Berlin.', 'fahren', ['fähren', 'fragen'], 'aller, en voiture ou en train'], ['Sie spricht Deutsch.', 'sprechen', ['sprichen', 'spielen'], 'parler'], ['Er schläft gut.', 'schlafen', ['schläfen', 'schlagen'], 'dormir'], ['Du isst einen Apfel.', 'essen', ['issen', 'sein'], 'manger'],
    ['Er sieht am Abend fern.', 'fernsehen', ['sehen', 'fahren'], 'regarder la télévision'], ['Ich stehe um sieben Uhr auf.', 'aufstehen', ['stehen', 'auffahren'], 'se lever'], ['Wir kaufen heute ein.', 'einkaufen', ['kaufen', 'laufen'], 'faire les courses'], ['Kommst du mit?', 'mitkommen', ['kommen', 'mitkommst'], 'venir avec quelqu’un'], ['Tom ruft Oma an.', 'anrufen', ['rufen', 'anruft'], 'téléphoner à quelqu’un']];
  G.dico = function () {
    var d = un(DICO), coupe = /^(fern|auf|ein|mit|an)/.test(d[1]);
    return qcm({ carte: coupe ? 'g_sep' : 'g_voy', consigne: 'Quel verbe cherches-tu dans le dictionnaire ?', lignes: [['', d[0]]], bon: d[1], faux: d[2].map(function (x) { return [x, coupe ? 'Regarde le tout dernier mot de la phrase : il fait partie du verbe !' : /^(liesen|fähren|sprichen|schläfen|issen)$/.test(x) ? de(x) + ' n’est pas dans le dictionnaire : là, la voyelle n’a pas encore changé.' : 'Ce n’est pas le même verbe. Cherche ' + de('wir ' + d[1]) + '.']; }), apres: 'C’est ' + de(d[1]) + ', ' + d[3] + '. ' + (coupe ? 'Son premier morceau est parti au bout.' : 'La voyelle a changé.'), preuve: { k: 'dico' } });
  };
  // sujet, verbe conjugué, milieu, morceau, infinitif, français
  var SEP = [['Ich', 'stehe', 'um sieben Uhr', 'auf', 'aufstehen', 'Je me lève à sept heures.'], ['Wir', 'kaufen', 'am Samstag', 'ein', 'einkaufen', 'Nous faisons les courses samedi.'], ['Tom', 'sieht', 'am Abend', 'fern', 'fernsehen', 'Tom regarde la télévision le soir.'], ['Anna', 'ruft', 'heute', 'an', 'anrufen', 'Anna téléphone aujourd’hui.'], ['Ich', 'räume', 'am Montag', 'auf', 'aufräumen', 'Je range lundi.'], ['Tom', 'kommt', 'morgen', 'mit', 'mitkommen', 'Tom vient avec nous demain.'], ['Du', 'stehst', 'um acht Uhr', 'auf', 'aufstehen', 'Tu te lèves à huit heures.']];
  G.coupe = function () {
    var s = un(SEP);
    return rang({ carte: 'g_sep', fr: s[5] + ' (' + s[4] + ')', suite: [s[0], s[1], s[2], s[3] + '.'], trop: [[s[3] + s[1], 'Ce verbe se coupe en deux : ' + de(s[1]) + ' reste en deuxième place, ' + de(s[3]) + ' part au bout.']], places: ['', 'Le verbe est en deuxième place : ' + de(s[1]) + '.', 'Avant le petit morceau du verbe, il faut dire quand : ' + de(s[2]) + '.', 'Le petit morceau du verbe ferme la phrase : ' + de(s[3] + '.')], apres: de(s.slice(0, 4).join(' ') + '.') + ' Le verbe ' + de(s[4]) + ' est coupé en deux.', preuve: { k: 'coupe' } });
  };
  G.bout = function () {
    var s = un(SEP), m = ['auf', 'ein', 'fern', 'an', 'mit'].filter(function (x) { return x !== s[3] && !(s[4] === 'aufräumen' && x === 'ein') && !(s[1] === 'kommt' && x === 'an') && !(s[1] === 'ruft' && x === 'auf'); }), quoi = { auf: 'aufstehen', ein: 'einkaufen', fern: 'fernsehen', an: 'anrufen', mit: 'mitkommen' };
    return qcm({ carte: 'g_sep', consigne: 'Quel morceau de verbe s’est envolé ?', lignes: [['', s[0] + ' ' + s[1] + ' ' + s[2] + ' ___.']], fr: s[5], bon: s[3], faux: m.map(function (x) { return [x, de(x) + ' irait avec un autre verbe, comme ' + de(quoi[x]) + '. Relis la phrase en français.']; }), apres: 'Le verbe est ' + de(s[4]) + ' : ' + de(s.slice(0, 4).join(' ') + '.'), preuve: { k: 'bout' } });
  };
  G.fautevoy = function () {
    var v = melange(VOYS).slice(0, 2), i = A.alea(2), t = [], pos = [], p = [2, 3], f = v.map(function (x, k) { return k === i ? (p[k] === 2 ? regulier(x, 2) : VOY[x][6]) : voyForme(x, p[k]); });
    [0, 1].forEach(function (k) { if (k) t.push('und'); t.push(k ? 'wir' : 'Tom'); pos.push(t.length); t.push(f[k]); (VOY[v[k]][3] + (k ? '.' : '')).split(' ').forEach(function (w) { t.push(w); }); }); var bon = voyForme(v[i], p[i]), S = ['er', 'wir'];
    return faute({ carte: 'g_voy', consigne: 'Un verbe a une mauvaise voyelle. Touche-le !', tokens: t, i: pos[i], corrige: bon, apres: 'On dit ' + de(S[i] + ' ' + bon) + '. ' + (i ? 'Avec {wir}, la voyelle ne change pas.' : 'Avec {er}, ' + VOY[v[i]][7] + '.'), preuve: { k: 'fautevoy' }, aide: function (x) { var k = pos.indexOf(x); return k >= 0 ? 'Celui-là est juste : ' + de(S[k] + ' ' + f[k]) + '.' : 'Ce n’est pas un verbe. Cherche les deux mots qui disent ce qu’on fait.'; } });
  };

  // ----- 8. pouvoir, devoir, vouloir, parce que -----
  var MOD = { koennen: ['kann', 'kannst', 'kann', 'können', 'peux peux peut pouvons', 'könnt'], muessen: ['muss', 'musst', 'muss', 'müssen', 'dois dois doit devons', 'müsst'], wollen: ['will', 'willst', 'will', 'wollen', 'veux veux veut voulons', 'wollt'] }, MODS = Object.keys(MOD);
  var FAIRE = [['Deutsch', 'lernen', 'apprendre l’allemand'], ['Fußball', 'spielen', 'jouer au foot'], ['Milch', 'kaufen', 'acheter du lait'], ['nach Berlin', 'fahren', 'aller à Berlin'], ['Musik', 'hören', 'écouter de la musique'], ['ein Buch', 'lesen', 'lire un livre']];
  function modFr(m, p) { return ['Je', 'Tu', 'Tom', 'Nous'][p] + ' ' + MOD[m][4].split(' ')[p]; }
  G.modal = function () {
    var m = un(MODS), p = A.alea(4), a = un(FAIRE), S = SUJ[p][0], b = MOD[m][p], n = melange(MODS.filter(function (x) { return x !== m; }))[0], q = p === 1 ? 3 : 1, SENS = { koennen: '« pouvoir »', muessen: '« devoir »', wollen: '« vouloir »' };
    return qcm({ carte: 'g_mod', consigne: 'Pouvoir, devoir ou vouloir ?', lignes: [['', maj(S) + ' ___ ' + a[0] + ' ' + a[1] + '.']], fr: modFr(m, p) + ' ' + a[2] + '.', bon: b, faux: [[MOD[n][p], de(MOD[n][p]) + ', c’est ' + SENS[n] + '. Relis la phrase en français.'], [MOD[m][q], 'C’est le bon verbe, mais ' + de(MOD[m][q]) + ' va avec ' + de(PERS[q]) + '.']], apres: de(maj(S) + ' ' + b + ' ' + a[0] + ' ' + a[1] + '.') + ' Ici, le verbe est ' + SENS[m] + '.', preuve: { k: 'modal', m: m, p: p } });
  };
  G.aubout = function () {
    var m = un(MODS), p = A.alea(4), a = un(FAIRE), S = SUJ[p][0], b = MOD[m][p], t = p === 2 ? null : un([null].concat(TPS.slice(0, 4))), mauvais = { lernen: 'lerne.', spielen: 'spielt.', kaufen: 'kaufe.', fahren: 'fährt.', 'hören': 'hört.', lesen: 'liest.' }[a[1]], fr = modFr(m, p) + ' ' + a[2] + '.'; if (t) fr = maj(t[1]) + ', ' + (p === 2 ? fr : min(fr));
    var s = t ? [t[0], b, S, a[0], a[1] + '.'] : [maj(S), b, a[0], a[1] + '.'], pl = t ? ['', 'Le verbe conjugué est en deuxième place : ' + de(b) + '.', 'Après le verbe vient la personne : ' + de(S) + '.', 'L’autre verbe attend tout au bout. Avant lui : ' + de(a[0]) + '.', 'L’autre verbe ferme la phrase : ' + de(a[1] + '.')] : ['', 'Le verbe conjugué est en deuxième place : ' + de(b) + '.', 'L’autre verbe attend tout au bout. Avant lui : ' + de(a[0]) + '.', 'L’autre verbe ferme la phrase : ' + de(a[1] + '.')];
    return rang({ carte: 'g_mod2', fr: fr, suite: s, trop: [[mauvais, 'Au bout de la phrase, le verbe ne se conjugue pas : cherche ' + de(a[1] + '.')]], places: pl, apres: de(s.join(' ')) + ' L’autre verbe attend au bout.', preuve: { k: 'aubout', m: m, p: p, t: !!t } });
  };
  var WEIL = [['Anna bleibt im Bett, weil ___.', 'sie', 'müde', 'ist', 'Anna reste au lit parce qu’elle est fatiguée.'], ['Tom isst einen Apfel, weil ___.', 'er', 'Hunger', 'hat', 'Tom mange une pomme parce qu’il a faim.'], ['Ich kann nicht kommen, weil ___.', 'ich', 'lernen', 'muss', 'Je ne peux pas venir parce que je dois apprendre.'], ['Wir bleiben zu Hause, weil ___.', 'das Wetter', 'schlecht', 'ist', 'Nous restons à la maison parce que le temps est mauvais.'], ['Anna lernt Deutsch, weil ___.', 'sie', 'nach Berlin', 'fährt', 'Anna apprend l’allemand parce qu’elle va à Berlin.']];
  G.weil = function () {
    var w = un(WEIL), b = w[1] + ' ' + w[2] + ' ' + w[3];
    return qcm({ carte: 'g_weil', consigne: 'Où va le verbe après « parce que » ?', lignes: [['', w[0]]], fr: w[4], bon: b, faux: [[w[1] + ' ' + w[3] + ' ' + w[2], 'C’est l’ordre d’une phrase simple. Après {weil}, le verbe part tout au bout.'], [w[3] + ' ' + w[1] + ' ' + w[2], 'C’est l’ordre d’une question. Après {weil}, le verbe part tout au bout.']], apres: de(w[0].replace('___', b)) + ' Le verbe est au bout.', preuve: { k: 'weil' } });
  };
  var REPLI = [
    [['h', 'Kannst du heute kommen?'], ['e', '___'], 'Nein, ich muss lernen.', [['Nein, ich kann kommen.', '« Non, je peux venir » : cela se contredit !'], ['Nein, du musst lernen.', '{du musst}, c’est « tu dois ». Pour parler de toi, dis {ich muss}.']], 'Tu peux venir aujourd’hui ? Non, je dois apprendre.'],
    [['h', 'Warum bist du müde?'], ['e', '___'], 'Weil ich nicht schlafen kann.', [['Weil ich gut schlafen kann.', '« Parce que je peux bien dormir » : alors, on n’est pas fatigué !'], ['Weil ich kann nicht schlafen.', 'Les mots sont bons, mais après {weil}, le verbe {kann} part tout au bout.']], 'Pourquoi es-tu fatigué ? Parce que je n’arrive pas à dormir.'],
    [['h', 'Willst du Fußball spielen?'], ['e', '___'], 'Ja, aber ich kann nicht. Ich muss lernen.', [['Ja, aber ich will nicht. Ich muss lernen.', '« Oui, mais je ne veux pas » : cela se contredit ! Regarde bien {ich will}.'], ['Nein, aber ich kann nicht. Ich will lernen.', '« Non, mais je ne peux pas » : cela ne va pas ensemble.']], 'Tu veux jouer au foot ? Oui, mais je ne peux pas. Je dois apprendre.'],
    [['h', 'Es regnet. Was willst du machen?'], ['e', '___'], 'Ich will zu Hause ein Buch lesen.', [['Ich will zu Hause lesen ein Buch.', 'L’autre verbe attend tout au bout : {lesen} doit finir la phrase.'], ['Ich wollen zu Hause ein Buch lesen.', '{wollen} va avec {wir}. Avec {ich}, on dit {ich will}.']], 'Il pleut. Que veux-tu faire ? Je veux lire un livre à la maison.']];
  G.repli = function () { var r = un(REPLI); return qcm({ carte: 'g_mod2', consigne: 'Quelle réponse est juste et bien dite ?', lignes: [r[0], r[1]], bon: r[2], faux: r[3], apres: r[4] + ' ' + de(r[2]), preuve: { k: 'repli' } }); };

  // ----- 9. les enquêtes -----
  var TEXTES = [
    ['Anna hat keinen Hund, aber sie hat zwei Katzen. Ihr Bruder hat einen Hund.', 'Qui a un chien ?', 'Le frère d’Anna', [['Anna', '{Anna hat keinen Hund} : elle n’a pas de chien.'], ['Personne', 'Écoute la dernière phrase : {Ihr Bruder hat einen Hund.}']], '{Ihr Bruder}, c’est son frère, à elle.'],
    ['Tom steht um halb sieben auf. Anna steht dreißig Minuten später auf.', 'À quelle heure se lève Anna ?', '7 h', [['7 h 30', '{halb sieben}, ce n’est pas 7 h 30 ! Tom se lève à 6 h 30.'], ['6 h 30', 'Ça, c’est l’heure de Tom. Anna se lève trente minutes plus tard : {später}.']], '{halb sieben} : 6 h 30. Trente minutes plus tard, il est 7 h.'],
    ['Heute ist Mittwoch. Morgen fahren wir nach Berlin.', 'Quel jour vont-ils à Berlin ?', 'Jeudi', [['Mercredi', '{Mittwoch}, c’est aujourd’hui. Ils partent {morgen} : demain.'], ['Mardi', 'Aujourd’hui, c’est {Mittwoch}, mercredi. Quel jour vient après ?']], 'Aujourd’hui mercredi, demain jeudi : {Donnerstag}.', '(Mittwoch : mercredi)'],
    ['Ein Apfel kostet einen Euro. Eine Birne kostet zwei Euro. Ich möchte drei Äpfel und eine Birne.', 'Combien faut-il payer ?', '5 €', [['3 €', 'Ça, ce sont les trois pommes. Il faut ajouter {eine Birne}.'], ['7 €', 'Tu as échangé les prix ! C’est {eine Birne} qui coûte deux euros.']], 'Trois pommes à 1 €, une poire à 2 € : 3 + 2 = 5 €.', '(der Apfel : la pomme, die Birne : la poire)'],
    ['Es regnet, und Tom hat keinen Regenschirm. Er bleibt zu Hause.', 'Pourquoi Tom reste-t-il à la maison ?', 'Parce qu’il pleut', [['Parce qu’il est fatigué', 'Le texte ne dit pas {müde}. Écoute le début : {Es regnet}.'], ['Parce qu’il a un parapluie', '{keinen Regenschirm} : justement, il n’en a pas !']], '{Es regnet} : il pleut, et Tom n’a pas de parapluie.', '(der Regenschirm : le parapluie)'],
    ['Zuerst lerne ich Deutsch, dann spiele ich Fußball, und am Abend lese ich ein Buch.', 'Que fait-il juste après l’allemand ?', 'Il joue au foot', [['Il lit un livre', 'Ça, c’est le soir : {am Abend}. Qu’y a-t-il après {dann} ?'], ['Il regarde la télévision', 'Le texte ne parle pas de {fernsehen}. Écoute après {dann}.']], '{Zuerst}, d’abord l’allemand ; {dann}, ensuite le foot.'],
    ['Tom ist elf Jahre alt. Seine Schwester ist zwei Jahre jünger als Tom.', 'Quel âge a sa sœur ?', 'Neuf ans', [['Treize ans', '{jünger}, c’est plus jeune, pas plus âgé !'], ['Onze ans', 'Ça, c’est l’âge de Tom. Sa sœur est {jünger} : plus jeune.']], '11 − 2 = 9 : {neun Jahre alt}.'],
    ['Die Katze ist größer als der Igel, aber der Hund ist größer als die Katze.', 'Qui est le plus petit ?', 'Le hérisson', [['Le chat', 'Le chat est plus grand que le hérisson : {größer als der Igel}.'], ['Le chien', 'Le chien est le plus grand des trois !']], 'Le chien, puis le chat, puis le hérisson : {der Igel}.', '(der Igel : le hérisson)'],
    ['Anna kann heute nicht kommen, weil sie lernen muss.', 'Que fait Anna aujourd’hui ?', 'Elle apprend ses leçons', [['Elle vient jouer', '{nicht kommen} : elle ne vient pas.'], ['Elle se repose', '{sie lernen muss} : elle doit travailler !']], '{weil sie lernen muss} : parce qu’elle doit apprendre.'],
    ['Den Kuchen isst der Bär, und den Fisch isst der Fuchs.', 'Qui mange le poisson ?', 'Le renard', [['L’ours', '{Den Kuchen isst der Bär} : l’ours mange le gâteau.'], ['Le poisson mange le renard', '{den Fisch}, avec {den} : c’est lui qu’on mange !']], '{der Fuchs} est le sujet, {den Fisch} est mangé.', '(' + gloses(['baer', 'fuchs', 'kuchen']) + ')'],
    ['Der Zug kommt heute nicht um neun, sondern um Viertel nach neun.', 'À quelle heure arrive le train ?', '9 h 15', [['9 h', '{nicht um neun} : pas à neuf heures !'], ['8 h 45', '{Viertel nach} : un quart d’heure après, pas avant.']], '{Viertel nach neun} : 9 h 15.'],
    ['Der Ball ist nicht in der Tasche und nicht im Haus. Er ist unter dem Baum.', 'Où est le ballon ?', 'Sous l’arbre', [['Dans le sac', '{nicht in der Tasche} : pas dans le sac !'], ['Dans la maison', '{nicht im Haus} : pas dans la maison !']], '{unter dem Baum} : sous l’arbre.']];
  G.enquete = function () { var t = un(TEXTES); return lis({ carte: 'g_enq1', consigne: 'Écoute l’histoire, et mène l’enquête !', entendu: t[0], lignes: [['q', t[1]]], fr: t[5] || '', bon: t[2], faux: t[3], apres: t[4], preuve: { k: 'enquete' } }); };
  var DIAL = [
    [[['h', 'Kommst du heute mit?'], ['e', '___'], ['h', 'Schade! Dann vielleicht morgen.']], 'Nein, ich muss lernen.', [['Ja, gern!', 'Après un oui, on ne dirait pas {Schade!}, « dommage ! ».'], ['Ja, um drei Uhr.', 'Après un oui, on ne dirait pas {Schade!}, « dommage ! ».']], 'Tu viens avec nous ? Non, je dois apprendre. Dommage ! Alors peut-être demain.'],
    [[['e', '___'], ['h', 'Um halb neun.'], ['e', 'Danke! Dann habe ich noch Zeit.']], 'Wann kommt der Zug?', [['Wo ist der Zug?', '{Um halb neun} dit une heure, pas un endroit.'], ['Wer kommt mit?', '{Um halb neun} dit une heure, pas une personne.']], 'Quand arrive le train ? À 8 h 30. Merci ! Alors j’ai encore le temps.'],
    [[['h', 'Was möchtest du trinken?'], ['e', '___'], ['h', 'Milch habe ich nicht, aber hier ist Apfelsaft.']], 'Ich möchte Milch, bitte.', [['Ich möchte Apfelsaft, bitte.', 'Alors pourquoi parlerait-on du lait ? Relis la fin : {Milch habe ich nicht}.'], ['Ich habe keinen Hunger.', '{keinen Hunger}, c’est « pas faim ». Ici, on parle de boire.']], 'Je voudrais du lait. Je n’ai pas de lait, mais voici du jus de pomme.'],
    [[['h', 'Hast du Geschwister?'], ['e', '___'], ['h', 'Wie heißt sie?']], 'Ja, eine Schwester.', [['Ja, einen Bruder.', 'Pour un frère, on demanderait {Wie heißt er?}'], ['Nein.', 'Alors, on ne demanderait pas {Wie heißt sie?}, « comment s’appelle-t-elle ? »']], 'Tu as des frères et sœurs ? Oui, une sœur. Comment s’appelle-t-elle ?'],
    [[['h', 'Ist das deine Katze?'], ['e', '___'], ['h', 'Und wo ist dein Hund?']], 'Nein, ich habe einen Hund.', [['Nein, ich habe keinen Hund.', 'Alors on ne demanderait pas {wo ist dein Hund?}, « où est ton chien ? »'], ['Nein, ich habe keine Tiere.', '{keine Tiere}, c’est « pas d’animaux ». Et pourtant, on parle de ton chien !']], 'C’est ton chat ? Non, j’ai un chien. Et où est ton chien ?'],
    [[['h', 'Der Zug kommt um fünf. Wie spät ist es?'], ['e', '___'], ['h', 'Oh nein, zu spät!']], 'Es ist zehn nach fünf.', [['Es ist zehn vor fünf.', 'À 4 h 50, il reste dix minutes : ce n’est pas {zu spät}, « trop tard ».'], ['Es ist halb fünf.', '{halb fünf}, c’est 4 h 30 : le train n’est pas encore là.']], 'Le train arrive à 5 h. Quelle heure est-il ? 5 h 10. Oh non, trop tard !']];
  G.dialogue = function () { var d = un(DIAL); return qcm({ carte: 'g_enq3', consigne: 'Quelle réplique manque ? Lis bien celle d’après !', lignes: d[0], bon: d[1], faux: d[2], apres: d[3], preuve: { k: 'dialogue' } }); };

  // ═════════ les neuf grandes gares ═════════
  A.GARES[9] = [
    { id: 'lisiere', nom: 'La lisière', sujet: 'Articles : ein, der, er', de: 'Der, ein, er', fixe: [['g_ein', 'g_er'], ['g_adj']], jeux: [[G.ein, G.die, G.er, G.tri, G.er], [G.qui, G.fauteein, G.er, G.qui, G.qui]] },
    { id: 'foret', nom: 'La grande forêt', sujet: 'Un, plusieurs', de: 'Eine Maus, zwei Mäuse', fixe: [['g_pl1', 'g_pl2'], ['g_pl3']], jeux: [[G.points, G.diepl, G.entendpl, G.points, G.diepl], [G.pluriel, G.istsind, G.somme, G.istsind, G.pluriel]] },
    { id: 'village', nom: 'Le village', sujet: 'Je joue, tu joues', de: 'Ich spiele, du spielst', fixe: [['g_verbe', 'g_vmots'], ['g_sein']], jeux: [[G.fin, G.pronom, G.fin, G.pronom, G.miroir], [G.etre, G.etre, G.miroir, G.fauteverbe, G.fauteverbe]] },
    { id: 'horloge', nom: 'La grand-place', sujet: 'Quelle heure est-il ?', de: 'Wie spät ist es?', fixe: [['g_h1', 'g_h2'], ['g_h3']], jeux: [[horloges(minutes([0, 15, 45])), lireHeure(minutes([15, 45])), horloges(minutes([30])), lireHeure(minutes([30])), horloges(minutes([10, 20, 40, 50]))], [G.attente, lireHeure(minutes([10, 20, 40, 50])), G.attente, horloges(minutes([30])), G.attente]] },
    { id: 'marche', nom: 'Le marché', sujet: 'J’ai un chien : einen !', de: 'Ich habe einen Hund', fixe: [['g_acc', 'g_kein'], ['g_den']], jeux: [[G.acc, G.kein, G.acc, G.course, G.kein], [G.derden, G.fauteacc, G.derden, G.quivoit, G.quivoit]] },
    { id: 'alpage', nom: 'L’alpage', sujet: 'La place du verbe', de: 'Heute spiele ich', fixe: [['g_v2', 'g_temps'], ['g_ouinon', 'g_q1']], jeux: [[G.verbe2, G.juste, G.verbe2, G.juste, G.verbe2], [G.ouinon, G.motq, G.ouinon, G.motq, G.motq]] },
    { id: 'sommet', nom: 'La montagne', sujet: 'Des verbes malins', de: 'Ich stehe auf', fixe: [['g_voy', 'g_voy2'], ['g_sep', 'g_sep2']], jeux: [[G.voyelle, G.voyelle, G.fautevoy, G.voyelle, G.fautevoy], [G.bout, G.coupe, G.dico, G.coupe, G.dico]] },
    { id: 'viaduc', nom: 'Le grand pont', sujet: 'Je peux, je dois, je veux', de: 'Ich kann, ich muss, ich will', fixe: [['g_mod', 'g_mod2'], ['g_weil']], jeux: [[G.modal, G.aubout, G.modal, G.aubout, G.aubout], [G.weil, G.aubout, G.repli, G.weil, G.repli]] },
    { id: 'lac', nom: 'Le lac', sujet: 'Les grandes enquêtes', de: 'Hör gut zu!', fixe: [['g_enq1', 'g_enq2'], ['g_enq3']], jeux: [[G.enquete, G.enquete, G.enquete, G.enquete, G.enquete], [G.dialogue, G.enquete, G.dialogue, G.enquete, G.dialogue]] }];
  A.QUESTIONS[9] = [5, 5];

  // ═════════ branchements sur donnees.js ═════════
  // Le niveau de chaque gare, série après série (3, 4, 7, 9) : une seule échelle, pour que Joueurs.avance() garde un repère qui ne dépend pas de la série ouverte.
  A.SERIES = [3, 4, 7, 9];
  A.NIVEAUX = { 3: [3, 3.1, 3.2, 3.3, 3.4, 3.5, 3.6, 3.7, 3.8], 4: [4, 4.2, 4.4, 4.7, 5, 5.2, 5.4, 5.6, 5.8], 7: [6.4, 6.6, 6.8, 7, 7.2, 7.5, 7.8, 8.2, 8.5], 9: [8.8, 9.1, 9.5, 9.9, 10.3, 10.7, 11.1, 11.5, 12] };
  A.ECHELLE = A.SERIES.reduce(function (l, s) { return l.concat(A.NIVEAUX[s]); }, []);
  // le marché de 7 ans ouvert en avance : on y compte jusqu'à cinq, alors les nombres passent d'abord
  A.appoint = function (age, i, vus) { var L = A.lots(age, i); return age === 7 && A.GARES[7][i].id === 'marche' && vus.indexOf('n1') < 0 ? [['r_nb5'].concat(L[0])].concat(L.slice(1)) : L; };
  function signe(q) { return JSON.stringify([q.type, q.lignes, q.fr, q.modele, q.tokens, q.horloge, q.bulle && q.bulle.de, q.objets]); }
  function neuve(f, c, deja) { var q, k = 0; do { q = f(c); } while (deja[signe(q)] && k++ < 40); deja[signe(q)] = 1; q.age = 9; q.encore = function () { return neuve(f, c, deja); }; return q; }
  var fabrique0 = A.fabrique, aide0 = A.aide;
  A.fabrique = function (gare, partie, n, c) { if (A.GARES[9].indexOf(gare) < 0) return fabrique0(gare, partie, n, c); var deja = c.deja || (c.deja = {}); return gare.jeux[partie].slice(0, n).map(function (f) { return neuve(f, c, deja); }); };
  A.aide = function (q, x, etape) { return q.conseil ? q.conseil(x, etape) : q.pq ? q.pq[x] : aide0(q, x, etape); };
  A.GRANDS = { fabriques: G, dire: dire, hfr: hfr, TEXTES: TEXTES, DIAL: DIAL, REPLI: REPLI, QUEST: QUEST, WEIL: WEIL, SEP: SEP, DICO: DICO, VOY: VOY, V: V, PL: PL };
  if (typeof module !== 'undefined' && module.exports) module.exports = A;
})(typeof window !== 'undefined' ? window : globalThis);
