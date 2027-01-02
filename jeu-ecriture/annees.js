// Mon cahier d'écriture : une marche par année d'école (ticket K52). ★ la maternelle, puis 1 à 5 du CP au CM2.
// Ici, les pages ajoutées pour que chaque année ait les siennes, et la liste des pages de chaque marche.
// Une page se note « série:nom », et la sauvegarde la garde sous ces deux noms : on ajoute, on ne renomme jamais. Contrôlé par verifier.js.
(function () {
  'use strict';
  var M = window.Modeles, A = M.POSER, q = A.q, trou = A.trou, accorde = A.accorde, dicte = A.savant, ICI = A.ICI;
  var REFLECHIR = ['question'], DICTEE = ['dictee'];
  function pluriel(un, det, txt, aide, oui, pieges) { return q(txt, det + ' ' + un + ', des ' + ICI, aide, oui, pieges, det + ' ' + un + ', des… Écris la suite.'); }
  var PLUS = 'Il y en a plusieurs : il manque la lettre du pluriel.', ZED = 'Avec un seul s entre deux voyelles, on lirait « z ».', ESSE = 'Avec deux s, on lirait « s ». Ici, on entend « z ».', EMME = 'Devant m, b et p, on écrit m.';

  M.ETAPES['9'] = M.ETAPES['9'].concat([
    /* ---------- CP ---------- */
    { id: 'dictee1', titre: 'Ma première dictée', sous: 'Écoute, puis écris', vue: 'do', phases: DICTEE, fiches: M.serie('cur', ['il', 'moto', 'tomate', 'lavabo', 'pirate', 'tulipe']) },

    /* ---------- CE1 ---------- */
    { id: 'jambe', titre: 'm ou n ?', sous: 'Devant m, b et p', vue: 'mb', phases: DICTEE, fiches: [
      dicte('jambe', 'On en a deux pour marcher.', EMME, { janbe: 'Devant b, on écrit m.' }),
      dicte('lampe', 'Elle éclaire la chambre.', EMME, { lanpe: 'Devant p, on écrit m.' }),
      dicte('pompier', 'Il éteint les incendies.', EMME, { ponpier: 'Devant p, on écrit m.' }),
      dicte('chambre', 'On y dort.', EMME, { chanbre: 'Devant b, on écrit m.' }),
      dicte('manteau', 'On le met quand il fait froid.', 'Devant un t, on garde le n.', { mamteau: 'Le m, c’est devant m, b et p. Ici, il y a un t.' }),
      dicte('tempête', 'Beaucoup de vent et de pluie.', EMME, { 'tenpête': 'Devant p, on écrit m.' })] },
    { id: 'poisson', titre: 'Un s ou deux s ?', sous: 'Entre deux voyelles', vue: 'ss', phases: DICTEE, fiches: [
      dicte('tasse', 'On y boit du lait chaud.', 'Entre deux voyelles, il faut deux s pour garder le son « s ».', { tase: ZED }),
      dicte('rose', 'Une fleur qui sent bon.', 'Entre deux voyelles, un seul s se lit « z ».', { rosse: ESSE }),
      dicte('poisson', 'Il nage dans la rivière.', 'Entre deux voyelles, il faut deux s pour garder le son « s ».', { poison: 'Avec un seul s, c’est le poison : il rend malade !' }),
      dicte('maison', 'On y habite.', 'Entre deux voyelles, un seul s se lit « z ».', { maisson: ESSE }),
      dicte('dessert', 'On le mange à la fin du repas.', 'Entre deux voyelles, il faut deux s pour garder le son « s ».', { desert: ZED }),
      dicte('cuisine', 'On y prépare le repas.', 'Entre deux voyelles, un seul s se lit « z ».', { cuissine: ESSE })] },
    { id: 'petitsmots', titre: 'Les petits mots', sous: 'et ou est ? on ou ont ?', vue: 'ou', phases: REFLECHIR, fiches: [
      trou('et', 'Un chat ' + ICI + ' un chien.', 'Essaie de dire « et puis » à la place.', 'Un chat et puis un chien : e, t.', { est: '« Est », c’est le verbe être. Ici, on ajoute un chien.' }),
      trou('est', 'La soupe ' + ICI + ' chaude.', 'Essaie de dire « était » à la place.', 'La soupe était chaude : c’est le verbe être, est.', { et: '« Et » veut dire « et puis ». Ici, on peut dire « était ».' }),
      trou('on', 'Demain, ' + ICI + ' ira au parc.', 'Essaie de dire « il » à la place.', 'Demain, il ira au parc : on, sans t.', { ont: '« Ont », c’est le verbe avoir. Ici, on peut dire « il ».' }),
      trou('ont', 'Ils ' + ICI + ' un ballon.', 'Essaie de dire « avaient » à la place.', 'Ils avaient un ballon : c’est le verbe avoir, ont.', { on: '« On », c’est quelqu’un. Ici, on peut dire « avaient ».' }),
      trou('son', 'Il range ' + ICI + ' cahier.', 'Essaie de dire « mon » à la place.', 'Mon cahier, son cahier : s, o, n.', { sont: '« Sont », c’est le verbe être. Ici, c’est le sien.' }),
      trou('sont', 'Les fleurs ' + ICI + ' rouges.', 'Essaie de dire « étaient » à la place.', 'Les fleurs étaient rouges : c’est le verbe être, sont.', { son: '« Son », c’est le sien. Ici, on peut dire « étaient ».' })] },
    { id: 'undes', titre: 'Un seul, ou plusieurs ?', sous: 'La lettre du pluriel', vue: 'un', phases: REFLECHIR, fiches: [
      pluriel('chat', 'Un', 'chats', 'Quand il y en a plusieurs, on ajoute un s.', 'Un chat, des chats : on ajoute un s, et il ne s’entend pas.', { chat: PLUS }),
      pluriel('fleur', 'Une', 'fleurs', 'Quand il y en a plusieurs, on ajoute un s.', 'Une fleur, des fleurs : on ajoute un s, et il ne s’entend pas.', { fleur: PLUS }),
      pluriel('vélo', 'Un', 'vélos', 'Quand il y en a plusieurs, on ajoute un s.', 'Un vélo, des vélos : on ajoute un s.', { 'vélo': PLUS }),
      pluriel('étoile', 'Une', 'étoiles', 'Quand il y en a plusieurs, on ajoute un s.', 'Une étoile, des étoiles : on ajoute un s.', { 'étoile': PLUS }),
      pluriel('souris', 'Une', 'souris', 'Un nom qui finit déjà par un s ne change pas.', 'Une souris, des souris : il y a déjà un s à la fin.', { souriss: 'Il y a déjà un s à la fin : on n’en ajoute pas.' }),
      pluriel('oiseau', 'Un', 'oiseaux', 'Les noms en -eau prennent un x au pluriel.', 'Un oiseau, des oiseaux : les noms en -eau prennent un x.', { oiseaus: 'Pas de s ici : les noms en -eau prennent un x.', oiseau: PLUS })] },

    /* ---------- CE2 ---------- */
    { id: 'ces', titre: 'Ils se disent pareil', sous: 'ces ou ses ? mais ou mes ?', vue: 'ce', phases: REFLECHIR, fiches: [
      trou('ces', 'Regarde ' + ICI + ' étoiles, là-haut.', 'On montre : cette étoile, et celle-là aussi.', 'Cette étoile, ces étoiles : on montre, avec un c.', { ses: '« Ses », ce sont les siennes. Ici, on montre les étoiles.' }),
      trou('ses', 'Léo range ' + ICI + ' jouets.', 'Ce sont les jouets de Léo.', 'Son jouet, ses jouets : ce sont les siens, avec un s.', { ces: '« Ces », c’est pour montrer. Ici, les jouets sont à Léo.' }),
      trou('mais', 'Il pleut, ' + ICI + ' je sors.', 'Ce petit mot oppose deux idées.', 'Il pleut, mais je sors : ce mot oppose deux idées.', { mes: '« Mes », ce sont les miens. Ici, on oppose deux idées.' }),
      trou('c’est', 'Regarde, ' + ICI + ' la neige.', 'Essaie de dire « cela est » à la place.', 'Cela est la neige : c’est, avec un c.', { 's’est': '« S’est » va avec un verbe : il s’est lavé. Ici : cela est.' }),
      trou('s’est', 'Le chien ' + ICI + ' caché.', 'Pense à : je me suis caché.', 'Je me suis caché, il s’est caché : avec un s.', { 'c’est': '« C’est » veut dire « cela est ». Ici : je me suis caché.' }),
      trou('peut', 'Elle ' + ICI + ' nager.', 'Essaie de dire « pouvait » à la place.', 'Elle pouvait nager : c’est le verbe pouvoir, avec un t.', { peu: '« Peu », c’est le contraire de beaucoup. Ici : elle pouvait.', peux: '« Peux » va avec « je » ou « tu ». Ici, c’est « elle ».' })] },
    { id: 'terminaisons', titre: 'La fin du verbe', sous: 'Qui fait l’action ?', vue: 'tu', phases: REFLECHIR, fiches: [
      accorde('chantes', 'chanter, au présent', 'tu ' + ICI, 'Avec « tu », le verbe finit presque toujours par un s.', 'Tu chantes : avec tu, un s à la fin.', { chante: 'Avec « tu », il faut un s à la fin.' }),
      accorde('jouent', 'jouer, au présent', 'ils ' + ICI, 'Avec « ils », le verbe finit par -ent, et cela ne s’entend pas.', 'Ils jouent : -ent à la fin, et cela ne s’entend pas.', { joue: 'Ils sont plusieurs : -ent à la fin.', joues: 'Le s, c’est avec « tu ». Avec « ils » : -ent.' }),
      accorde('fermez', 'fermer, au présent', 'vous ' + ICI, 'Avec « vous », le verbe finit presque toujours par -ez.', 'Vous fermez : avec vous, -ez à la fin.', { fermer: 'Avec « vous », le son « é » s’écrit -ez.', 'fermé': 'Avec « vous », le son « é » s’écrit -ez.' }),
      accorde('rangeons', 'ranger, au présent', 'nous ' + ICI, 'Il faut garder le son « j » devant le o.', 'Nous rangeons : le e garde le son « j » devant le o.', { rangons: 'On lirait « ran-gon » : il faut un e après le g.' }),
      accorde('dansent', 'danser, au présent', 'Léa et Tom ' + ICI, 'Léa et Tom, c’est comme « ils ».', 'Léa et Tom dansent : ils sont deux, -ent à la fin.', { danse: 'Ils sont deux, Léa et Tom : -ent à la fin.' }),
      accorde('porte', 'porter, au présent', 'mon frère ' + ICI, 'Mon frère, c’est comme « il ».', 'Mon frère porte : il est seul, un e à la fin.', { portes: 'Le s, c’est avec « tu ». Ici, c’est comme « il ».', portent: 'Il est tout seul : pas de -ent.' })] },

    /* ---------- CM1 ---------- */
    { id: 'sujet', titre: 'Le sujet se cache', sous: 'Un autre nom se glisse devant', vue: 'qui', phases: REFLECHIR, fiches: [
      accorde('aboient', 'aboyer, au présent', 'les chiens du voisin ' + ICI, 'Qui aboie ? Les chiens. Et le y devient i.', 'Ce sont les chiens qui aboient : -ent, et le y devient i.', { aboie: 'Ce n’est pas le voisin qui aboie : ce sont les chiens.', aboyent: 'Devant un e muet, le y devient i.' }),
      accorde('brille', 'briller, au présent', 'la lune, derrière les nuages, ' + ICI, 'Qui brille ? La lune, toute seule.', 'C’est la lune qui brille : elle est seule.', { brillent: 'Ce ne sont pas les nuages qui brillent : c’est la lune.' }),
      accorde('poussent', 'pousser, au présent', 'les fleurs de mon jardin ' + ICI, 'Qui pousse ? Les fleurs.', 'Ce sont les fleurs qui poussent : -ent.', { pousse: 'Ce n’est pas le jardin qui pousse : ce sont les fleurs.' }),
      accorde('chante', 'chanter, au présent', 'la dame aux chapeaux rouges ' + ICI, 'Qui chante ? La dame, toute seule.', 'C’est la dame qui chante, pas les chapeaux : un e.', { chantent: 'Ce ne sont pas les chapeaux qui chantent : c’est la dame.' }),
      accorde('nagent', 'nager, au présent', 'les canards de la mare ' + ICI, 'Qui nage ? Les canards.', 'Ce sont les canards qui nagent : -ent.', { nage: 'Ce n’est pas la mare qui nage : ce sont les canards.' }),
      accorde('regarde', 'regarder, au présent', 'chacun de mes amis ' + ICI, '« Chacun » veut dire un seul à la fois.', 'Chacun regarde : un seul à la fois, donc un e.', { regardent: 'Le sujet est « chacun » : un seul à la fois.' })] },
    { id: 'leur', titre: 'leur, leurs, l’a, la', sous: 'Ils se disent pareil', vue: 'le', phases: REFLECHIR, fiches: [
      trou('leurs', 'Ils rangent ' + ICI + ' jouets.', 'Plusieurs jouets : il faut la lettre du pluriel.', 'Leurs jouets : plusieurs jouets, donc un s.', { leur: 'Il y a plusieurs jouets : il manque le s.' }),
      trou('leur', 'Je ' + ICI + ' parle tout bas.', 'On peut dire « lui » : devant un verbe, ce mot ne change pas.', 'Je lui parle, je leur parle : devant un verbe, jamais de s.', { leurs: 'Devant un verbe, « leur » ne prend jamais de s.' }),
      trou('l’a', 'Ce film, il ' + ICI + ' vu hier.', 'Essaie de dire « l’avait » à la place.', 'Il l’avait vu, il l’a vu : c’est le verbe avoir.', { la: 'Ici, on peut dire « l’avait » : c’est le verbe avoir.' }),
      trou('la', 'Cette souris, le chat ' + ICI + ' regarde.', 'Il regarde la souris : ce mot la remplace.', 'Il la regarde : « la » remplace la souris.', { 'l’a': 'On ne peut pas dire « l’avait regarde ». Ce mot remplace la souris.' }),
      trou('tous', 'Il court ' + ICI + ' les jours.', 'Les jours : c’est un pluriel.', 'Tous les jours : masculin et pluriel.', { tout: '« Tout » est au singulier : tout le jour. Ici : les jours.' }),
      trou('ont', 'Mes cousins ' + ICI + ' ri.', 'Essaie de dire « avaient » à la place.', 'Ils avaient ri, ils ont ri : c’est le verbe avoir.', { on: '« On », c’est quelqu’un. Ici, on peut dire « avaient ».' })] },
    { id: 'participe', titre: 'Le participe avec être', sous: 'Il s’accorde avec le sujet', vue: 'né', phases: REFLECHIR, fiches: [
      accorde('tombée', 'tomber, au passé composé', 'la neige est ' + ICI, 'La neige : c’est féminin.', 'La neige est tombée : féminin, donc un e.', { 'tombé': 'La neige : c’est féminin, il manque un e.', tomber: 'Après « est », on écrit é, et on accorde.' }),
      accorde('venus', 'venir, au passé composé', 'mes cousins sont ' + ICI, 'Mes cousins : ils sont plusieurs.', 'Mes cousins sont venus : pluriel, donc un s.', { venu: 'Ils sont plusieurs : il manque le s.' }),
      accorde('arrivées', 'arriver, au passé composé', 'les filles sont ' + ICI, 'Les filles : féminin et pluriel.', 'Les filles sont arrivées : féminin et pluriel, e et s.', { 'arrivés': 'Les filles : c’est féminin, il manque un e.', 'arrivée': 'Elles sont plusieurs : il manque le s.' }),
      accorde('née', 'naître, au passé composé', 'ma sœur est ' + ICI, 'Ma sœur : c’est féminin.', 'Ma sœur est née : féminin, donc un e.', { nez: 'Le nez est au milieu du visage ! Ici, c’est le verbe naître.' }),
      accorde('restés', 'rester, au passé composé', 'ils sont ' + ICI, '« Ils » : masculin et pluriel.', 'Ils sont restés : pluriel, donc un s.', { rester: 'Après « sont », on écrit é, et on accorde.', 'restées': 'Le e, c’est pour « elles ». Ici, c’est « ils ».' }),
      accorde('descendue', 'descendre, au passé composé', 'la dame est ' + ICI, 'La dame : c’est féminin.', 'La dame est descendue : féminin, donc un e.', { descendu: 'La dame : c’est féminin, il manque un e.' })] },

    /* ---------- CM2 ---------- */
    { id: 'avoir', titre: 'Le participe avec avoir', sous: 'Jamais d’accord avec le sujet', vue: 'eu', phases: REFLECHIR, fiches: [
      accorde('mangé', 'manger, au passé composé', 'elles ont ' + ICI, 'Avec « avoir », le participe ne s’accorde pas avec le sujet.', 'Elles ont mangé : avec avoir, pas d’accord avec le sujet.', { 'mangées': 'Ça, c’est avec « être ». Avec « avoir », pas d’accord avec elles.', manger: 'Après « ont », on écrit é.' }),
      accorde('fini', 'finir, au passé composé', 'ils ont ' + ICI, 'Avec « avoir », le participe ne s’accorde pas avec le sujet.', 'Ils ont fini : avec avoir, pas d’accord avec le sujet.', { finis: 'Avec « avoir », pas d’accord avec « ils ».', finit: '« Il finit », c’est le présent. Ici, c’est le participe.' }),
      accorde('vu', 'voir, au passé composé', 'nous avons ' + ICI, 'Avec « avoir », le participe ne s’accorde pas avec le sujet.', 'Nous avons vu : avec avoir, pas d’accord avec le sujet.', { vus: 'Avec « avoir », pas d’accord avec « nous ».', vue: 'La vue, c’est un nom. Ici, c’est le participe de voir.' }),
      accorde('pris', 'prendre, au passé composé', 'elle a ' + ICI, 'Pense à « prise » : on entend la lettre cachée.', 'Elle a pris : le s s’entend dans « prise ».', { prit: '« Il prit », c’est le passé simple. Pense à « prise ».', prise: 'Avec « avoir », pas d’accord avec « elle ».' }),
      accorde('écrit', 'écrire, au passé composé', 'tu as ' + ICI, 'Pense à « une lettre écrite » : on entend la lettre cachée.', 'Tu as écrit : le t s’entend dans « écrite ».', { 'écris': '« J’écris », c’est le présent. Pense à « écrite ».' }),
      accorde('chanté', 'chanter, au passé composé', 'Léa a ' + ICI, 'Avec « avoir », le participe ne s’accorde pas avec le sujet.', 'Léa a chanté : avec avoir, pas d’accord avec le sujet.', { 'chantée': 'Avec « avoir », pas d’accord avec Léa.', chanter: 'Après « a », on écrit é.' })] },
    { id: 'quelle', titre: 'quelle ou qu’elle ?', sous: 'sans, s’en ou sent ?', vue: 'que', phases: REFLECHIR, fiches: [
      trou('qu’elle', 'Je crois ' + ICI + ' dort.', 'Essaie de dire « qu’il » à la place.', 'Je crois qu’il dort, je crois qu’elle dort : deux mots.', { quelle: '« Quelle » va avec un nom. Ici, on peut dire « qu’il ».' }),
      trou('quelle', 'Dis-moi ' + ICI + ' heure il est.', 'Ce mot va avec « heure » : féminin.', 'Quelle heure : un seul mot, au féminin.', { 'qu’elle': 'On ne peut pas dire « qu’il heure » : c’est un seul mot.', quel: 'Une heure : c’est féminin.' }),
      trou('sans', 'Il part ' + ICI + ' son sac.', 'C’est le contraire de « avec ».', 'Sans son sac : le contraire de « avec ».', { 's’en': '« S’en » va avec un verbe : il s’en va. Ici : sans son sac.', sent: '« Sent », c’est le verbe sentir. Ici : le contraire de « avec ».' }),
      trou('s’en', 'Elle ' + ICI + ' va demain.', 'Pense à : je m’en vais.', 'Je m’en vais, elle s’en va : deux mots.', { sans: '« Sans », c’est le contraire de « avec ». Pense à : je m’en vais.', sent: '« Sent », c’est le verbe sentir. Pense à : je m’en vais.' }),
      trou('sent', 'Ce gâteau ' + ICI + ' bon.', 'Essaie de dire « sentait » à la place.', 'Il sentait bon, il sent bon : c’est le verbe sentir.', { sans: '« Sans », c’est le contraire de « avec ». Ici : il sentait bon.', 's’en': '« S’en » va avec un verbe. Ici, le verbe, c’est sentir.' }),
      trou('peu', 'Il mange très ' + ICI, 'C’est le contraire de « beaucoup ».', 'Très peu : le contraire de « beaucoup ».', { peut: '« Peut », c’est le verbe pouvoir. Ici : pas beaucoup.', peux: '« Peux », c’est le verbe pouvoir. Ici : pas beaucoup.' })] },
    { id: 'adverbes', titre: 'Les mots en -ment', sous: 'Comment ? Lentement', vue: 'ment', phases: REFLECHIR, fiches: [
      accorde('lentement', 'lent', 'il marche ' + ICI, 'On part du féminin : lente.', 'Lent, lente, lentement : on part du féminin.', { lentment: 'On part du féminin, « lente » : il manque un e.' }),
      accorde('doucement', 'doux', 'elle parle ' + ICI, 'On part du féminin : douce.', 'Doux, douce, doucement : on part du féminin.', { doussement: 'On part du féminin, « douce » : avec un c.' }),
      accorde('vraiment', 'vrai', 'c’est ' + ICI, 'Après une voyelle, on ajoute -ment tout de suite.', 'Vrai, vraiment : après une voyelle, pas de e.', { vraiement: 'Après une voyelle, pas de e : vrai, puis -ment.' }),
      accorde('prudemment', 'prudent', 'il roule ' + ICI, 'Un mot en -ent donne -emment, même si l’on entend « a ».', 'Prudent, prudemment : -ent donne -emment.', { prudamment: 'On entend « a », mais « prudent » a un e : -emment.', prudement: 'Il manque un m : -ent donne -emment.' }),
      accorde('méchamment', 'méchant', 'il rit ' + ICI, 'Un mot en -ant donne -amment, avec deux m.', 'Méchant, méchamment : -ant donne -amment.', { 'méchament': 'Il manque un m : -ant donne -amment.', 'méchemment': '« Méchant » a un a : -amment.' }),
      accorde('évidemment', 'évident', 'il a dit oui, ' + ICI, 'Un mot en -ent donne -emment, même si l’on entend « a ».', 'Évident, évidemment : -ent donne -emment.', { 'évidamment': 'On entend « a », mais « évident » a un e : -emment.', 'évidement': 'Il manque un m : -ent donne -emment.' })] },
    { id: 'recit', titre: 'Raconter au passé', sous: 'Le passé simple', vue: 'il', phases: REFLECHIR, fiches: [
      accorde('chanta', 'chanter, au passé simple', 'soudain, il ' + ICI, 'Avec « il », un verbe en -er finit par -a.', 'Soudain, il chanta : -a, sans t.', { chantait: 'Ça, c’est l’imparfait, pour ce qui dure. Ici : soudain.', chantat: 'Pas de t ici : il chanta.' }),
      accorde('sautèrent', 'sauter, au passé simple', 'soudain, ils ' + ICI, 'Avec « ils », un verbe en -er finit par -èrent.', 'Soudain, ils sautèrent : -èrent.', { sautaient: 'Ça, c’est l’imparfait, pour ce qui dure. Ici : soudain.' }),
      accorde('finit', 'finir, au passé simple', 'enfin, elle ' + ICI, 'Avec « elle », ce verbe finit par -it.', 'Enfin, elle finit : -it.', { finie: '« Finie », c’est le participe. Ici, le verbe finit par -it.', finis: 'Le s, c’est avec « je » ou « tu ».' }),
      accorde('prit', 'prendre, au passé simple', 'alors, il ' + ICI, 'Au passé simple, prendre fait : je pris, tu pris, il…', 'Alors, il prit : avec un t.', { pris: 'Le s, c’est avec « je » ou « tu ». Avec « il » : un t.' }),
      accorde('vint', 'venir, au passé simple', 'un jour, il ' + ICI, 'Au passé simple, venir fait : je vins, tu vins, il…', 'Un jour, il vint : avec un t.', { vins: 'Le s, c’est avec « je » ou « tu ». Avec « il » : un t.', vin: 'Il manque une lettre à la fin : le t du verbe.' }),
      accorde('furent', 'être, au passé simple', 'un jour, ils ' + ICI, 'Au passé simple, être fait : il fut, ils…', 'Un jour, ils furent rois : -urent.', { fure: 'Ils sont plusieurs : -urent.' })] },
    { id: 'dictee11', titre: 'La grande dictée', sous: 'Pense à toutes les règles', vue: 'ai', phases: DICTEE, fiches: M.serie('cur', ['Elles sont là.', 'Il s’est levé.', 'Qui l’a pris ?', 'Ils ont froid.', 'Hélas, il dort.', 'Quelle chance !']) }
  ]);

  // ---------- les six marches ----------
  function page(x) { var p = x.split(':'), e = M.ETAPES[p[0]].filter(function (y) { return y.id === p[1]; })[0]; if (!e) throw new Error('page inconnue : ' + x); e.s = p[0]; return e; }
  function marche(s) { return s.split(' ').map(page); }
  function tout(s) { return M.ETAPES[s].map(function (e) { return s + ':' + e.id; }).join(' '); }
  M.page = page; M.marche = marche;
  M.NOMS = ['Ma main se prépare', 'Mes premières lettres attachées', 'Des mots, des majuscules, des phrases', 'J’écris sans faute', 'J’accorde et je conjugue', 'J’écris comme un grand'];
  M.MARCHES = [
    marche(tout('3') + ' ' + tout('4')),
    marche('7:coupes 7:boucles 7:ronds 7:ponts 7:autres1 7:autres2 7:liaisons1 7:liaisons2 7:accents 7:syllabes 7:mots1 7:prenom 9:dictee1'),
    marche('7:mots2 7:maj1 7:maj2 7:phrases 9:jambe 9:poisson 9:petitsmots 9:undes 7:dictee'),
    marche('9:maj3 9:maj4 9:accents9 9:copie 9:pluriels 9:homophones 9:ces 9:terminaisons 9:dictee9'),
    marche('9:propres 9:accords 9:verbes 9:sujet 9:leur 9:participe 9:dictee10'),
    marche('9:savants 9:avoir 9:quelle 9:adverbes 9:recit 9:dictee11')
  ];
  // l'âge où chaque page des deux premières marches devient facile (pour Joueurs.avance) ; plus haut, on commence par la première page
  M.DES = [M.NIVEAUX['3'].concat(M.NIVEAUX['4']), [6, 6, 6.2, 6.3, 6.4, 6.5, 6.6, 6.7, 6.8, 6.8, 6.9, 6.9, 7]];
  // le cours anglais, avec ses mots et ses règles à lui, seulement quand la page est en anglais
  if (typeof document !== 'undefined' && window.Joueurs && Joueurs.langue && Joueurs.langue() === 'en') document.write('<script src="english.js"><\/script>');
})();
