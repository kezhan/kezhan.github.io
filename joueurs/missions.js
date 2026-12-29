/* Les missions de la vraie vie et la boutique : ce que l'enfant gagne à la maison ou au mur d'escalade, et ce qu'il achète avec ses points.
 * L'enfant demande (« Je l'ai fait », « Je voudrais ça ») ; rien ne bouge au livre de comptes avant qu'un parent ait dit oui dans l'espace des parents.
 * Gardé dans joueurs-missions-ID : { attente: [{ i mission, t date }], nouvelles: [{ i, n nom, p points, oui }], fois: { mission: combien },
 *   essais: { 'ecole/ligne': { n nom, c consigne, r ce que l'enfant a constaté : 1 deviné, 2 presque, 3 surprise } } (les essais en vrai du cahier de l'école, jeu-programme),
 *           'raconter/numéro/à qui' : { n, c, r : 1 ils ont ri, 2 souri, 3 rien } (jeu-raconter : une blague, une histoire vraie, racontée à quelqu'un),
 *   dernier: { mission: [quand elle a été faite, la fois d'avant] },
 *   reglages: { mission: { c: 0 cachée ou 1 montrée, p: points, r: elle revient tous les r jours (0 : jamais) } }, perso: [{ i, n nom, f famille, p points }], voeux: [articles et vœux que l'enfant garde en vue] }.
 * Un vœu formé par l'enfant est un article à lui dans perso : { i, n, f: 'boutique', g: 'avoir' ou 'faire', d dessin, p: points, 0 tant qu'un parent n'a pas dit combien, jour: 'AAAA-MM-JJ' si le vœu est pour un jour précis (Noël…), o: 'noel' ou 'anniversaire', fait: date où il a été exaucé }.
 * Au livre (joueurs.js) : une mission faite est une ligne « plus » avec v: mission ; un achat est une ligne « moins » avec u: 'achat' et v: article ; une caution prêtée, u: 'caution', n'est ni dépensée ni perdue. */
(function () {
  'use strict';
  var J = window.Joueurs, CLE = 'joueurs-missions-', ETOILES = [3, 10, 25, 50], ATTENTE_MAX = 30, HAUT = 10, ESSAI = /^((ecole|labo|sport)\/[\w\/-]+|raconter\/[a-z0-9-]+\/(parent|grand|ami|fratrie|autre))$/, RACONTER = 'raconter/', RACONTER_JOUR = 3;
  // identifiant, nom, dessin
  var FAMILLES = [['chambre', 'Ma chambre', 'lit'], ['cuisine', 'La cuisine', 'marmite'], ['linge', 'Le linge', 'machine'], ['maison', 'La maison', 'aspirateur'],
    ['escalade', 'L’escalade', 'grimpeur'], ['sport', 'Bouger', 'velo'], ['moi', 'Moi', 'brosseDents'], ['autres', 'Aider', 'coeur']];
  // identifiant, famille, nom, points, dessin, conseil, à partir de quel âge on la propose d'office (un parent peut toujours la montrer ou la cacher)
  var L = [
    ['lit', 'chambre', 'Faire mon lit', 5, 'faireLit', 'Tire bien la couette, puis pose l’oreiller.'],
    ['ranger', 'chambre', 'Ranger ma chambre', 15, 'caisse', 'Commence par ce qui est par terre. Chaque chose à sa place.'],
    ['jouets', 'chambre', 'Ranger mes jouets', 5, 'cubes', 'Mets ensemble ce qui va ensemble.'],
    ['livres', 'chambre', 'Ranger mes livres', 5, 'bibli', 'Les livres debout, le titre visible.'],
    ['habits', 'chambre', 'Préparer mes habits de demain', 5, 'tiroirTshirts', 'Regarde le temps qu’il fera demain.'],
    ['bureau', 'chambre', 'Ranger mon bureau', 10, 'crayons', 'Jette ce qui est fini, range le reste.', 6],
    ['table', 'cuisine', 'Mettre la table', 5, 'assiette', 'Compte combien vous êtes avant de commencer.'],
    ['debarrasser', 'cuisine', 'Débarrasser la table', 5, 'plateau', 'Porte peu de choses à la fois.'],
    ['vaisselle', 'cuisine', 'Faire la vaisselle', 15, 'vaisselle', 'Commence par les verres, finis par les casseroles. Les couteaux, c’est pour un grand.', 5],
    ['lavevaisselle', 'cuisine', 'Vider le lave-vaisselle', 10, 'laveVaisselle', 'Attends que tout soit froid et sec.', 5],
    ['essuyer', 'cuisine', 'Essuyer la table', 5, 'eponge', 'Une éponge humide, puis ramasse les miettes.'],
    ['cuisiner', 'cuisine', 'Aider à cuisiner', 10, 'casserole', 'Lave-toi les mains d’abord. Le feu, c’est avec un grand.'],
    ['petitdej', 'cuisine', 'Préparer le petit déjeuner', 10, 'petitDej', 'Pense à tout le monde.', 6],
    ['panier', 'linge', 'Mettre mon linge sale au panier', 5, 'panier', 'Vide les poches avant.'],
    ['trier', 'linge', 'Trier le linge', 5, 'panierCouleurs', 'Le blanc, les couleurs, le foncé.'],
    ['main', 'linge', 'Laver un vêtement à la main', 10, 'savon', 'De l’eau tiède, un peu de savon, puis on rince bien.', 5],
    ['machine', 'linge', 'Lancer une machine avec un grand', 10, 'machine', 'Lis les étiquettes : la température la plus basse décide.', 6],
    ['etendre', 'linge', 'Étendre le linge', 10, 'etendre', 'Secoue chaque vêtement avant de l’accrocher.'],
    ['plier', 'linge', 'Plier le linge', 10, 'tshirtPlie', 'Bien à plat, puis plie en deux.', 5],
    ['linge', 'linge', 'Ranger mon linge propre', 5, 'commode', 'Chaque pile dans son tiroir.'],
    ['aspirateur', 'maison', 'Passer l’aspirateur', 15, 'aspirateur', 'Ramasse d’abord ce qui traîne. N’oublie pas les coins.', 5],
    ['balai', 'maison', 'Passer le balai', 10, 'balai', 'Pousse tout vers le même endroit, puis ramasse.'],
    ['poussiere', 'maison', 'Enlever la poussière', 10, 'mouchoir', 'De haut en bas, avec un chiffon.'],
    ['lavabo', 'maison', 'Nettoyer le lavabo', 10, 'eponge', 'Une éponge et du savon suffisent. Rince bien.', 6],
    ['poubelle', 'maison', 'Sortir la poubelle', 10, 'bacGris', 'Ferme bien le sac, et lave-toi les mains après.', 6],
    ['tri', 'maison', 'Trier les déchets', 5, 'bacJaune', 'Regarde chaque bac avant de jeter.'],
    ['courses', 'maison', 'Ranger les courses', 10, 'sacCourses', 'Le froid d’abord, au frigo.'],
    ['plantes', 'maison', 'Arroser les plantes', 5, 'arrosoir', 'Touche la terre : si elle est mouillée, attends.'],
    ['seance', 'escalade', 'Bien grimper toute la séance', 10, 'grimpeur', 'Bois de l’eau et repose tes bras entre deux voies.'],
    ['voie', 'escalade', 'Aller en haut d’une voie', 15, 'sommet', 'Pousse sur tes jambes, garde les bras tendus.'],
    ['couleur', 'escalade', 'Réussir une voie plus dure', 25, 'prises', 'Regarde le chemin d’en bas avant de partir.'],
    ['poteau', 'escalade', 'Monter sur un poteau', 15, 'grimpeur', 'Une prise à gauche, une à droite. Serre-le près de toi.'],
    ['peur', 'escalade', 'Monter un peu plus haut que ma peur', 15, 'sommet', 'Même une seule prise de plus. Souffle, puis choisis.'],
    ['bloc', 'escalade', 'Réussir un bloc', 10, 'bloc', 'Pense à la descente : on retombe pieds joints, genoux pliés.'],
    ['reessayer', 'escalade', 'Tomber et réessayer', 10, 'corde', 'Tomber, c’est normal. Change un seul geste et repars.'],
    ['echauffer', 'escalade', 'Bien m’échauffer', 5, 'baskets', 'Les poignets, les épaules, les hanches.'],
    ['noeud', 'escalade', 'Vérifier mon nœud et mon baudrier', 5, 'baudrier', 'Toujours avec un grand, avant chaque montée.'],
    ['encourager', 'escalade', 'Encourager un copain au mur', 5, 'bravo', 'Dis-lui une prise qu’il ne voit pas.'],
    ['velo', 'sport', 'Faire du vélo', 10, 'velo', 'Le casque d’abord.'],
    ['nager', 'sport', 'Aller nager', 10, 'piscine', 'Toujours avec un grand au bord.'],
    ['marcher', 'sport', 'Une grande marche', 10, 'baskets', 'Prends ta gourde.'],
    ['ballon', 'sport', 'Jouer dehors', 5, 'ballon', 'Le soleil et l’air font du bien.'],
    ['dents', 'moi', 'Me brosser les dents tout seul', 5, 'brosseDents', 'Deux minutes, partout, même au fond.'],
    ['bain', 'moi', 'Me laver tout seul', 5, 'bain', 'Le savon, puis on rince, puis on se sèche.'],
    ['cartable', 'moi', 'Préparer mon cartable', 5, 'cartable', 'Regarde ce qu’il te faut demain.', 5],
    ['devoirs', 'moi', 'Faire mes devoirs sans râler', 10, 'cahier', 'Le plus difficile d’abord.', 6],
    ['lire', 'moi', 'Lire ou regarder un livre', 10, 'livre', 'Raconte l’histoire à quelqu’un après.'],
    ['musique', 'moi', 'Travailler ma musique', 10, 'flute', 'Lentement d’abord, puis plus vite.'],
    ['dodo', 'moi', 'Aller au lit à l’heure', 5, 'dodo', 'Les écrans se reposent avant toi.'],
    ['aider', 'autres', 'Aider sans qu’on me le demande', 15, 'coeur', 'Regarde autour de toi : qui a besoin d’aide ?'],
    ['petits', 'autres', 'Jouer avec un plus petit', 10, 'doudou', 'Laisse-le choisir le jeu.'],
    ['prete', 'autres', 'Prêter mes jouets', 5, 'voiture', 'On prête, on rend, on dit merci.'],
    ['animal', 'autres', 'Nourrir l’animal', 5, 'gamelle', 'Change aussi son eau.'],
    ['appeler', 'autres', 'Appeler mes grands-parents', 5, 'telephone', 'Raconte une chose de ta journée.'],
    ['auto', 'autres', 'Laver la voiture', 15, 'voitureLaver', 'Du haut vers le bas.', 6],
    // la boutique : ce qu'on achète avec ses points
    ['dessert', 'boutique', 'Choisir le dessert', 20, 'glace', 'Pour toute la famille.'],
    ['histoire', 'boutique', 'Une histoire en plus', 15, 'histoire', 'Ce soir, avant de dormir.'],
    ['ecran', 'boutique', 'Une demi-heure d’écran', 40, 'telecommande', 'Avec un minuteur.'],
    ['repas', 'boutique', 'Choisir le repas', 40, 'marmite', 'Et aider à le préparer.'],
    ['film', 'boutique', 'Choisir le film', 50, 'ecran', 'Pour toute la famille.'],
    ['societe', 'boutique', 'Un jeu en famille', 25, 'cubes', 'Tu choisis le jeu.'],
    ['tard', 'boutique', 'Me coucher un peu plus tard', 40, 'reveil', 'Un quart d’heure, un soir sans école.'],
    ['copain', 'boutique', 'Inviter un copain', 100, 'maison', 'Vous choisirez le jour ensemble.'],
    ['sortie', 'boutique', 'Une sortie au choix', 200, 'sacDos', 'La piscine, le parc, le mur d’escalade…'],
    ['petitcadeau', 'boutique', 'Un petit cadeau', 250, 'cadeau', 'À choisir avec un parent.'],
    ['grandcadeau', 'boutique', 'Un grand cadeau', 1000, 'cadeau', 'Il faut du temps : c’est ça, économiser.']
  ].map(function (x) { return { i: x[0], f: x[1], n: x[2], p: x[3], d: x[4], c: x[5], a: x[6] || 0 }; });

  // les tâches qui reviennent d'elles-mêmes, tant qu'un parent n'a pas choisi autre chose : tous les combien de jours
  var RYTHMES = [[0, 'Quand on veut'], [1, 'Chaque jour'], [2, 'Tous les 2 jours'], [3, 'Tous les 3 jours'], [7, 'Chaque semaine'], [14, 'Toutes les 2 semaines'], [30, 'Chaque mois']], DEFAUT = { lit: 1, jouets: 2, ranger: 7, bureau: 7 }, RENDEZVOUS = 3;
  function rythme(r, i) { return RYTHMES.some(function (x) { return x[0] === r; }) ? r : DEFAUT[i] || 0; }
  function minuit(t) { var d = new Date(t); return new Date(d.getFullYear(), d.getMonth(), d.getDate()).getTime(); }
  function borne(p, d) { p = Math.round(+p); return p >= 1 && p <= 1000 ? p : d; }
  function etat(id) {
    var o = J.lire(CLE + id, {}), objet = function (x) { return x && typeof x === 'object' && !Array.isArray(x) ? x : {}; }, tab = function (x) { return (Array.isArray(x) ? x : []).filter(function (y) { return y && typeof y.i === 'string'; }); };
    return { attente: tab(o.attente), nouvelles: tab(o.nouvelles), fois: objet(o.fois), reglages: objet(o.reglages), dernier: objet(o.dernier), essais: objet(o.essais), perso: tab(o.perso).filter(function (x) { return typeof x.n === 'string'; }), voeux: (Array.isArray(o.voeux) ? o.voeux : []).concat(o.but || []).filter(function (x, i, t) { return typeof x === 'string' && t.indexOf(x) === i; }) };
  }
  function garder(id, e) { return J.un(id) ? J.ecrire(CLE + id, e) : false; }
  // toutes les missions de l'enfant, avec les réglages des parents
  function toutes(id) {
    var e = etat(id), j = J.un(id), age = j ? +j.age : 0;
    return L.concat(e.perso.map(function (x) { var v = x.g === 'avoir' || x.g === 'faire'; return { i: x.i, f: x.f, n: x.n, p: borne(x.p, v ? 0 : 10), d: v && SYMBOLES.indexOf(x.d) >= 0 ? x.d : x.f === 'boutique' ? 'cadeau' : 'etoile', c: '', a: 0, perso: true, g: v ? x.g : '', exauce: v && +x.fait || 0, jour: v && dodos(x.jour) !== null ? x.jour : '', o: v && (x.o === 'noel' || x.o === 'anniversaire') ? x.o : '' }; })).concat(Object.keys(e.essais).filter(function (i) { return ESSAI.test(i) && e.essais[i] && typeof e.essais[i].n === 'string'; }).map(function (i) { var x = e.essais[i]; var conte = i.indexOf(RACONTER) === 0; return { i: i, f: conte ? 'raconter' : 'ecole', n: x.n, p: conte ? prixConte(e, i) : +e.fois[i] > 0 ? 5 : /^labo/.test(i) ? 15 : 10, d: conte ? 'raconte' : /^sport/.test(i) ? 'baskets' : 'crayons', c: String(x.c || ''), a: 0, r: +x.r || 0 }; })).map(function (m) {
      var r = e.reglages[m.i] || {}, o = {}; Object.keys(m).forEach(function (k) { o[k] = m[k]; });
      o.p = borne(r.p, m.p); o.montree = r.c === 0 ? false : r.c === 1 ? true : age >= m.a; o.cachee = r.c === 0; o.fois = Math.max(0, +e.fois[m.i] || 0); o.tous = m.f === 'boutique' || m.f === 'ecole' || m.f === 'raconter' ? 0 : rythme(r.r, m.i); o.dernier = Array.isArray(e.dernier[m.i]) ? +e.dernier[m.i][0] || 0 : 0; o.attend = e.attente.some(function (x) { return x.i === m.i; }); o.voeu = e.voeux.indexOf(m.i) >= 0 && !m.exauce; return o;
    });
  }
  // les rendez-vous : dans combien de jours chaque tâche revient (0 ou moins : c'est le moment). Un oubli ne coûte rien, elle attend
  function retour(m) { return m.dernier ? m.tous - Math.round((minuit(Date.now()) - minuit(m.dernier)) / 864e5) : 0; }
  function rendezvous(id) {
    var l = toutes(id).filter(function (m) { return m.tous && m.montree && !m.g; }); l.forEach(function (m, n) { m.dans = retour(m); m.rang = n; }); l.sort(function (a, b) { return a.dans / a.tous - b.dans / b.tous || b.tous - a.tous || a.rang - b.rang; });
    return { ici: l.filter(function (m) { return m.dans <= 0; }).slice(0, RENDEZVOUS), apres: l.filter(function (m) { return m.dans > 0; }).sort(function (a, b) { return a.dans - b.dans; }) };
  }
  function une(id, i) { return toutes(id).filter(function (m) { return m.i === i; })[0] || null; }
  function liste(id, f) { return toutes(id).filter(function (m) { return m.f === f && m.montree && !m.g; }); }      // les vœux de l'enfant ont leur page, pas la boutique
  function attente(id) { return etat(id).attente.map(function (x) { var m = une(id, x.i); if (m) m.t = x.t; return m; }).filter(Boolean); }
  // ce que l'enfant peut encore dépenser : ses points, moins ce qu'il a déjà demandé
  function libre(id) { return Math.max(0, J.compte(id).solde - attente(id).reduce(function (s, m) { return m.f === 'boutique' ? s + m.p : s; }, 0)); }
  function demander(id, i) {
    var e = etat(id), m = une(id, i); if (!m || m.attend || m.exauce || !m.p || m.jour && dodos(m.jour) > 0 || e.attente.length >= ATTENTE_MAX || m.f === 'boutique' && libre(id) < m.p) return false;
    e.attente.push({ i: i, t: Date.now() }); return garder(id, e);
  }
  /* Raconter pour de vrai : dix points la première fois qu'on raconte ce numéro, cinq à une autre sorte de personne, deux si on le lui a déjà raconté. Trois demandes par jour au plus :
   * ce qui est demandé ou accepté aujourd'hui compte ; un « pas encore » rend sa place. */
  function prixConte(e, i) { var debut = i.slice(0, i.lastIndexOf('/') + 1), avant = e.attente.filter(function (x) { return x.i.indexOf(debut) === 0; })[0]; return +e.fois[i] > 0 ? 2 : Object.keys(e.fois).some(function (k) { return k.indexOf(debut) === 0 && +e.fois[k] > 0; }) || avant && avant.i !== i && e.attente.some(function (x) { return x.i === i; }) ? 5 : 10; }      // une première demande encore en attente compte déjà : on ne promet pas dix points deux fois
  function resteRaconter(id) {
    var e = etat(id), a = minuit(Date.now()), conte = function (i) { return i.indexOf(RACONTER) === 0; }, n = e.attente.filter(function (x) { return conte(x.i) && x.t >= a; }).length;
    Object.keys(e.dernier).forEach(function (i) { if (conte(i) && Array.isArray(e.dernier[i])) n += e.dernier[i].filter(function (t) { return +t >= a; }).length; }); return Math.max(0, RACONTER_JOUR - n);
  }
  // « sport/… » : un défi en vrai du carnet de records (jeu-olympiades), dix points puis cinq, pour avoir bougé et jamais pour le nombre
  // « labo/… » : une expérience faite en vrai (jeu-experiences), quinze points puis cinq
  // un essai en vrai proposé par le cahier de l'école (dix points la première fois, cinq ensuite) ou une histoire racontée à quelqu'un (jeu-raconter), quand un parent dit oui
  function essayer(id, i, nom, consigne, constat) {
    var e = etat(id); if (!J.un(id) || !ESSAI.test(i) || !nom) return false; if (e.attente.some(function (x) { return x.i === i; }) || e.attente.length >= ATTENTE_MAX || i.indexOf(RACONTER) === 0 && !resteRaconter(id)) return false;
    e.essais[i] = { n: String(nom).slice(0, 60), c: String(consigne || '').slice(0, 200), r: constat === 1 || constat === 2 || constat === 3 ? constat : 0 }; return garder(id, e) && demander(id, i);
  }
  function sortir(e, i) { e.attente = e.attente.filter(function (x) { return x.i !== i; }); }
  function retirer(id, i) { var e = etat(id); sortir(e, i); return garder(id, e); }
  // un parent dit oui (que l'enfant ait demandé ou non) ; rend la ligne du livre, ou null si rien n'a bougé
  function valider(id, i, points) {
    var m = une(id, i); if (!m || m.exauce || !m.p) return null; var p = borne(points, m.p), achat = m.f === 'boutique'; if (achat && J.compte(id).solde < p) return null;
    var x = achat ? J.mouvement(id, -p, 'moins', 'Achat : ' + m.n, { u: 'achat', v: i }) : J.mouvement(id, p, 'plus', m.n, { v: i }); if (!x) return null;
    var e = etat(id), fait = e.attente.filter(function (y) { return y.i === i; })[0], av = e.dernier[i]; sortir(e, i); if (!achat) e.dernier[i] = [fait && fait.t <= Date.now() ? fait.t : Date.now(), Array.isArray(av) ? +av[0] || 0 : 0]; e.fois[i] = (+e.fois[i] || 0) + 1; e.nouvelles.push({ i: i, n: m.n, p: x.p, oui: 1 }); e.nouvelles = e.nouvelles.slice(-20); if (achat) { e.voeux = e.voeux.filter(function (y) { return y !== i; }); e.perso.forEach(function (y) { if (y.i === i && y.g) y.fait = Date.now(); }); } garder(id, e); return x;
  }
  function refuser(id, i) { var e = etat(id), m = une(id, i); if (!m || !m.attend) return false; sortir(e, i); e.nouvelles.push({ i: i, n: m.n, p: 0, oui: 0 }); e.nouvelles = e.nouvelles.slice(-20); return garder(id, e); }
  function corriger(id, i) { var e = etat(id); if (!(e.fois[i] > 0)) return; e.fois[i]--; if (Array.isArray(e.dernier[i])) e.dernier[i] = [+e.dernier[i][1] || 0, 0]; var k = e.nouvelles.map(function (x) { return x.oui ? x.i : ''; }).lastIndexOf(i); if (k >= 0) e.nouvelles.splice(k, 1); e.perso.forEach(function (y) { if (y.i === i && y.fait) { delete y.fait; e.voeux.push(i); } }); garder(id, e); }      // la ligne a été annulée au livre
  function nouvelles(id) { var e = etat(id), l = e.nouvelles; if (l.length) { e.nouvelles = []; garder(id, e); } return l; }                  // lues une fois
  function regler(id, i, o) { var e = etat(id), r = e.reglages[i] || (e.reglages[i] = {}); if (o.p !== undefined) r.p = borne(o.p, r.p); if (o.rythme !== undefined) r.r = rythme(Math.round(+o.rythme), ''); if (o.montree !== undefined) { r.c = o.montree ? 1 : 0; if (!o.montree) sortir(e, i); } return garder(id, e); }
  function ajouter(id, nom, f, p) {
    nom = String(nom || '').replace(/\s+/g, ' ').trim().slice(0, 50); var e = etat(id); if (!nom || e.perso.length >= 40 || f !== 'boutique' && !FAMILLES.some(function (x) { return x[0] === f; })) return null;
    var i = 'p' + Date.now().toString(36), k = 0; while (e.perso.some(function (x) { return x.i === i; })) i = 'p' + Date.now().toString(36) + (++k); e.perso.push({ i: i, n: nom, f: f, p: borne(p, 10) }); return garder(id, e) ? i : null;
  }
  function oter(id, i) { var e = etat(id); e.perso = e.perso.filter(function (x) { return x.i !== i; }); sortir(e, i); delete e.reglages[i]; e.voeux = e.voeux.filter(function (y) { return y !== i; }); return garder(id, e); }
  // garder un article de la boutique dans ses vœux, ou l'en retirer
  function viser(id, i) { var e = etat(id), k = e.voeux.indexOf(i); if (k >= 0) e.voeux.splice(k, 1); else e.voeux.push(i); return garder(id, e); }
  /* ---------- les vœux ---------- */
  // sorte, nom, dessin : des idées pour qui n'écrit pas encore
  var VOEUX = [['avoir', 'Un livre', 'livre'], ['avoir', 'Un jouet', 'voiture'], ['avoir', 'Une boite de briques', 'cubes'], ['avoir', 'Une glace', 'glace'], ['avoir', 'Des baskets', 'baskets'], ['avoir', 'Une surprise', 'cadeau'],
    ['faire', 'Aller à la piscine', 'piscine'], ['faire', 'Grimper avec un copain', 'grimpeur'], ['faire', 'Un tour à vélo', 'velo'], ['faire', 'Voir un film', 'ecran'], ['faire', 'Cuisiner ensemble', 'marmite'], ['faire', 'Une grande sortie', 'sacDos']], VOEUX_MAX = 12;
  var SYMBOLES = ['cadeau', 'sapin', 'anniversaire', 'etoile', 'coeur', 'livre', 'voiture', 'cubes', 'dino', 'doudou', 'poupee', 'puzzle', 'ballon', 'baskets', 'velo', 'grimpeur', 'piscine', 'sacDos', 'tour', 'ecran', 'peinture', 'musique', 'flute', 'crayons', 'marmite', 'glace', 'bonbons', 'chat', 'fleur', 'soleil'];
  // combien de nuits jusqu'à ce jour : 0 aujourd'hui, négatif s'il est passé, null si ce n'est pas une date
  function dodos(s) { var m = /^(\d{4})-(\d\d)-(\d\d)$/.exec(s || ''); if (!m) return null; var d = new Date(+m[1], m[2] - 1, +m[3]), a = new Date(); if (d.getDate() !== +m[3]) return null; return Math.round((d - new Date(a.getFullYear(), a.getMonth(), a.getDate())) / 864e5); }
  function demain() { var d = new Date(); d = new Date(d.getFullYear(), d.getMonth(), d.getDate() + 1); return d.getFullYear() + '-' + String(d.getMonth() + 101).slice(1) + '-' + String(d.getDate() + 100).slice(1); }
  function noel() { var a = new Date(); return a.getFullYear() + (a.getMonth() === 11 && a.getDate() > 25 ? 1 : 0) + '-12-25'; }
  function voeu(id, nom, g, d, o, jour) {      // l'enfant forme un vœu : il n'a pas encore de prix, c'est un parent qui le donne
    nom = String(nom || '').replace(/\s+/g, ' ').trim().slice(0, 50); var e = etat(id); if (!J.un(id) || !nom || g !== 'avoir' && g !== 'faire' || e.perso.filter(function (x) { return x.g && !x.fait; }).length >= VOEUX_MAX) return null;
    var i = 'v' + Date.now().toString(36), k = 0; while (e.perso.some(function (x) { return x.i === i; })) i = 'v' + Date.now().toString(36) + (++k); e.perso.push({ i: i, n: nom, f: 'boutique', g: g, d: d || 'cadeau', p: 0, o: o || '', jour: o === 'noel' ? noel() : dodos(jour) >= 0 && dodos(jour) !== null ? jour : '' }); e.voeux.push(i); return garder(id, e) ? i : null;
  }
  // tous les vœux en cours : ce qu'on peut prendre d'abord, puis ce qui manque le moins, puis ceux qui n'ont pas de prix. etat : attend, pret, manque ou prix
  function voeux(id) {
    var a = libre(id), R = { attend: 0, pret: 1, patience: 2, manque: 3, prix: 4 }; return toutes(id).filter(function (m) { return m.f === 'boutique' && m.voeu; }).map(function (m) { m.manque = Math.max(0, m.p - a); m.etat = m.attend ? 'attend' : !m.p ? 'prix' : m.manque ? 'manque' : m.jour && dodos(m.jour) > 0 ? 'patience' : 'pret'; m.dodos = dodos(m.jour); return m; }).sort(function (x, y) { return R[x.etat] - R[y.etat] || x.manque - y.manque || x.p - y.p; });
  }
  // les mêmes, rangés par jour : d'abord ceux sans date, puis du plus proche au plus lointain, puis l'anniversaire qui attend sa date. total : les points qu'il faut pour tous ceux du jour
  function calendrier(id) {
    var g = {}, l = []; voeux(id).forEach(function (m) { var c = m.jour || (m.o === 'anniversaire' ? 'anniversaire' : ''); if (!g[c]) l.push(g[c] = { jour: c, total: 0, aFixer: 0, voeux: [] }); g[c].voeux.push(m); if (m.etat !== 'attend') g[c].total += m.p; if (!m.p) g[c].aFixer++; });
    return l.sort(function (x, y) { return x.jour < y.jour ? -1 : 1; });
  }
  function exauces(id) { return toutes(id).filter(function (m) { return m.exauce; }).sort(function (x, y) { return y.exauce - x.exauce; }); }
  function sansPrix(id) { return toutes(id).filter(function (m) { return m.g && !m.p && !m.exauce; }); }
  // un parent complète le vœu : c.p points, c.n nom, c.d symbole, c.jour date ou '' s'il n'y en a pas
  function fixer(id, i, c) {
    var e = etat(id), x = e.perso.filter(function (y) { return y.i === i && y.g && !y.fait; })[0], p = borne(c.p, 0), n = String(c.n === undefined && x ? x.n : c.n).replace(/\s+/g, ' ').trim().slice(0, 50); if (!x || !p || !n || c.jour && dodos(c.jour) === null) return false;
    var change = x.p !== p || c.jour !== undefined && (x.jour || '') !== c.jour; x.p = p; x.n = n; if (SYMBOLES.indexOf(c.d) >= 0) x.d = c.d; if (c.jour !== undefined) { x.jour = c.jour; if (!c.jour || x.o === 'noel' && !/-12-25$/.test(c.jour)) x.o = ''; if (/-12-25$/.test(c.jour)) x.o = 'noel'; } delete e.reglages[i];
    if (change) { sortir(e, i); e.nouvelles = e.nouvelles.filter(function (y) { return !(y.i === i && y.v === 'prix'); }); e.nouvelles.push({ i: i, n: n, p: p, oui: 1, v: 'prix', jour: x.jour || '' }); e.nouvelles = e.nouvelles.slice(-20); } return garder(id, e);
  }
  function impossible(id, i) { var e = etat(id), m = une(id, i); if (!m || !m.g || m.exauce) return false; oter(id, i); e = etat(id); e.nouvelles.push({ i: i, n: m.n, p: 0, oui: 0, v: 'non' }); return garder(id, e); }
  function etoiles(n) { return ETOILES.filter(function (x) { return n >= x; }).length; }
  // le mur : chaque réussite à l'escalade fait monter le personnage d'une prise ; dix prises, un sommet
  function mur(id) { var n = toutes(id).reduce(function (s, m) { return m.f === 'escalade' ? s + m.fois : s; }, 0), s = Math.floor(n / HAUT); return { fois: n, sommets: s, prise: n % HAUT, haut: HAUT }; }
  // les comptes de l'enfant : d'où viennent ses points, où ils sont partis
  function bilan(id) {
    var c = J.compte(id), vrai = 0, achats = 0, cautions = 0; c.lignes.forEach(function (x) { if (x.annulee || x.q === 'annule') return; if (x.v && x.p > 0) vrai += x.p; if (x.u === 'achat') achats -= x.p; if (x.u === 'caution') cautions -= x.p; });
    return { solde: c.solde, jeux: c.jeu, vrai: vrai, parents: c.plus - vrai, achats: achats, cautions: cautions, perdus: c.moins - achats - cautions + c.faute, lignes: c.lignes, juste: c.juste };
  }

  /* ---------- les dessins ---------- */
  // ceux de la maison, plus ce qui manque ici (carré de 100 sur 100)
  var CORPS = '<path d="M50 34 47 60" stroke="#e2543b" stroke-width="13"/><path d="M50 36 30 18M50 38 68 26" stroke="#f7cda6" stroke-width="6"/><path d="M47 62 30 72 34 88M48 62 64 74 60 88" stroke="#35507f" stroke-width="8"/>', PLUS = {
    sapin: '<path d="M43 78h14v15H43z" fill="#a5713f"/><path d="M50 10 74 40H63l17 20H68l16 20H16l16-20H20l17-20H26z" fill="#3fa66a"/><path d="M50 3l4 8 9 1-7 6 2 9-8-5-8 5 2-9-7-6 9-1z" fill="#ffc93c"/><circle cx="42" cy="46" r="4.5" fill="#e2543b"/><circle cx="60" cy="54" r="4.5" fill="#ffc93c"/><circle cx="38" cy="68" r="4.5" fill="#3b7dd8"/><circle cx="62" cy="72" r="4.5" fill="#e2543b"/>',
    vaisselle: '<path d="M10 52h80l-8 34H18z" fill="#cdd3d9"/><path d="M14 58h72l-2 9H16z" fill="#4aa3df" stroke="none"/><ellipse cx="38" cy="40" rx="21" ry="21" fill="#fff"/><ellipse cx="38" cy="40" rx="11" ry="11" fill="#d3ecfa"/><path d="M10 52h80" /><path d="M72 52V24q0-10-10-10" fill="none"/><circle cx="60" cy="48" r="7" fill="#fff"/><circle cx="72" cy="44" r="5" fill="#fff"/><circle cx="80" cy="50" r="5" fill="#fff"/>',
    grimpeur: '<path d="M4 6h92v88H4z" fill="#d8c3a5"/><g stroke="none"><ellipse cx="28" cy="16" rx="8" ry="6" fill="#63bd77"/><ellipse cx="71" cy="24" rx="8" ry="6" fill="#ffc94d"/><ellipse cx="33" cy="91" rx="9" ry="5" fill="#4aa3df"/><ellipse cx="62" cy="91" rx="9" ry="5" fill="#9c83d6"/><ellipse cx="86" cy="58" rx="6" ry="6" fill="#ef6351"/><ellipse cx="14" cy="48" rx="6" ry="6" fill="#f8a9bd"/></g><g fill="none">' + CORPS + '</g><circle cx="51" cy="26" r="10" fill="#4aa3df"/><path d="M47 62V6" fill="none" stroke="#c4432f"/>',
    sommet: '<path d="M4 92 40 26 58 56 68 42 96 92z" fill="#8d97a3"/><path d="M40 26 28 48l8-4 6 6 7-8z" fill="#fff"/><path d="M40 28V6" fill="none"/><path d="M40 7h22l-6 7 6 7H40z" fill="#ef6351"/>',
    prises: '<path d="M6 6h88v88H6z" fill="#e8d5b7"/><g><path d="M20 20q12-10 20 2t-8 14-16-4 4-12z" fill="#ef6351"/><path d="M62 16q16-4 18 8t-14 12-14-8 10-12z" fill="#ef6351"/><path d="M42 48q14-6 18 6t-12 14-16-6 10-14z" fill="#ef6351"/><path d="M18 70q10-6 14 4t-8 12-12-4 6-12z" fill="#4aa3df"/><path d="M70 64q12-4 14 6t-10 12-12-6 8-12z" fill="#63bd77"/></g>',
    bloc: '<path d="M8 78 18 34 46 14 78 26 90 78z" fill="#dba86c"/><path d="M4 78h92v14H4z" fill="#4aa3df"/><g><circle cx="34" cy="42" r="7" fill="#ffc94d"/><circle cx="58" cy="34" r="6" fill="#ef6351"/><circle cx="50" cy="60" r="7" fill="#63bd77"/><circle cx="72" cy="58" r="6" fill="#9c83d6"/></g>',
    corde: '<g fill="none" stroke-width="15"><path d="M50 6v14M50 80v14"/><ellipse cx="50" cy="50" rx="30" ry="28"/></g><g fill="none" stroke="#9c83d6" stroke-width="9"><path d="M50 6v14M50 80v14"/><ellipse cx="50" cy="50" rx="30" ry="28"/></g><path d="M36 42h28v16H36z" fill="#ffc94d"/>',
    baudrier: '<path d="M16 26h68v15H16z" fill="#ef6351"/><path d="M42 23h16v21H42z" fill="#cdd3d9"/><path d="M50 44v16M26 41 34 62M74 41 66 62" fill="none"/><path d="M12 62q19-10 36 0v20q-18 10-36 0zM52 62q19-10 36 0v20q-18 10-36 0z" fill="#4aa3df"/><path d="M20 70q11-5 20 0v5q-10 5-20 0zM60 70q11-5 20 0v5q-10 5-20 0z" fill="#fff8ec"/>',
    bravo: '<path d="M30 92V56l-10-20q-3-8 4-9t10 8l6 12V16q0-7 6-7t6 7v24-28q0-7 6-7t6 7v28-22q0-7 6-7t6 7v44q0 18-14 30z" fill="#f7cda6"/><path d="M84 12l8-6M88 26h9M82 4l3-4" fill="none" stroke="#ffc94d"/>',
    raconte: '<path d="M12 12h76q6 0 6 6v44q0 6-6 6H52L32 88V68H12q-6 0-6-6V18q0-6 6-6z" fill="#fff"/><circle cx="36" cy="32" r="4.500" fill="#3a2e39" stroke="none"/><circle cx="64" cy="32" r="4.500" fill="#3a2e39" stroke="none"/><path d="M32 42h36q-3 17-18 17T32 42z" fill="#ef6351"/>',
    etoile: '<path d="M50 8 62 37 93 39 69 59 77 90 50 73 23 90 31 59 7 39 38 37z" fill="#ffc94d"/>' };
  function dessin(d) { return PLUS[d] ? '<svg viewBox="0 0 100 100" aria-hidden="true" stroke="#3a2e39" stroke-width="3" stroke-linecap="round" stroke-linejoin="round">' + PLUS[d] + '</svg>' : window.Dessins && window.Dessins.G[d] ? window.Dessins.un(d) : dessin('etoile'); }
  // les missions que l'écran peut accompagner pas à pas (jeu-maison/vrai.js : même identifiant)
  var GUIDE = ['dents', 'lit', 'ranger', 'table', 'debarrasser', 'vaisselle', 'plier', 'etendre', 'habits', 'cartable', 'plantes', 'balai'];
  window.Missions = { GUIDE: GUIDE, FAMILLES: FAMILLES, LISTE: L, PLUS: PLUS, ETOILES: ETOILES, RYTHMES: RYTHMES, rendezvous: rendezvous, toutes: toutes, une: une, liste: liste, attente: attente, libre: libre, demander: demander, essayer: essayer, resteRaconter: resteRaconter, RACONTER_JOUR: RACONTER_JOUR, retirer: retirer, valider: valider, refuser: refuser, corriger: corriger, nouvelles: nouvelles,
    regler: regler, ajouter: ajouter, oter: oter, viser: viser, voeu: voeu, voeux: voeux, calendrier: calendrier, exauces: exauces, sansPrix: sansPrix, fixer: fixer, impossible: impossible, VOEUX: VOEUX, SYMBOLES: SYMBOLES, dodos: dodos, noel: noel, demain: demain, VOEUX_MAX: VOEUX_MAX, etoiles: etoiles, mur: mur, bilan: bilan, dessin: dessin };
})();
