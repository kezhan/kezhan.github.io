// Le combat : deux personnages face à face, jamais un astre contre un animal (l'auteur, 26/12/2026 : « le combat, c'est toujours entre les
// personnages […] l'énergie, les pouvoirs […] des combinaisons intéressantes […] conseiller des cartes, comme dans la vraie vie »).
//   1. Je prépare mon personnage : une énergie et trois cartes. Un conseil dit ce qui manque, et pourquoi (equipement.js).
//   2. À mon tour : une question (elle frappe et donne de l'énergie), ou une combinaison de cartes. Son calcul en chaîne EST la question :
//      (350 + 300) × 2 frappe plus fort que 350 × 2 + 300. L'ordre compte.
//   3. L'adversaire frappe avec un nombre. Je me défends : une question (la moitié en moins), ou une carte de défense et son calcul.
//   4. Une erreur est expliquée, puis revient : c'est la revanche. Même battu, on gagne son paquet en réparant ses erreurs.
(function () {
  'use strict';
  const A = window.Album, E = window.Equipement, zone = A.un('.jeu'), REPARER = 5, ENFANTS = ['lina', 'tom', 'mei', 'sami'], SANS3D = /[?&]plat/.test(location.search);
  let bilan = [], erreurs = [], dejaPosees = [], tour = 0, partie = 0, moi, lui, kit = null, place = 'perso', scenes = [];

  const petit = () => A.age() === '4', attendre = ms => new Promise(ok => setTimeout(ok, ms)), etoiles = c => (A.lire().cartes[c.id] || {}).e || 0;
  const miennes = () => A.persos.filter(c => A.lire().cartes[c.id]);
  // la figurine d'un personnage ; pour « moi », l'enfant choisit la sienne
  const figure = c => c.id === 'moi' ? (ENFANTS.includes(kit && kit.allure) ? kit.allure : 'lina') : c.id;
  const tete = c => '../joueurs/heros/' + figure(c) + '.webp', dessin = c => c.id === 'moi' || E.gens(true).some(g => g.id === c.id) ? tete(c) : 'images/' + A.image(c) + '.webp', image = c => '<img src="' + dessin(c) + '" alt="" draggable="false">';

  // ---- la préparation
  const garder = () => { const a = A.lire(); a.kit = kit; A.ecrire(a); };
  function preparer() {
    partie++; fermer3D(); const g = E.gens(), n = E.energies(), o = E.outils(), k = A.lire().kit || {}, ids = l => l.map(c => c.id);
    kit = { perso: ids(g).includes(k.perso) ? k.perso : g.length > 1 ? g[1].id : 'moi', energie: ids(n).includes(k.energie) ? k.energie : null, cartes: (Array.isArray(k.cartes) ? k.cartes : []).filter((x, i, l) => ids(o).includes(x) && l.indexOf(x) === i).slice(0, E.PLACES), allure: ENFANTS.includes(k.allure) ? k.allure : 'lina' };
    if (petit() || (!kit.energie && !kit.cartes.length && !k.perso)) Object.assign(kit, E.completer(kit)); place = 'perso'; montrer();
  }
  const texteCarte = c => { const x = E.effet(kit, c.id), p = E.pourquoi(c); return { effet: E.court(x), cout: E.cout(kit, c.id), pourquoi: p }; };
  function montrer() {
    const P = E.carte(kit.perso), en = kit.energie && E.carte(kit.energie), b = E.bilan(kit), m = E.meilleure(kit, E.PLEIN), c = E.conseil(kit), mieux = c.carte && E.carte(c.carte);
    const slot = (cle, carte, nom, bas) => '<button type="button" class="place' + (carte ? ' pleine f-' + carte.famille : '') + '" data-place="' + cle + '" aria-pressed="' + (place === cle) + '">' + (carte ? image(carte) : '<span class="vide">+</span>') + '<b>' + A.echappe(carte ? carte.nom : nom) + '</b><small>' + (bas || '&nbsp;') + '</small></button>';
    const cartes = Array.from({ length: E.PLACES }, (_, i) => { const id = kit.cartes[i], x = id && E.carte(id), t = x && texteCarte(x); return slot('c' + i, x, 'Une carte', t && t.effet); }).join('');
    const liste = place === 'perso' ? E.gens() : place === 'energie' ? E.energies().sort((x, y) => E.noteEnergie(kit, y) - E.noteEnergie(kit, x)) : E.triees({ perso: kit.perso, energie: kit.energie, cartes: kit.cartes.filter((x, i) => 'c' + i !== place) });
    const choix = liste.map(x => {
      const pris = kit.perso === x.id || kit.energie === x.id || kit.cartes.includes(x.id), d = E.duo(place === 'perso' ? { perso: x.id, energie: kit.energie, cartes: kit.cartes } : place === 'energie' ? { perso: kit.perso, energie: x.id, cartes: kit.cartes } : kit, x.id), t = place[0] === 'c' ? texteCarte(x) : null;
      return '<button type="button" class="choix-carte f-' + (x.famille || 'outil') + '" data-id="' + x.id + '" aria-pressed="' + pris + '">' + image(x) + '<b>' + A.echappe(x.nom) + '</b><small>' + (t ? t.effet : place === 'perso' ? A.nombre(x.pv) + ' PV' : 'énergie') + '</small>' + (d ? '<em>Duo</em>' : '') + '</button>';
    }).join('') || '<p class="rien">Pas encore de carte ici : ouvre des paquets pour en gagner.</p>';
    const allures = place === 'perso' && kit.perso === 'moi' ? '<div class="allures" role="group" aria-label="Ta figurine">' + ENFANTS.map(x => '<button type="button" data-allure="' + x + '" aria-pressed="' + (x === kit.allure) + '" aria-label="Figurine ' + (ENFANTS.indexOf(x) + 1) + '"><img src="../joueurs/heros/' + x + '.webp" alt=""></button>').join('') + '</div>' : '';
    const d = E.duos(kit)[0];
    zone.innerHTML = '<div class="prepa"><div class="places">' + slot('perso', P, 'Qui ?', A.nombre(E.vie(kit, etoiles(P))) + ' PV') + slot('energie', en, 'Une énergie', en ? 'énergie' : '') + cartes + '</div>' +
      (petit() ? '' : '<div class="avis"><p class="conseil"><b>' + A.echappe(c.texte) + '</b>' + (mieux ? ' <button type="button" class="ajoute">Mettre ' + A.echappe(mieux.nom) + '</button>' : '') + '</p><ul class="points-kit">' + b.map(x => '<li class="' + (x.ok ? 'ok' : '') + '">' + x.nom + '</li>').join('') + '</ul><p class="frappe">Ta plus belle frappe : <b>' + A.nombre(m.force) + '</b>' + (d ? ' <span class="lien-duo">Duo : ' + A.echappe(d[2]) + '</span>' : '') + '</p></div>') + allures +
      '<div class="rang-choix">' + choix + '</div><div class="pied">' + (petit() ? '' : '<button type="button" class="gros auto">Conseille-moi</button>') + '<button type="button" class="gros or lancer">Au combat !</button></div></div>';
    A.un('.prepa', zone).onclick = e => {
      const q = e.target.closest('button'); if (!q) return; const s = A.un('.rang-choix', zone).scrollTop;
      if (q.dataset.place) place = q.dataset.place;
      else if (q.dataset.allure) kit.allure = q.dataset.allure;
      else if (q.dataset.id) poser(q.dataset.id);
      else if (q.classList.contains('ajoute')) { if (c.place === 'energie') kit.energie = c.carte; else if (kit.cartes.length < E.PLACES) kit.cartes.push(c.carte); else { const r = kit.cartes.map(x => E.role(E.effet(kit, x))), k = r.findIndex((x, i) => r.indexOf(x) !== i); kit.cartes[k < 0 ? E.PLACES - 1 : k] = c.carte; } }
      else if (q.classList.contains('auto')) { const x = E.completer({ perso: kit.perso, energie: null, cartes: [] }); kit.energie = x.energie; kit.cartes = x.cartes; }
      else return combattre();
      garder(); montrer(); if (q.dataset.id) A.un('.rang-choix', zone).scrollTop = s;
    };
  }
  function poser(id) {      // toucher une carte posée l'enlève
    if (place === 'perso') kit.perso = id; else if (place === 'energie') kit.energie = kit.energie === id ? null : id;
    else { const i = +place[1], k = kit.cartes.indexOf(id); if (k >= 0) kit.cartes.splice(k, 1); else if (i < kit.cartes.length) kit.cartes[i] = id; else kit.cartes.push(id); if (k < 0 && kit.cartes.length < E.PLACES) place = 'c' + kit.cartes.length; }
  }

  // ---- la scène : deux figurines qui bougent ; sans 3D, leur portrait
  function fermer3D() { scenes.forEach(x => x && x.fermer()); scenes = []; }
  function camp(x, qui) {
    return '<div class="combattant" data-camp="' + qui + '"><div class="portrait"><img src="' + tete(x.c) + '" alt=""><span class="coup"></span></div><b class="nom">' + A.echappe(x.c.nom) + '</b><div class="vie"><i style="width:' + (100 * x.pv / x.max) + '%"></i></div><p class="chiffres"><span class="pv-reste">' + A.nombre(x.pv) + ' PV</span><span class="energie" aria-label="Énergie">' + eclairs(x) + '</span></p></div>';
  }
  const eclairs = x => Array.from({ length: E.PLEIN }, (_, i) => '<i class="' + (i < x.en ? 'on' : '') + '"></i>').join('');
  function arene() {
    fermer3D(); zone.innerHTML = '<div class="arene heros">' + camp(moi, 'moi') + '<div class="panneau"></div>' + camp(lui, 'lui') + '</div>';
    if (!SANS3D) { const ici = partie; import('../joueurs/heros3d.js').then(async M => { for (const [i, x, qui, a] of [[0, moi, 'moi', 0.55], [1, lui, 'lui', -0.55]]) { const d = A.un('[data-camp="' + qui + '"] .portrait', zone); if (!d || ici !== partie) return; const v = await M.portrait(d, figure(x.c), { angle: a }); if (ici !== partie) return v.fermer(); d.classList.add('vivant'); scenes[i] = v; } }).catch(() => {}); }
    return A.un('.panneau', zone);
  }
  const joue = (qui, geste, joie, reste) => { const v = scenes[qui === 'moi' ? 0 : 1]; if (v) { v.geste(geste, 1.3, reste); if (joie != null) { v.sourire(joie); if (!reste) setTimeout(() => v.sourire(0), 1500); } } };
  function changerPV(x, qui, pv, texte) {
    const avant = x.pv; x.pv = Math.max(0, Math.min(x.max, Math.round(pv))); const d = A.un('[data-camp="' + qui + '"]', zone); if (!d) return; const coup = A.un('.coup', d);
    A.un('.vie i', d).style.width = (100 * x.pv / x.max) + '%'; A.un('.vie i', d).classList.toggle('bas', x.pv < x.max / 3); A.un('.pv-reste', d).textContent = A.nombre(x.pv) + ' PV';
    coup.textContent = texte; coup.classList.remove('va'); d.classList.remove('touche'); void d.offsetWidth; coup.classList.add('va'); if (x.pv < avant) { d.classList.add('touche'); joue(qui, 'Hit_A'); }
  }
  function donner(x, qui, n) { x.en = Math.max(0, Math.min(E.PLEIN, x.en + n)); const d = A.un('[data-camp="' + qui + '"] .energie', zone); if (d) d.innerHTML = eclairs(x); }
  async function dire(p, titre, texte, ms, cartes) {
    p.innerHTML = '<div class="message">' + (cartes && cartes.length ? '<p class="jouees">' + cartes.map(id => image(E.carte(id))).join('') + '</p>' : '') + '<p class="grand">' + A.echappe(titre) + '</p>' + (texte ? '<p>' + A.echappe(texte) + '</p>' : '') + '</div>'; await attendre(ms || 1500);
  }
  const suite = p => new Promise(ok => { const b = document.createElement('button'); b.type = 'button'; b.className = 'gros suite'; b.textContent = 'Suite'; b.onclick = ok; A.un('.message', p).append(b); });

  // ---- les calculs : une combinaison est une chaîne, de gauche à droite
  function ecrireChaine(base, l) { let t = A.nombre(base), somme = false; l.forEach(x => { if (x.plus) { t += ' + ' + A.nombre(x.plus); somme = true; } else { t = (somme ? '(' + t + ')' : t) + ' × ' + x.fois; somme = false; } }); return t; }
  function trois(juste, l) {      // les erreurs vraisemblables d'abord : oublier une étape, se tromper d'un cran
    const f = l.filter(x => x > 0 && x !== juste), pas = juste >= 1000 ? 100 : 50; [juste + pas, juste - pas, juste + 2 * pas, juste - 2 * pas].forEach(x => { if (x > 0) f.push(x); }); return f.filter((x, i) => f.indexOf(x) === i).slice(0, 3).map(A.nombre);
  }
  function questionChaine(base, l, titre) {
    const juste = E.enchainer(base, l), autre = E.ordres(l).map(o => E.enchainer(base, o)); return { titre, texte: ecrireChaine(base, l) + ' = ?', bonne: A.nombre(juste), fausses: trois(juste, autre.concat(l.length > 1 ? [E.enchainer(base, l.slice(0, -1))] : [])), apres: etapes(base, l) };
  }
  const etapes = (base, l) => { let n = base; return l.map(x => { const a = n; n = x.plus ? n + x.plus : n * x.fois; return A.nombre(a) + (x.plus ? ' + ' + A.nombre(x.plus) : ' × ' + x.fois) + ' = ' + A.nombre(n); }).join(', puis ') + '.'; };
  function questionDefense(n, x, nom) {
    if (x.bouclier) { const j = Math.max(0, n - x.bouclier); return { titre: nom, texte: A.nombre(n) + ' − ' + A.nombre(x.bouclier) + ' = ?' + (n < x.bouclier ? ' (jamais moins que 0)' : ''), bonne: A.nombre(j), fausses: trois(j || 1, [n + x.bouclier]).filter(y => y !== A.nombre(j)), apres: 'Il te reste ' + A.nombre(j) + ' à encaisser.', reste: j }; }
    if (x.annule) return { titre: nom, texte: A.nombre(n) + ' × 0 = ?', bonne: '0', fausses: [A.nombre(n), '1', A.nombre(n / 2)], apres: 'Zéro fois quelque chose, il n’y a plus rien !', reste: 0 };
    const j = Math.round(n / 2); return { titre: nom, texte: 'La moitié de ' + A.nombre(n) + ' = ?', bonne: A.nombre(j), fausses: trois(j, [n * 2]), apres: A.nombre(j) + ' + ' + A.nombre(j) + ' = ' + A.nombre(2 * j) + '.', reste: j };
  }

  // ---- ce que l'enfant travaille : chaque réponse est notée pour le bilan, chaque erreur revient
  function retenir(titre, juste, refaire) {
    if (titre && !bilan.some(b => b.titre === titre)) bilan.push({ titre, juste }); else if (!juste) bilan.forEach(b => { if (b.titre === titre) b.juste = false; });
    if (!juste) erreurs.push({ titre, refaire, tour });
  }
  const notion = q => (notionDe(q.notion) || {}).titre || '';
  // la même idée avec d'autres nombres quand c'est un calcul, la même question sinon
  const autrement = q => { const n = notionDe(q.notion), x = n && n.generateur ? questionPour(n, 'massive') : null; return x && !estVraiFaux(x) ? x : q; };
  async function moteur(p, q, o) {
    const r = await Question.poser(p, q, o);
    retenir(notion(q), r.juste, z => Question.poser(z, autrement(q), { titre: 'Revanche', mecanique: 'massive', choisie: true }));
    return r;
  }
  // une question écrite ici : { titre, texte, bonne, fausses, apres }. Après une erreur, on lit pourquoi avant de continuer.
  function demander(p, o) {
    return new Promise(ok => {
      const l = A.melange([o.bonne].concat(o.fausses));
      p.innerHTML = '<div class="q-boite"><div class="q-ligne"><span class="q-titre">' + A.echappe(o.titre) + '</span><button type="button" class="rond ecoute" aria-label="Écouter la question">🔊</button></div><p class="q-enonce">' + A.echappe(o.texte) + '</p><div class="q-reponses n' + l.length + '">' +
        l.map((x, k) => '<button type="button" class="q-rep" data-k="' + k + '"' + (x === o.bonne ? ' data-ok="1"' : '') + '><span class="q-mot' + (l.some(y => y.length > 9) ? ' phrase' : '') + '">' + A.echappe(x) + '</span></button>').join('') + '</div><div class="q-apres"></div></div>';
      Question.enCours = o;
      p.onclick = e => {
        if (e.target.closest('.ecoute')) return A.dire(o.texte + ' ' + l.join(', ou ') + ' ?');
        const b = e.target.closest('.q-rep'); if (!b || b.disabled) return;
        const juste = !!b.dataset.ok; A.son(juste); if (juste) Joueurs.points(2);
        A.tous('.q-rep', p).forEach(x => { x.disabled = true; if (x.dataset.ok) x.classList.add('juste'); else if (x === b) x.classList.add('faux'); });
        const fin = () => { p.onclick = null; if (window.speechSynthesis) speechSynthesis.cancel(); ok({ juste }); };
        A.un('.q-apres', p).innerHTML = '<p><b' + (juste ? '>Oui ! ' : ' class="non">Pas tout à fait. ') + '</b>' + A.echappe(o.apres || '') + '</p><button type="button" class="gros suite">Suite</button>'; A.un('.suite', p).onclick = fin;
      };
    });
  }
  // l'attaque d'une carte, c'est ce qu'on sait d'elle : le calcul d'une personne (avec d'autres nombres à chaque fois), le secret d'un animal ou d'un astre
  function savoirDeCarte(c) {
    const cas = c.gagne && c.gagne.split(':')[1], X = cas && window.Exercices[cas];
    if (X && dejaPosees.indexOf(c.id) < 0) { dejaPosees.push(c.id); return { nom: 'L’idée ' + (/^[AEIOUÉ]/.test(c.nom) ? 'd’' : 'de ') + c.nom, faire: () => { const q = X(); return { texte: q[0], bonne: q[1], fausses: [q[2], q[3]].filter(Boolean), apres: 'La bonne réponse est ' + q[1] + '.' }; } }; }
    // la réponse ne doit pas être écrite sur les cartes en jeu : sinon on interroge une autre carte de l'album
    const vus = (moi.c.nom + ' ' + lui.c.nom).toLowerCase(), cache = x => dejaPosees.indexOf(x.id + '?') < 0 && !x.nom.toLowerCase().split(/[\s']+/).some(m => m.length > 3 && x.question.bonne.toLowerCase().includes(m) && vus.includes(m));
    const x = [c].concat(A.melange(miennes()), [lui.c]).filter(x => x.question).filter(cache)[0]; if (!x) return null;
    dejaPosees.push(x.id + '?'); return { nom: x.nom, faire: () => ({ texte: x.question.q, bonne: x.question.bonne, fausses: x.question.fausses, apres: x.question.bonne.replace(/[.]$/, '') + '. ' + (x.etage && x.decrit ? x.decrit : x.fait) }) };
  }
  // la défense : l'adversaire affirme quelque chose, souvent faux. Trouver son erreur, puis la corriger.
  async function defendre(p) {
    const q = tirer(Savoir.matiereSuivante(), A.age() === '4' ? 'bouclier' : 'rapide');
    if (A.age() === '4' || estVraiFaux(q) || !(q.distracteurs || []).length) return moteur(p, q, { titre: 'Défends-toi', mecanique: 'bouclier' });
    const faux = A.melange(q.distracteurs)[0], vrai = Math.random() < 0.35, dit = vrai ? q.reponse : faux;
    const avis = await new Promise(ok => {
      p.innerHTML = '<div class="q-boite"><div class="q-ligne"><span class="q-titre">' + A.echappe(lui.c.nom) + ' affirme :</span><button type="button" class="rond ecoute" aria-label="Écouter la question">🔊</button></div><p class="q-enonce">' + A.echappe(q.question) + '</p><div class="q-image"></div><p class="robot-dit"><img src="' + tete(lui.c) + '" alt=""><span class="bulle"></span></p><div class="q-reponses n2"><button type="button" class="q-rep" data-avis="1"><span class="q-mot">C’est vrai</span></button><button type="button" class="q-rep" data-avis=""><span class="q-mot">C’est faux</span></button></div></div>';
      const d = dessinVisuel(q); if (d) A.un('.q-image', p).append(d); else A.un('.q-image', p).remove();
      A.un('.bulle', p).append(contenuReponse(dit, q, false).contenu); Question.enCours = { robot: vrai, q };
      p.onclick = e => { if (e.target.closest('.ecoute')) return A.dire(q.dire || q.question); const b = e.target.closest('[data-avis]'); if (b) { p.onclick = null; ok(!!b.dataset.avis); } };
    });
    const revoir = z => Question.poser(z, autrement(q), { titre: 'Revanche', mecanique: 'massive', choisie: true });
    if (!vrai && !avis) return moteur(p, Object.assign({}, q, { distracteurs: q.distracteurs.filter(x => x !== faux).length ? q.distracteurs.filter(x => x !== faux) : q.distracteurs }), { titre: 'Alors, corrige !', mecanique: 'bouclier', choisie: true });
    const juste = vrai === avis; A.son(juste); if (juste) Joueurs.points(2); retenir(notion(q), juste, revoir);
    await new Promise(ok => {
      p.innerHTML = '<div class="message"><p class="grand">' + (juste ? 'Oui, c’est vrai !' : vrai ? 'Cette fois, c’était vrai' : 'Raté : c’était faux !') + '</p><p>' + A.echappe(q.question) + '</p><p class="robot-dit"><span class="bulle bonne"></span></p>' + (juste ? '' : '<p>' + A.echappe(q.explication || '') + '</p>') + '<p><button type="button" class="gros suite">Suite</button></p></div>';
      A.un('.bulle', p).append(contenuReponse(q.reponse, q, false).contenu); A.un('.suite', p).onclick = ok;
    });
    return { juste };
  }
  // ---- mon tour : une question, ou une combinaison
  function choisir(p) {
    let l = []; const base = moi.force, attaques = moi.e.cartes.filter(id => E.role(E.effet(moi.e, id)) !== 'defense'), savoir = petit() ? null : savoirDeCarte(moi.c), prix = () => l.reduce((s, id) => s + E.cout(moi.e, id), 0), rev = erreurs.some(x => x.tour < tour);
    return new Promise(ok => {
      const voir = () => {
        const fx = l.map(id => E.effet(moi.e, id)), pret = attaques.filter(id => E.cout(moi.e, id) <= moi.en);
        p.innerHTML = '<div class="coups"><h2>À toi !</h2>' + (l.length ? '<p class="chaine">' + A.echappe(petit() ? l.map(id => E.carte(id).nom).join(' et ') : ecrireChaine(base, fx)) + '</p><div class="deux"><button type="button" class="coup-forte" data-fait="combiner">Lancer !</button><button type="button" class="coup-annule" data-fait="annuler">Changer</button></div>'
          : (rev ? '<button type="button" class="coup-revanche" data-fait="revanche"><span>Revanche</span><small>' + (moi.gain) + ' énergie et ' + A.nombre(Math.round(base * 1.5)) + ' dégâts</small></button>' : '<button type="button" class="coup-rapide" data-fait="question"><span>Une question</span><small>+' + moi.gain + ' énergie et ' + A.nombre(base) + ' dégâts</small></button>') +
            (savoir ? '<button type="button" class="coup-forte" data-fait="savoir"><span>' + A.echappe(moi.c.id === 'moi' ? 'Ce que je sais des cartes' : savoir.nom.indexOf('L’idée') ? 'Ce que je sais : ' + savoir.nom : savoir.nom) + '</span><small>+' + moi.gain + ' énergie et ' + A.nombre(base) + ' dégâts</small></button>' : '')) +
          (attaques.length ? '<p class="aide-main">' + (l.length ? 'Ajoute une carte, ou lance.' : pret.length ? 'Ou combine tes cartes :' : 'Réponds pour gagner l’énergie de tes cartes.') + '</p><div class="main">' + attaques.map(id => { const c = E.carte(id), i = l.indexOf(id), cher = E.cout(moi.e, id); return '<button type="button" data-carte="' + id + '" aria-pressed="' + (i >= 0) + '"' + (i < 0 && prix() + cher > moi.en ? ' disabled' : '') + '>' + image(c) + '<b>' + A.echappe(E.court(E.effet(moi.e, id))) + '</b><small>' + A.echappe(c.nom) + '</small><span class="cher">' + '<i class="on"></i>'.repeat(cher) + '</span></button>'; }).join('') + '</div>' : '') + '</div>';
      };
      voir();
      p.onclick = e => { const b = e.target.closest('button'); if (!b || b.disabled) return; const id = b.dataset.carte, f = b.dataset.fait; if (id) { const i = l.indexOf(id); if (i >= 0) l.splice(i, 1); else l.push(id); return voir(); } if (f === 'annuler') { l = []; return voir(); } p.onclick = null; ok({ fait: f, cartes: l, savoir }); };
    });
  }
  async function poserSavoir(p, s) { const pose = (z, t) => demander(z, Object.assign({ titre: t }, s.faire())), r = await pose(p, s.nom); retenir(s.nom, r.juste, z => pose(z, 'Revanche')); return r; }
  // la combinaison : son calcul, puis la frappe ; et, si un autre ordre frappait plus fort, on le dit
  async function combiner(p, l) {
    const fx = l.map(id => E.effet(moi.e, id)), force = E.enchainer(moi.force, fx); donner(moi, 'moi', -l.reduce((s, id) => s + E.cout(moi.e, id), 0));
    const d = l.map(id => E.duo(moi.e, id)).filter(Boolean)[0]; let juste = true;
    if (!petit()) { const t = fx.some(x => x.fois) && fx.some(x => x.plus) ? 'Un calcul en deux étapes' : fx.some(x => x.fois) ? 'Multiplier un grand nombre' : 'Additionner des centaines'; juste = (await demander(p, questionChaine(moi.force, fx, 'Combien frappes-tu ?'))).juste; retenir(t, juste, z => demander(z, questionChaine(100 * (2 + A.hasard(3)), fx, 'Revanche'))); }
    const n = juste ? force : moi.force; joue('moi', 'Ranged_Magic_Shoot', 1); changerPV(lui, 'lui', lui.pv - n, '−' + A.nombre(n)); const m = Math.max.apply(null, E.ordres(fx).map(o => E.enchainer(moi.force, o)));
    await dire(p, l.map(id => E.carte(id).nom).join(' + ') + ' !', juste && m > force ? '' : d ? d.texte : juste ? '' : 'Le calcul était faux : seul ' + moi.c.nom + ' frappe.', d ? 2600 : 1500, l);
    if (juste && m > force && !petit()) { p.innerHTML = '<div class="message"><p>Dans un autre ordre, les mêmes cartes frappaient plus fort :</p><p class="grand">' + A.echappe(ecrireChaine(moi.force, E.ordres(fx).find(o => E.enchainer(moi.force, o) === m))) + ' = ' + A.nombre(m) + '</p></div>'; await suite(p); }
  }
  // ---- son tour
  async function riposte(p) {
    donner(lui, 'lui', lui.gain); const m = lui.pv > 0 && Math.random() < 0.6 ? E.meilleure(lui.e, Math.min(lui.en, 4)) : { force: lui.force, cartes: [] }, n = Math.min(m.force, Math.round(moi.max / 400) * 100); donner(lui, 'lui', -m.cartes.reduce((s, id) => s + E.cout(lui.e, id), 0));
    joue('lui', 'Ranged_Magic_Spellcasting'); await dire(p, lui.c.nom + ' frappe : ' + A.nombre(n), m.cartes.length ? 'Avec ' + m.cartes.map(id => E.carte(id).nom).join(' et ') + '.' : lui.c.attaque + ' !', 1900, m.cartes); if (!p.isConnected) return;
    const l = moi.e.cartes.filter(id => E.role(E.effet(moi.e, id)) === 'defense' && E.cout(moi.e, id) <= moi.en); let id = null;
    if (l.length) id = await new Promise(ok => {
      p.innerHTML = '<div class="coups"><h2>' + A.nombre(n) + ' arrivent !</h2><button type="button" class="coup-rapide" data-carte=""><span>Une question</span><small>juste : la moitié seulement</small></button><div class="main">' + l.map(x => '<button type="button" data-carte="' + x + '">' + image(E.carte(x)) + '<b>' + A.echappe(E.court(E.effet(moi.e, x))) + '</b><small>' + A.echappe(E.carte(x).nom) + '</small><span class="cher">' + '<i class="on"></i>'.repeat(E.cout(moi.e, x)) + '</span></button>').join('') + '</div></div>';
      p.onclick = e => { const b = e.target.closest('button'); if (b) { p.onclick = null; ok(b.dataset.carte || null); } };
    });
    let reste = n, soin = 0;
    if (id) {
      const x = E.effet(moi.e, id), c = E.carte(id); donner(moi, 'moi', -E.cout(moi.e, id));
      if (x.esquive) reste = 0; else if (x.soin) soin = x.soin; else { const q = questionDefense(n, x, c.nom), juste = petit() || (await demander(p, q)).juste; if (!petit()) retenir(x.bouclier ? 'Soustraire des centaines' : x.annule ? 'Multiplier par zéro' : 'La moitié d’un nombre', juste, z => demander(z, Object.assign(questionDefense(100 * (4 + 2 * A.hasard(4)), x, c.nom), { titre: 'Revanche' }))); if (juste) reste = q.reste; }
      joue('moi', x.esquive ? 'Dodge_Backward' : 'Melee_Block_Hit'); if (soin) changerPV(moi, 'moi', moi.pv + soin, '+' + A.nombre(soin)); if (E.pourquoi(c) || x.esquive) await dire(p, c.nom + ' !', E.pourquoi(c), 1400, [id]);
    } else { const r = await defendre(p); if (!p.isConnected) return; if (r.juste) { reste = Math.round(n / 2 / 50) * 50; donner(moi, 'moi', 1); joue('moi', 'Melee_Block_Hit'); } }
    if (!p.isConnected) return; if (reste) changerPV(moi, 'moi', moi.pv - reste, '−' + A.nombre(reste)); await dire(p, !reste ? 'Rien du tout !' : reste < n ? 'Bien défendu !' : 'Touché !', !reste ? '' : reste < n ? 'Tu n’en prends que ' + A.nombre(reste) + '.' : '', 1300);
  }

  // l'adversaire : un autre personnage, de vie proche, équipé d'autant de cartes que moi
  function adversaire() {
    const l = E.gens(true).filter(c => c.id !== 'moi' && c.id !== moi.c.id).sort((a, b) => Math.abs(a.pv - moi.c.pv) - Math.abs(b.pv - moi.c.pv)), c = l[A.hasard(6)], x = E.energies(true), e = { perso: c.id, energie: moi.e.energie ? x[A.hasard(x.length)].id : null, cartes: [] };
    return combattant(c, moi.e.cartes.length ? E.completer(e, true, moi.e.cartes.length) : e, 0);
  }
  function combattant(c, e, et) { const v = Math.round(E.vie(e, et) * (petit() ? 0.6 : 0.8) / 100) * 100; return { c, e, pv: v, max: v, force: E.force(c), en: e.energie ? 3 : 1, gain: e.energie ? 2 : 1 }; }

  async function combattre() {
    const ici = ++partie, vivant = () => ici === partie; garder(); zone.innerHTML = '<p class="fin">Les personnages arrivent…</p>'; await Question.attendre(zone); if (!vivant()) return;
    const P = E.carte(kit.perso); moi = combattant(P, { perso: kit.perso, energie: kit.energie, cartes: kit.cartes.slice() }, etoiles(P)); lui = adversaire(); bilan = []; erreurs = []; dejaPosees = []; tour = 0; const p = arene();
    await dire(p, moi.c.nom + ' contre ' + lui.c.nom, '', 1700);
    while (vivant()) {
      tour++; const x = await choisir(p); if (!vivant()) return;
      if (x.fait === 'combiner') await combiner(p, x.cartes);
      else {
        let r, k = 1; if (x.fait === 'revanche') { const z = erreurs.splice(erreurs.findIndex(y => y.tour < tour), 1)[0]; r = await z.refaire(p); k = 1.5; if (r.juste) reparer(z.titre); else { z.tour = tour; erreurs.push(z); } }
        else if (x.fait === 'savoir') r = await poserSavoir(p, x.savoir); else r = await moteur(p, tirer(Savoir.matiereSuivante(), 'rapide'), { titre: moi.c.attaque, mecanique: 'rapide' });
        if (!vivant()) return;
        if (r.juste) { const n = Math.round(moi.force * k * (petit() ? 1.6 : 1) / 50) * 50; donner(moi, 'moi', moi.gain); joue('moi', 'Throw', 1); changerPV(lui, 'lui', lui.pv - n, '−' + A.nombre(n)); await dire(p, x.fait === 'revanche' ? 'Belle revanche !' : 'Bien joué !', '+' + moi.gain + ' énergie', 1200); }
        else { donner(moi, 'moi', 1); await dire(p, 'Ton coup rate', 'Tu pourras prendre ta revanche.', 1500); }
      }
      if (!vivant()) return; if (lui.pv <= 0) break; await riposte(p); if (!vivant()) return; if (moi.pv <= 0) break;
    }
    if (!vivant()) return; const gagne = lui.pv <= 0; joue(gagne ? 'moi' : 'lui', 'Cheering', 1); joue(gagne ? 'lui' : 'moi', 'Sit_Floor_Down', 0, true); await dire(p, gagne ? moi.c.nom + ' gagne !' : lui.c.nom + ' gagne cette fois', gagne ? 'Bravo aux deux !' : '', 2200); if (vivant()) finir(gagne);
  }
  function reparer(titre) { bilan.forEach(b => { if (b.titre === titre && !erreurs.some(x => x.titre === titre)) { b.juste = true; b.repare = true; } }); }
  // après le combat, on répare : chaque erreur revient jusqu'à être comprise ; même battu, le paquet est là au bout
  async function reviser(gagne) {
    erreurs = erreurs.filter((x, k) => erreurs.findIndex(y => y.titre === x.titre) === k).slice(0, REPARER); const ici = ++partie, nombreErreurs = erreurs.length;
    while (erreurs.length) { zone.innerHTML = '<div class="revoir"><p class="compte-erreurs">' + (nombreErreurs - erreurs.length + 1) + ' sur ' + nombreErreurs + '</p><div class="panneau"></div></div>'; const x = erreurs.shift(), r = await x.refaire(A.un('.panneau', zone)); if (ici !== partie) return; if (r.juste) reparer(x.titre); else erreurs.push(x); }
    finir(true, gagne ? 'deja' : 'repare');
  }
  function finir(gagne, suite) {
    partie++; fermer3D();
    let etoile = null;
    if (gagne && suite !== 'deja') { A.paquets(1); etoile = !suite && A.etoile(moi.c.id) ? moi.c : null; A.son(true); }
    const acquis = bilan.filter(b => b.juste), rates = bilan.filter(b => !b.juste), puce = b => '<li' + (b.juste ? ' class="su"' : '') + '>' + A.echappe(b.titre) + (b.repare ? ' <small>réparé</small>' : '') + '</li>';
    zone.innerHTML = '<div class="fin"><p class="grand">' + (suite ? 'Tout est réparé !' : gagne ? 'Victoire !' : A.echappe(lui.c.nom) + ' gagne cette fois') + '</p><p>' + (suite === 'deja' ? 'Ces questions ne t’auront plus.' : gagne ? 'Tu gagnes un paquet de cartes.' + (etoile ? ' ' + A.echappe(etoile.nom) + ' gagne une étoile ★ : plus de vie au prochain combat.' : '') : (erreurs.length ? 'Répare tes erreurs, et le paquet de cartes est à toi.' : 'Tes points restent à toi. Une revanche ?')) + '</p>' + (bilan.length ? '<ul class="bilan">' + acquis.concat(rates).slice(0, 8).map(puce).join('') + '</ul>' : '') +
      '<p>' + (gagne ? '<button type="button" class="gros or ouvrir">🎁 Ouvrir</button> ' : '') + (erreurs.length ? '<button type="button" class="gros or reparer">Réparer (' + Math.min(REPARER, new Set(erreurs.map(x => x.titre)).size) + ')</button> ' : '') + '<button type="button" class="gros rejouer">' + (gagne ? 'Rejouer' : 'Autre combat') + '</button></p>' + Citations.html('../') + '</div>';
    if (erreurs.length) A.un('.reparer', zone).onclick = () => reviser(gagne);
    if (A.age() === '4') A.dire(gagne ? 'Victoire ! Tu gagnes un paquet de cartes.' : lui.c.nom + ' gagne cette fois. Une revanche ?');
    A.un('.rejouer', zone).onclick = preparer;
    if (gagne) A.un('.ouvrir', zone).onclick = e => { const b = e.currentTarget; A.ouvrir(() => b.remove()); };
  }

  document.addEventListener('joueur', () => { partie++; kit = null; fermer3D(); zone.innerHTML = ''; if (pret) A.demarrer(preparer); });
  window.Combat = { etat: () => ({ kit, moi, lui, tour }) };
  let pret = false;
  A.barre('duel.html');
  A.demarrer(() => { pret = true; preparer(); });
})();
