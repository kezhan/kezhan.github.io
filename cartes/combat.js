// Le combat : une équipe de cartes contre celle du robot, en plusieurs manches (Kezhan, 24/12/2026 : « tu dois faire
// plusieurs rounds, avec des attaques [...] y a des attaques et défense, et PV, etc. à chaque fois, tu poses des questions »).
// Et chaque coup apprend quelque chose (l'auteur, 27/12/2026 : « à la fois ludique, mais aussi une vraie utilité pour l'apprentissage ») :
//   1. J'attaque : l'attaque rapide, une question à mon niveau ; l'attaque de la carte, ce que je sais d'elle ; la super attaque, chargée par
//      deux bonnes réponses. Une erreur est expliquée, puis revient au tour suivant : c'est la revanche, qui frappe plus fort.
//   2. Le robot attaque en affirmant quelque chose, souvent faux : je trouve son erreur et je la corrige ; juste, je n'en prends que la moitié.
//      À la fin, un bilan ; même battu, on gagne son paquet en réparant ses erreurs.
//   3. À zéro PV, la carte est K.O. et la suivante entre. Le premier qui n'a plus de carte a perdu.
//   4. Les pouvoirs et les outils servent une fois, si leur calcul est juste (pas pour le petit).
(function () {
  'use strict';
  const A = window.Album, zone = A.un('.jeu'), SUPER = 2, REPARER = 5;
  const COUPS = { rapide: { f: 0.7, nom: 'Attaque rapide', mecanique: 'rapide' }, forte: { f: 1, mecanique: 'massive' }, super: { f: 1.5, nom: 'Super attaque', mecanique: 'massive' }, revanche: { f: 1.2, nom: 'Revanche' } };
  // une famille en bat une autre, pour une raison vraie
  const FORT = { eau: ['feu', "L'eau éteint le feu"], feu: ['vivant', 'Le feu brûle le bois'], terre: ['electrique', "La terre absorbe l'électricité"], electrique: ['eau', "L'eau du robinet conduit l'électricité"], savants: ['invisible', "Les savants révèlent l'invisible"], vivant: ['terre', 'Les racines percent la terre'] };
  let bilan = [], erreurs = [], dejaPosees = [], tour = 0;
  let partie = 0, choisies = [], page = 0, moi, lui, atouts, charge;

  const taille = () => A.age() === '4' ? 2 : 3;
  const attendre = ms => new Promise(ok => setTimeout(ok, ms));
  const etoiles = c => (A.lire().cartes[c.id] || {}).e || 0;
  const combattant = (c, e) => Object.assign({ c, pv: c.pv, max: c.pv }, A.forces(c, e));
  const image = c => '<img src="images/' + A.image(c) + '.webp" alt="" draggable="false">';

  // ---- l'équipe
  const miennes = () => A.persos.filter(c => A.lire().cartes[c.id]).sort((a, b) => b.pv - a.pv);
  function equipe() {
    partie++;
    const l = miennes(), n = Math.min(taille(), l.length);
    choisies = choisies.filter(id => l.some(c => c.id === id)).slice(0, n);
    if (!choisies.length) choisies = l.slice(0, n).map(c => c.id);
    montrerEquipe();
  }
  function montrerEquipe() {
    const l = miennes(), n = Math.min(taille(), l.length);
    zone.innerHTML = '<div class="equipe"><h2>Ton équipe</h2><div class="rang-cartes"></div><div class="pied"><button type="button" class="rond avant" aria-label="Cartes précédentes">‹</button>' +
      '<button type="button" class="gros or lancer">Au combat !</button><button type="button" class="rond apres-page" aria-label="Cartes suivantes">›</button></div></div>';
    // peu de cartes : de grandes vignettes ; beaucoup : des petites, par pages
    const g = A.un('.rang-cartes', zone), larges = [[220, 210], [150, 142]].map(([w, h]) => [w, Math.max(w > 150 ? 1 : 3, Math.floor((g.clientWidth + 10) / (w + 10))), Math.max(1, Math.floor((g.clientHeight + 10) / h))]);
    const [large, cols, rangs] = larges.find(x => l.length <= x[1] * x[2]) || larges[1], par = cols * rangs;
    g.classList.toggle('grandes', large > 150);
    page = Math.max(0, Math.min(page, Math.ceil(l.length / par) - 1));
    g.style.gridTemplateColumns = 'repeat(' + Math.min(cols, l.length) + ', minmax(0, ' + large + 'px))';
    g.innerHTML = l.slice(page * par, (page + 1) * par).map(c => {
      const k = choisies.indexOf(c.id), f = A.forces(c, etoiles(c));
      return '<button type="button" class="choix-carte f-' + c.famille + '" data-id="' + c.id + '" aria-pressed="' + (k >= 0) + '">' + image(c) + '<b>' + A.echappe(c.nom) + '</b><small>' + A.nombre(c.pv) + ' PV</small><small>⚔️ ' + A.nombre(f.attaque) + ' 🛡️ ' + A.nombre(f.defense) + '</small>' + (k >= 0 ? '<i>' + (k + 1) + '</i>' : '') + '</button>';
    }).join('');
    A.un('.avant', zone).style.visibility = page ? '' : 'hidden';
    A.un('.apres-page', zone).style.visibility = (page + 1) * par < l.length ? '' : 'hidden';
    A.un('.lancer', zone).disabled = choisies.length < n;
    A.un('.equipe', zone).onclick = e => {
      const b = e.target.closest('button'); if (!b) return;
      if (b.dataset.id) { const k = choisies.indexOf(b.dataset.id); if (k >= 0) choisies.splice(k, 1); else { if (choisies.length >= n) choisies.shift(); choisies.push(b.dataset.id); } }
      else if (b.classList.contains('avant')) page--; else if (b.classList.contains('apres-page')) page++; else return combattre();
      montrerEquipe();
    };
  }

  // ---- le combat
  // la carte du robot : de la force de la mienne, jamais deux fois la même
  function adversaire(face, prises) {
    const l = A.persos.filter(c => !prises.includes(c.id) && c.id !== face.id).sort((a, b) => Math.abs(a.pv - face.pv) - Math.abs(b.pv - face.pv));
    return combattant(l[A.hasard(6)], 0);
  }
  function camp(x, qui, reste) {
    return '<div class="combattant f-' + x.c.famille + '" data-camp="' + qui + '"><div class="portrait">' + image(x.c) + '<span class="coup"></span></div><b class="nom">' + A.echappe(x.c.nom) + '</b>' +
      '<div class="vie"><i style="width:' + (100 * x.pv / x.max) + '%"></i></div><p class="chiffres"><span class="pv-reste">' + A.nombre(x.pv) + ' PV</span><span>⚔️ ' + A.nombre(x.attaque) + ' 🛡️ ' + A.nombre(x.defense) + '</span></p>' +
      '<p class="reserve" aria-label="Cartes restantes">' + '●'.repeat(reste) + '</p></div>';
  }
  function arene() {
    zone.innerHTML = '<div class="arene">' + camp(moi.actif, 'moi', 1 + moi.reste.length) + '<div class="panneau"></div>' + camp(lui.actif, 'lui', lui.reste) + '</div>';
    return A.un('.panneau', zone);
  }
  function changerPV(x, qui, pv, texte) {
    x.pv = Math.max(0, Math.round(pv)); x.max = Math.max(x.max, x.pv);
    const d = A.un('[data-camp="' + qui + '"]', zone), coup = A.un('.coup', d);
    A.un('.vie i', d).style.width = (100 * x.pv / x.max) + '%'; A.un('.vie i', d).classList.toggle('bas', x.pv < x.max / 3);
    A.un('.pv-reste', d).textContent = A.nombre(x.pv) + ' PV';
    coup.textContent = texte; coup.classList.remove('va'); d.classList.remove('touche'); void d.offsetWidth; coup.classList.add('va'); if (texte[0] === '−') d.classList.add('touche');
  }
  function avantage(a, b) { const f = FORT[a.c.famille]; return f && f[0] === b.c.famille ? f[1] : ''; }
  // les dégâts : attaque × force du coup (le petit frappe plus fort, son combat est plus court ; × 1,25 si la famille bat l'autre), moins la défense ; jamais moins d'un dixième des PV
  function degats(a, b, f, garde) {
    const brut = a.attaque * f * (a === moi.actif && A.age() === '4' ? 1.4 : 1) * (avantage(a, b) ? 1.25 : 1) * (garde ? 0.5 : 1) - b.defense;
    return Math.min(b.pv, Math.round(Math.max(brut, garde ? 0 : b.max / 10) / 10) * 10);
  }
  async function dire(p, titre, texte, ms) {
    p.innerHTML = '<div class="message"><p class="grand">' + A.echappe(titre) + '</p>' + (texte ? '<p>' + A.echappe(texte) + '</p>' : '') + '</div>';
    await attendre(ms || 1500);
  }
  function choisirCoup(p) {
    const m = { rapide: Savoir.matiereSuivante(), forte: Savoir.matiereSuivante(), super: Savoir.matiereSuivante() };
    return new Promise(ok => {
      const pret = charge >= SUPER, c = moi.actif.c;
      const bouton = (cle, nom, ic) => '<button type="button" class="coup-' + cle + '" data-coup="' + cle + '"' + (cle === 'super' && !pret ? ' disabled' : '') + '><span>' + ic + ' ' + A.echappe(nom) + '</span><small>' +
        (cle === 'super' && !pret ? 'Encore ' + (SUPER - charge) + ' bonne' + (SUPER - charge > 1 ? 's réponses' : ' réponse') : '−' + A.nombre(degats(moi.actif, lui.actif, COUPS[cle].f)) + ' PV, ' + (cle === 'forte' && A.age() !== '4' ? '🃏 Ce que tu sais des cartes' : cle === 'revanche' ? 'ce que tu as raté tout à l’heure' : Savoir.MATIERES[m[cle]].icone + ' ' + Savoir.MATIERES[m[cle]].nom)) + '</small></button>';
      const av = avantage(moi.actif, lui.actif);
      p.innerHTML = '<div class="coups"><h2>À toi d’attaquer</h2>' + (av ? '<p class="avantage">' + A.echappe(av) + ' : tu frappes plus fort !</p>' : '') + (erreurs.some(x => x.tour < tour) ? bouton('revanche', 'Revanche', '🔁') : bouton('rapide', 'Attaque rapide', '⚡')) + bouton('forte', c.attaque, '⚔️') + bouton('super', 'Super attaque', '🌟') +
        (atouts.length ? '<div class="main">' + atouts.map((x, k) => '<button type="button" data-atout="' + k + '"><b>' + A.echappe(x.nom) + '</b><small>' + A.echappe(A.effet(x)) + '</small></button>').join('') + '</div>' : '') + '</div>';
      p.onclick = e => { const b = e.target.closest('button'); if (!b || b.disabled) return; p.onclick = null; ok(b.dataset.coup ? { coup: b.dataset.coup, matiere: m[b.dataset.coup] } : { atout: +b.dataset.atout }); };
    });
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
    if (X && dejaPosees.indexOf(c.id) < 0) { dejaPosees.push(c.id); return { nom: 'L’idée de ' + c.nom, faire: () => { const q = X(); return { texte: q[0], bonne: q[1], fausses: [q[2], q[3]].filter(Boolean), apres: 'La bonne réponse est ' + q[1] + '.' }; } }; }
    // la réponse ne doit pas être écrite sur les cartes en jeu : sinon on interroge une autre carte de l'album
    const vus = (moi.actif.c.nom + ' ' + lui.actif.c.nom).toLowerCase(), cache = x => dejaPosees.indexOf(x.id + '?') < 0 && !x.nom.toLowerCase().split(/[\s']+/).some(m => m.length > 3 && x.question.bonne.toLowerCase().includes(m) && vus.includes(m));
    const x = [c].concat(A.melange(miennes()), [lui.actif.c]).filter(cache)[0]; if (!x) return null;
    dejaPosees.push(x.id + '?'); return { nom: x.nom, faire: () => ({ texte: x.question.q, bonne: x.question.bonne, fausses: x.question.fausses, apres: x.question.bonne.replace(/[.]$/, '') + '. ' + (x.etage && x.decrit ? x.decrit : x.fait) }) };
  }
  async function attaqueDeCarte(p) {
    const s = savoirDeCarte(moi.actif.c); if (!s) return moteur(p, tirer(Savoir.matiereSuivante(), 'massive'), { titre: moi.actif.c.attaque, mecanique: 'massive' });
    const pose = (z, t) => demander(z, Object.assign({ titre: t }, s.faire())), r = await pose(p, moi.actif.c.attaque);
    retenir(s.nom, r.juste, z => pose(z, 'Revanche')); return r;
  }
  // la défense : le robot affirme, et il se trompe souvent. Trouver son erreur, puis la corriger.
  async function defendre(p) {
    const q = tirer(Savoir.matiereSuivante(), A.age() === '4' ? 'bouclier' : 'rapide');
    if (A.age() === '4' || estVraiFaux(q) || !(q.distracteurs || []).length) return moteur(p, q, { titre: '🛡️ Défends-toi', mecanique: 'bouclier' });
    const faux = A.melange(q.distracteurs)[0], vrai = Math.random() < 0.35, dit = vrai ? q.reponse : faux;
    const avis = await new Promise(ok => {
      p.innerHTML = '<div class="q-boite"><div class="q-ligne"><span class="q-titre">🛡️ Le robot dit-il vrai ?</span><button type="button" class="rond ecoute" aria-label="Écouter la question">🔊</button></div><p class="q-enonce">' + A.echappe(q.question) + '</p><div class="q-image"></div><p class="robot-dit"><span aria-hidden="true">🤖</span><span class="bulle"></span></p><div class="q-reponses n2"><button type="button" class="q-rep" data-avis="1"><span class="q-mot">Il a raison</span></button><button type="button" class="q-rep" data-avis=""><span class="q-mot">Il se trompe</span></button></div></div>';
      const d = dessinVisuel(q); if (d) A.un('.q-image', p).append(d); else A.un('.q-image', p).remove();
      A.un('.bulle', p).append(contenuReponse(dit, q, false).contenu); Question.enCours = { robot: vrai, q };
      p.onclick = e => { if (e.target.closest('.ecoute')) return A.dire(q.dire || q.question); const b = e.target.closest('[data-avis]'); if (b) { p.onclick = null; ok(!!b.dataset.avis); } };
    });
    const revoir = z => Question.poser(z, autrement(q), { titre: 'Revanche', mecanique: 'massive', choisie: true });
    if (!vrai && !avis) return moteur(p, Object.assign({}, q, { distracteurs: q.distracteurs.filter(x => x !== faux).length ? q.distracteurs.filter(x => x !== faux) : q.distracteurs }), { titre: 'Alors, corrige-le !', mecanique: 'bouclier', choisie: true });
    const juste = vrai === avis; A.son(juste); if (juste) Joueurs.points(2); retenir(notion(q), juste, revoir);
    await new Promise(ok => {
      p.innerHTML = '<div class="message"><p class="grand">' + (juste ? 'Oui, il a raison !' : vrai ? 'Cette fois, il avait raison' : 'Le robot t’a eu !') + '</p><p>' + A.echappe(q.question) + '</p><p class="robot-dit"><span class="bulle bonne"></span></p>' + (juste ? '' : '<p>' + A.echappe(q.explication || '') + '</p>') + '<p><button type="button" class="gros suite">Suite</button></p></div>';
      A.un('.bulle', p).append(contenuReponse(q.reponse, q, false).contenu); A.un('.suite', p).onclick = ok;
    });
    return { juste };
  }
  // un pouvoir ou un outil : son calcul d'abord, avec les PV du moment
  function calcul(p, c) {
    const e = c.effet, x = moi.actif.pv, y = lui.actif.pv, b = e.plus || e.fois ? x : y;
    const juste = Math.round(e.plus ? x + e.plus : e.fois ? x * e.fois : e.bouclier ? Math.max(0, y - e.bouclier) : e.annule ? 0 : y / 2);
    const texte = e.plus ? A.nombre(x) + ' + ' + A.nombre(e.plus) : e.fois ? A.nombre(x) + ' × ' + e.fois : e.bouclier ? A.nombre(y) + ' − ' + A.nombre(e.bouclier) : e.annule ? A.nombre(y) + ' × 0' : 'La moitié de ' + A.nombre(y);
    return new Promise(ok => {
      p.innerHTML = '<div class="q-boite"><div class="q-ligne"><span class="q-titre">' + A.echappe(c.nom) + '</span></div><p class="q-enonce">' + texte + ' = ?</p><div class="q-reponses n3">' +
        A.melange([juste].concat(A.faux(juste, b))).map(n => '<button type="button" class="q-rep" data-n="' + n + '">' + A.nombre(n) + '</button>').join('') + '</div></div>';
      Question.enCours = { calcul: juste };
      p.onclick = ev => {
        const t = ev.target.closest('.q-rep'); if (!t) return; p.onclick = null;
        const bon = +t.dataset.n === juste; A.son(bon); if (bon) Joueurs.points(5);
        A.tous('.q-rep', p).forEach(n => { n.disabled = true; if (+n.dataset.n === juste) n.classList.add('juste'); else if (n === t) n.classList.add('faux'); });
        setTimeout(() => ok({ bon, juste }), 1100);
      };
    });
  }
  async function jouerAtout(p, k) {
    const c = atouts.splice(k, 1)[0], e = c.effet;
    if (e.esquive) { moi.esquive = true; return dire(p, c.nom, 'La prochaine attaque du robot rate.'); }
    const r = await calcul(p, c);
    if (!r.bon) return dire(p, 'Le calcul est faux', c.nom + ' ne marche pas.');
    if (e.plus || e.fois) changerPV(moi.actif, 'moi', r.juste, '+' + A.nombre(r.juste - moi.actif.pv)); else changerPV(lui.actif, 'lui', r.juste, '−' + A.nombre(lui.actif.pv - r.juste));
    await dire(p, c.nom + ' !', '');
  }

  async function combattre() {
    const ici = ++partie, vivant = () => ici === partie;
    const equipe = choisies.map(id => combattant(A.parId[id], etoiles(A.parId[id]))), prises = choisies.slice(), n = equipe.length;
    zone.innerHTML = '<p class="fin">Les cartes arrivent…</p>';
    await Question.attendre(zone); if (!vivant()) return;
    moi = { actif: equipe[0], reste: equipe.slice(1), esquive: false }; charge = 0;
    const premier = adversaire(moi.actif.c, prises); prises.push(premier.c.id);
    lui = { actif: premier, reste: n }; bilan = []; erreurs = []; dejaPosees = []; tour = 0;
    atouts = A.age() === '4' ? [] : A.melange(A.atouts.filter(c => A.lire().cartes[c.id])).slice(0, 2);
    let p = arene();
    // une carte à zéro PV sort ; rend 'fin' quand un camp n'en a plus
    async function sortie() {
      if (lui.actif.pv <= 0) {
        await dire(p, lui.actif.c.nom + ' est K.O. !', '', 1700);
        if (!--lui.reste) return 'fin';
        lui.actif = adversaire(moi.actif.c, prises); prises.push(lui.actif.c.id);
      } else if (moi.actif.pv <= 0) {
        await dire(p, moi.actif.c.nom + ' est K.O.', '', 1700);
        if (!moi.reste.length) return 'fin';
        moi.actif = moi.reste.shift();
      } else return '';
      if (vivant()) p = arene();
      return 'change';
    }
    while (vivant()) {
      const choix = await choisirCoup(p); if (!vivant()) return;
      if (choix.atout != null) { await jouerAtout(p, choix.atout); if (!vivant()) return; if (await sortie() === 'fin') break; continue; }
      const coup = COUPS[choix.coup], nom = coup.nom || moi.actif.c.attaque;
      tour++; let r;
      if (choix.coup === 'revanche') { const x = erreurs.splice(erreurs.findIndex(y => y.tour < tour - 1 || y.tour < tour), 1)[0]; r = await x.refaire(p); if (r.juste) reparer(x.titre); else { x.tour = tour; erreurs.push(x); } }
      else if (choix.coup === 'forte' && A.age() !== '4') r = await attaqueDeCarte(p);
      else r = await moteur(p, tirer(choix.matiere, coup.mecanique, choix.coup === 'super'), { titre: nom, mecanique: coup.mecanique });
      if (!vivant()) return;
      if (choix.coup === 'super') charge = 0; else if (r.juste) charge = Math.min(SUPER, charge + 1);
      if (r.juste) { const d = degats(moi.actif, lui.actif, coup.f); changerPV(lui.actif, 'lui', lui.actif.pv - d, '−' + A.nombre(d)); await dire(p, nom + ' !', ''); }
      else await dire(p, 'Ton attaque rate', 'Tu pourras prendre ta revanche.', 1500);
      if (!vivant()) return;
      let s = await sortie(); if (s === 'fin') break; if (s) continue;   // la carte qui entre attend son tour

      if (moi.esquive) { moi.esquive = false; await dire(p, 'Esquive !', lui.actif.c.nom + ' rate son attaque.'); continue; }
      await dire(p, lui.actif.c.nom + ' attaque : ' + lui.actif.c.attaque, 'Défends-toi !', 1600); if (!vivant()) return;
      r = await defendre(p); if (!vivant()) return;
      const d = degats(lui.actif, moi.actif, 0.7, r.juste);
      changerPV(moi.actif, 'moi', moi.actif.pv - d, d ? '−' + A.nombre(d) : 'Paré !');
      await dire(p, r.juste ? 'Bien défendu !' : 'Touché !', '', 1300); if (!vivant()) return;
      if (await sortie() === 'fin') break;
    }
    if (vivant()) finir(!lui.reste);
  }
  function reparer(titre) { bilan.forEach(b => { if (b.titre === titre && !erreurs.some(x => x.titre === titre)) { b.juste = true; b.repare = true; } }); }
  // après le combat, on répare : chaque erreur revient jusqu'à être comprise ; même battu, le paquet est là au bout
  async function reviser(gagne) {
    erreurs = erreurs.filter((x, k) => erreurs.findIndex(y => y.titre === x.titre) === k).slice(0, REPARER); const ici = ++partie, nombreErreurs = erreurs.length;
    while (erreurs.length) { zone.innerHTML = '<div class="revoir"><p class="compte-erreurs">' + (nombreErreurs - erreurs.length + 1) + ' sur ' + nombreErreurs + '</p><div class="panneau"></div></div>'; const x = erreurs.shift(), r = await x.refaire(A.un('.panneau', zone)); if (ici !== partie) return; if (r.juste) reparer(x.titre); else erreurs.push(x); }
    finir(true, gagne ? 'deja' : 'repare');
  }
  function finir(gagne, suite) {
    partie++;
    let etoile = null;
    if (gagne && suite !== 'deja') { A.paquets(1); etoile = !suite && A.etoile(moi.actif.c.id) ? moi.actif.c : null; A.son(true); }
    const acquis = bilan.filter(b => b.juste), rates = bilan.filter(b => !b.juste), puce = b => '<li' + (b.juste ? ' class="su"' : '') + '>' + A.echappe(b.titre) + (b.repare ? ' <small>réparé</small>' : '') + '</li>';
    zone.innerHTML = '<div class="fin"><p class="grand">' + (suite ? 'Tout est réparé !' : gagne ? 'Victoire !' : 'Le robot gagne cette fois') + '</p><p>' + (suite === 'deja' ? 'Ces questions ne t’auront plus.' : gagne ? 'Tu gagnes un paquet de cartes.' + (etoile ? ' ' + A.echappe(etoile.nom) + ' gagne une étoile ★ : son attaque monte.' : '') : (erreurs.length ? 'Répare tes erreurs, et le paquet de cartes est à toi.' : 'Tes points restent à toi. Une revanche ?')) + '</p>' + (bilan.length ? '<ul class="bilan">' + acquis.concat(rates).slice(0, 8).map(puce).join('') + '</ul>' : '') +
      '<p>' + (gagne ? '<button type="button" class="gros or ouvrir">🎁 Ouvrir</button> ' : '') + (erreurs.length ? '<button type="button" class="gros or reparer">Réparer (' + Math.min(REPARER, new Set(erreurs.map(x => x.titre)).size) + ')</button> ' : '') + '<button type="button" class="gros rejouer">' + (gagne ? 'Rejouer' : 'Autre combat') + '</button></p>' + Citations.html('../') + '</div>';
    if (erreurs.length) A.un('.reparer', zone).onclick = () => reviser(gagne);
    if (A.age() === '4') A.dire(gagne ? 'Victoire ! Tu gagnes un paquet de cartes.' : 'Le robot gagne cette fois. Une revanche ?');
    A.un('.rejouer', zone).onclick = equipe;
    if (gagne) A.un('.ouvrir', zone).onclick = e => { const b = e.currentTarget; A.ouvrir(() => b.remove()); };
  }

  window.addEventListener('resize', () => { if (A.un('.equipe', zone)) montrerEquipe(); });
  document.addEventListener('joueur', () => { partie++; choisies = []; zone.innerHTML = ''; if (pret) A.demarrer(equipe); });
  let pret = false;
  A.barre('duel.html');
  A.demarrer(() => { pret = true; equipe(); });
})();
