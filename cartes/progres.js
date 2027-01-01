// La carte de progression (Kezhan, 24/12/2026 : « tu dois faire une carte de progression, pour ne pas poser des questions
// trop simples ») : le chemin des notions de chaque matière, sues, du moment, à venir. On en touche une pour s'y
// essayer : trois bonnes réponses sans erreur, et elle est sue avec tout ce qui y mène. L'onglet « Points » dit ce que
// le personnage a gagné, jeu par jeu.
(function () {
  'use strict';
  const A = window.Album, zone = A.un('.jeu'), M = Savoir.MATIERES;
  const JEUX = { cartes: 'Cartes des sciences', partitions: 'Piano', 'ile-aux-mots': "L'Île aux Mots", academia: 'Académia', 'calendriers-avent': "Calendrier de l'avent" };
  let onglet = 'maths', page = null, pret = false, occupe = 0;

  const nomJeu = (d, g) => JEUX[d] || g.nom || d.replace(/^jeu-/, '').replace(/-/g, ' ');
  function etat(n, courante) {
    const e = P().maitrise[n.id];
    return maitrisee(n) ? 'sue' : n === courante ? 'moment' : e && (e.ok || e.ko) ? 'commencee' : 'avenir';
  }
  const NOM = { sue: 'Tu sais', moment: "C'est maintenant", commencee: 'Commencé', avenir: 'Plus tard' }, SIGNE = { sue: '✓', moment: '★', commencee: '…', avenir: '' };

  function montrer() {
    occupe++;
    zone.innerHTML = '<div class="progres"><div class="sortes" role="group" aria-label="Matière">' + Object.keys(M).map(m => '<button type="button" data-onglet="' + m + '" aria-pressed="' + (m === onglet) + '">' + M[m].icone + ' ' + M[m].nom + '</button>').join('') +
      '<button type="button" data-onglet="points" aria-pressed="' + (onglet === 'points') + '">⭐ Points</button></div><div class="chemin"></div><div class="pied"></div></div>';
    if (onglet === 'points') points(); else chemin();
    if (Joueurs.boutonLangue) A.un('.sortes', zone).append(Joueurs.boutonLangue());
  }
  function chemin() {
    const g = A.un('.chemin', zone), l = notionsDe(onglet), tout = l.every(maitrisee), courante = tout ? null : notionCourante(onglet);
    const mini = g.clientWidth < 500 ? 112 : 132, cols = Math.floor((g.clientWidth + 8) / (mini + 8)), rangs = Math.max(1, Math.floor((g.clientHeight + 8) / 100)), par = cols * rangs, pages = Math.ceil(l.length / par);
    if (page === null) page = courante ? Math.floor(l.indexOf(courante) / par) : 0;
    page = Math.max(0, Math.min(page, pages - 1));
    g.style.gridTemplateColumns = 'repeat(' + cols + ', minmax(0, 1fr))';
    g.innerHTML = l.slice(page * par, (page + 1) * par).map(n => { const e = etat(n, courante); return '<button type="button" class="notion ' + e + '" data-notion="' + n.id + '"><i>' + (SIGNE[e] || l.indexOf(n) + 1) + '</i><b>' + A.echappe(n.titre) + '</b></button>'; }).join('');
    A.un('.pied', zone).innerHTML = (pages > 1 ? '<button type="button" class="rond avant" aria-label="Avant"' + (page ? '' : ' disabled') + '>‹</button>' : '') + '<span>' + l.filter(maitrisee).length + ' sur ' + l.length + '</span>' +
      (pages > 1 ? '<button type="button" class="rond apres-page" aria-label="Après"' + (page < pages - 1 ? '' : ' disabled') + '>›</button>' : '');
  }
  function points() {
    const j = Joueurs.courant(), jeux = Object.entries(j ? Joueurs.parJeu(j.id) : {}).sort((x, y) => y[1].points - x[1].points).slice(0, 12);
    A.un('.chemin', zone).className = 'chemin gains';
    A.un('.chemin', zone).innerHTML = '<p class="grand">' + A.nombre(Joueurs.points()) + ' ⭐</p>' + (jeux.length ? '<ul>' + jeux.map(([d, g]) => '<li><a href="../' + encodeURIComponent(d) + '/">' + A.echappe(nomJeu(d, g)) + '</a><span>' + A.nombre(g.points) + ' ⭐</span></li>').join('') + '</ul>' : '<p>Joue à un jeu du site : tes points arrivent ici.</p>');
    A.un('.pied', zone).innerHTML = '<a class="gros or" href="../jeux/">Tous les jeux</a>';
  }

  function fiche(n) {
    const e = P().maitrise[n.id] || { ok: 0, ko: 0 }, s = etat(n, notionCourante(n.matiere)), f = document.createElement('div');
    f.className = 'fiche';
    f.innerHTML = '<div class="savoir"><h2>' + A.echappe(n.titre) + '</h2><p>' + NOM[s] + (e.ok + e.ko ? ', ' + e.ok + ' juste' + (e.ok > 1 ? 's' : '') + ' sur ' + (e.ok + e.ko) : '') + '.</p>' +
      (s === 'sue' ? '' : '<p>' + (e.ko ? 'Continue à t’entraîner pour la savoir.' : 'Trois bonnes réponses de suite, et tu la sais.') + '</p>') +
      '<div class="boutons"><button type="button" class="gros or essayer">' + (s === 'sue' ? 'Réviser' : 'Essayer') + '</button><button type="button" class="gros fermer">Fermer</button></div></div>';
    document.body.appendChild(f);
    f.onclick = ev => { if (ev.target.closest('.essayer')) { f.remove(); essayer(n); } else if (ev.target === f || ev.target.closest('.fermer')) f.remove(); };
  }
  async function essayer(n) {
    const ici = ++occupe, savait = maitrisee(n); let justes = 0, k = 0, apprise = false;
    for (; k < (savait ? 3 : 5) && !apprise; k++) {
      const q = Savoir.essai(n); if (!q) break;
      const r = await Question.poser(zone, q, { titre: n.titre, choisie: true });
      if (ici !== occupe) return;
      if (r.juste) justes++;
      apprise = !savait && maitrisee(n);
      if (q.saut && !r.juste) { k++; break; }   // un essai plus loin s'arrête à la première erreur
    }
    zone.innerHTML = '<div class="fin"><p class="grand">' + (apprise ? 'Tu sais !' : justes + ' sur ' + k) + '</p><p>' + A.echappe(n.titre) + '</p><p><button type="button" class="gros or carte-retour">Ma carte</button> <button type="button" class="gros encore">Encore</button></p></div>';
    A.un('.carte-retour', zone).onclick = () => { page = null; montrer(); };
    A.un('.encore', zone).onclick = () => essayer(n);
  }

  zone.addEventListener('click', e => {
    const b = e.target.closest('.progres button'); if (!b) return;
    if (b.dataset.onglet) { onglet = b.dataset.onglet; page = null; montrer(); }
    else if (b.dataset.notion) fiche(notionDe(b.dataset.notion));
    else if (b.classList.contains('avant')) { page--; montrer(); } else if (b.classList.contains('apres-page')) { page++; montrer(); }
  });
  async function commencer() { pret = true; zone.innerHTML = ''; const ici = ++occupe; await Question.attendre(zone); if (ici === occupe) { page = null; montrer(); } }
  window.addEventListener('resize', () => { if (A.un('.progres', zone)) montrer(); });
  document.addEventListener('joueur', () => { if (pret) A.demarrer(commencer); });
  A.barre('progres.html');
  A.demarrer(commencer);
})();
