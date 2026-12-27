// Les questions au niveau du personnage : le moteur adaptatif d'Académia (../academia/js/adaptatif.js) et sa banque de
// questions, chargés de là-bas et jamais recopiés. Ici, ce que le moteur attend autour de lui (E, P, sauver) et la
// fiche de ce que sait chaque personnage (« savoir-<id> »). Sa partie d'Académia, s'il en a une, dit ce qu'il sait déjà.
// Les langues n'y sont pas : elles demandent des voix enregistrées.
var E = { profils: {}, courant: null };
function P() { return E.profils[E.courant] || null; }
function sauver() {
  const p = P(); if (!p) return;
  p.rythme = rythme;   // la série de bonnes réponses survit au changement de page
  try { localStorage.setItem('savoir-' + p.id, JSON.stringify(p)); } catch (e) { /* on joue sans garder */ }
}
window.Savoir = (function () {
  'use strict';
  const J = window.Joueurs, BANQUE = '../academia/donnees/';
  const MATIERES = { maths: { nom: 'Maths', icone: '🔢' }, logique: { nom: 'Logique', icone: '🧩' }, sciences: { nom: 'Sciences', icone: '🔬' } };
  let charge = null;

  async function lireBanque(f) {
    for (let essai = 0; essai < 3; essai++) {
      try { const r = await fetch(BANQUE + f, { cache: 'no-cache' }); if (r.ok) return await r.json(); } catch (e) { /* on réessaie */ }
      await new Promise(ok => setTimeout(ok, 400 * (essai + 1)));
    }
    return null;
  }
  // rend vrai quand les questions sont là et que le personnage est placé
  async function pret() {
    if (!Q.pret) {
      charge = charge || Promise.all(['notions.json', 'questions/logique.json', 'questions/sciences.json', 'questions/vraifaux.json'].map(lireBanque)).finally(() => { charge = null; });
      const l = await charge;
      if (l.some(x => !Array.isArray(x))) return false;
      if (!Q.pret) {
        Q.notions = l[0].filter(n => MATIERES[n.matiere]);
        l.slice(1).forEach(t => t.filter(q => MATIERES[q.matiere]).forEach(ajouterQuestion));
        Q.pret = true;
      }
    }
    placerPersonnage();
    return true;
  }
  function objet(cle) { try { return JSON.parse(localStorage.getItem(cle) || 'null'); } catch (e) { return null; } }
  function placerPersonnage() {
    const j = J.courant() || { id: 'sans-nom', nom: '', age: window.Album ? +Album.age() : 7 };      // mémoire refusée : personne ne se garde, mais les questions viennent quand même
    if (E.courant !== j.id) {
      E.courant = j.id;
      E.profils[j.id] = E.profils[j.id] || objet('savoir-' + j.id) || { id: j.id, maitrise: {}, erreurs: [] };
      Object.keys(rythme).forEach(m => delete rythme[m]);
      Object.assign(rythme, P().rythme || {});
    }
    const niveau = Math.max(3, Math.floor(J.courant() ? J.force(j.id) : j.age)), p = P(), change = p.place !== PLACEMENT || p.ageCree !== niveau;
    if (change) Object.keys(p.maitrise).forEach(id => { const e = p.maitrise[id]; if (e.acquis && !e.ok && !e.ko) delete p.maitrise[id]; });
    p.age = p.ageCree = niveau; p.cree = new Date().toISOString();   // le niveau atteint, pas l'âge (../joueurs/joueurs.js)
    reprendreAcademia(p, j);
    if (change) { placer(p); Q.notions.filter(n => p.maitrise[n.id] && p.maitrise[n.id].valide).forEach(acquerirPrerequis); } else placerNouvelles(p);
    sauver();
  }
  // ce qu'il a appris dans Académia (même personnage, ou même prénom) est su ici ; rien n'est écrit là-bas
  function reprendreAcademia(p, j) {
    const d = objet('academia.v1'), l = Object.values((d && d.profils) || {});
    const lui = l.find(x => x.id === j.academia) || l.find(x => x.nom && x.nom.trim().toLowerCase() === j.nom.trim().toLowerCase());
    if (!lui || !lui.maitrise) return;
    Q.notions.forEach(n => {
      const la = lui.maitrise[n.id], ici = p.maitrise[n.id];
      if (la && la.valide && !estSue(ici) && !(ici && ici.ko)) p.maitrise[n.id] = JSON.parse(JSON.stringify(la));
    });
  }

  let tour = Math.floor(Math.random() * 4);
  const ORDRE = ['maths', 'logique', 'maths', 'sciences'];
  const matiereSuivante = () => ORDRE[tour++ % ORDRE.length];

  // une bonne réponse donne des points ; une notion apprise, un paquet (une seule fois par notion)
  function repondu(q, juste) {
    const n = notionDe(q.notion), avant = n && maitrisee(n), e = n && P().maitrise[n.id], prouvee = !!avant && e.ok >= 3;
    noter(q, juste);
    // ce qui est acquis ne rapporte plus rien, et s'y tromper coûte un point ; apprendre ne coûte jamais
    if (juste && !prouvee) J.points(q.defi || q.saut ? 10 : 5);
    if (!juste && prouvee && !q.saut) J.faute(P().id, 'cartes', 'Cartes : erreur sur « ' + n.titre + ' », déjà appris');
    const apprise = !!n && !avant && maitrisee(n);
    if (apprise && !n.decouverte) J.situer(P().id, 'cartes', ageMin(n) + 0.5, 2);
    return { apprise: apprise ? n : null, paquet: apprise && !!window.Paquet.donner(Album.age(), 'notion-' + n.id) };
  }
  // « Trop facile » : le moteur essaie plus loin tout de suite, et de plus en plus loin si l'on insiste (à partir de 6 ans)
  const peutSauter = q => !q.saut || rythmeDe(q.matiere).pas < PAS_SAUT_MAX;
  function plusDur(q, mecanique) {
    if (ageDuJour(P()) < 6 || !peutSauter(q)) return null;
    const r = rythmeDe(q.matiere);
    if (q.saut) r.pas = Math.min(2 * r.pas, PAS_SAUT_MAX);
    r.serie = Math.max(r.serie, SERIE_SAUT);
    const autre = tirer(q.matiere, mecanique === 'bouclier' ? 'rapide' : mecanique);
    return autre && autre.saut ? autre : null;
  }
  // s'essayer à une notion choisie sur la carte : trois bonnes réponses sans erreur la valident, avec tout ce qui y mène
  function essai(n) {
    const e = P().maitrise[n.id], q = unique(n.matiere, () => { const x = questionPour(n, 'massive'); return estVraiFaux(x) ? null : x; });
    return q && !estSue(e) && !(e && e.ko) ? { ...q, saut: true } : q;
  }
  return { MATIERES, pret, matiereSuivante, repondu, plusDur, essai };
})();
