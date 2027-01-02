// Une question à l'écran, la même au combat, au Défi et sur la carte de progression :
//   const r = await Question.poser(zone, q, { titre, mecanique });   // { juste, apprise, paquet }
// Le dessin de la question et des réponses est celui d'Académia (question_dessin.js, question_figures.js).
window.Question = (function () {
  'use strict';
  const A = window.Album;
  const parole = q => q.dire || q.question;

  function poser(zone, q, o) {
    o = o || {};
    return new Promise(fin => {
      const petit = A.age() === '4', vf = estVraiFaux(q), reponses = boutonsDe(q);
      const plus = !petit && !o.choisie && Savoir.plusDur && !(q.saut && rythmeDe(q.matiere).pas >= PAS_SAUT_MAX);
      zone.innerHTML = '<div class="q-boite"><div class="q-ligne"><span class="q-titre">' + A.echappe(o.titre || '') + (q.saut && !o.choisie ? ' <b class="q-saut">Plus dur !</b>' : '') + '</span>' +
        (plus ? '<button type="button" class="q-facile">Trop facile</button>' : '') + '<button type="button" class="rond ecoute" aria-label="Écouter la question">🔊</button></div>' +
        '<p class="q-enonce">' + A.echappe(q.question) + '</p><div class="q-image"></div><div class="q-reponses n' + reponses.length + '"></div><div class="q-apres"></div></div>';
      const image = A.un('.q-image', zone), liste = A.un('.q-reponses', zone), apres = A.un('.q-apres', zone);
      const dessin = dessinVisuel(q); if (dessin) image.append(dessin); else image.remove();
      const groupes = reponses.some(v => graphemes(v).length > 1 && graphemes(v).every(estImage) && new Set(graphemes(v)).size === 1);
      reponses.forEach(v => {
        const b = document.createElement('button'); b.type = 'button'; b.dataset.v = v;
        if (vf) { b.className = 'q-rep ' + v; b.innerHTML = '<span class="q-mot">' + (v === 'vrai' ? '👍 Vrai' : '👎 Faux') + '</span>'; }
        else { const c = contenuReponse(v, q, groupes); b.className = 'q-rep ' + c.genre; b.append(c.contenu);
          // un mot de cinq lettres déborde déjà d'un bouton étroit : il rétrécit au lieu d'être coupé (« snake »), dans la langue affichée
          const m = A.un('.q-mot', b), dit = window.Langues && Langues.active ? Langues.t(v) : String(v), lettres = Math.max(...dit.split(/[\s-]+/).map(x => x.length)); if (m && lettres > 4) m.style.setProperty('--lettres', lettres); }
        b.onclick = () => repondre(v, b);
        liste.append(b);
      });
      A.un('.ecoute', zone).onclick = () => A.dire(parole(q));
      if (plus) A.un('.q-facile', zone).onclick = e => {
        const autre = Savoir.plusDur(q, o.mecanique || 'rapide');
        if (autre) fin(poser(zone, autre, o)); else e.target.remove();   // plus rien de plus dur ici
      };
      Question.enCours = q;
      if (petit) A.dire(parole(q));

      function repondre(v, bouton) {
        const juste = v === q.reponse, suite = Object.assign({ juste }, Savoir.repondu(q, juste));
        A.tous('.q-rep', zone).forEach(b => { b.disabled = true; if (b.dataset.v === q.reponse) b.classList.add('juste'); else if (b === bouton) b.classList.add('faux'); });
        const facile = A.un('.q-facile', zone); if (facile) facile.remove();
        A.son(juste);
        const passer = () => { if (window.speechSynthesis) speechSynthesis.cancel(); fin(suite); };
        if (juste && !suite.apprise) {
          apres.innerHTML = '<p><b>Oui !</b></p>';
          return setTimeout(passer, 900);
        }
        const texte = juste ? 'Tu sais maintenant : ' + suite.apprise.titre + '.' + (suite.paquet ? ' Un paquet de cartes pour toi !' : '') : q.explication || '';
        apres.innerHTML = '<p><b' + (juste ? '>Bravo !' : ' class="non">Pas tout à fait.') + '</b> ' + A.echappe(texte) + '</p><button type="button" class="gros suite">Suite</button>';
        A.un('.suite', apres).onclick = passer;
        apres.scrollIntoView({ block: 'nearest' });   // l'explication et « Suite » se voient toujours, même sous une longue question
        if (petit) A.dire((juste ? 'Bravo ! ' : 'Pas tout à fait. ') + texte);
      }
    });
  }
  // les questions ne se chargent pas (réseau) : on le dit, et on réessaie d'un geste
  async function attendre(zone) {
    while (!(await Savoir.pret())) {
      zone.innerHTML = '<div class="fin"><p>Les questions ne se chargent pas. Vérifie la connexion internet.</p><button type="button" class="gros or">Réessayer</button></div>';
      await new Promise(ok => { A.un('button', zone).onclick = ok; });
    }
  }
  return { poser, attendre };
})();
