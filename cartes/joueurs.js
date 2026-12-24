// Les joueurs dans la barre des cartes : le bouton, et « Qui joue ? ». Les données et les dessins viennent de
// ../joueurs/joueurs.js ; on crée et on change son personnage sur la page ../joueurs/, la même pour tout le site.
// Une partie d'Académia au même endroit du site se propose comme personnage : même prénom, même niveau.
(function () {
  'use strict';
  const J = window.Joueurs, A = window.Album;
  const image = j => `<span class="tete">${j ? J.dessin(j, 'tete') : ''}</span>`;
  const creation = () => { location.href = J.ICI + '?jeu=cartes'; };

  function partiesAcademia() {
    let d; try { d = JSON.parse(localStorage.getItem('academia.v1') || 'null'); } catch (e) { d = null; }
    const pris = J.liste().map(j => j.nom.trim().toLowerCase());
    return Object.values((d && d.profils) || {}).filter(p => p && p.nom && p.age && !pris.includes(p.nom.trim().toLowerCase()))
      .map((p, k) => ({ nom: p.nom, age: p.age, academia: p.id, perso: J.PERSOS[(pris.length + k) % J.PERSOS.length][0], couleur: J.COULEURS[(pris.length + k) % J.COULEURS.length] }));
  }

  function ouvrir(apres) {
    const v = document.createElement('div'), c = J.actif(), l = J.liste(), proposes = partiesAcademia();
    v.className = 'qui-joue'; document.body.appendChild(v);
    const fermer = () => { v.remove(); if (apres) apres(); };
    v.innerHTML = `<div class="boite" role="dialog" aria-label="Qui joue ?"><h2>Qui joue ?</h2><div class="gens">` +
      l.map(j => `<div class="un${c && c.id === j.id ? ' ici' : ''}"><button type="button" class="perso" data-id="${j.id}">${image(j)}<b>${A.echappe(j.nom)}</b><small>${A.nombre(J.compte(j.id).solde)} ⭐</small></button></div>`).join('') +
      proposes.map((p, k) => `<div class="un"><button type="button" class="perso propose" data-propose="${k}">${image(p)}<b>${A.echappe(p.nom)}</b><small>d'Académia</small></button></div>`).join('') +
      (l.length < 8 ? `<div class="un"><button type="button" class="perso neuf"><span class="tete plus">+</span><b>Nouveau</b><small>personnage</small></button></div>` : '') + '</div>' +
      (c ? '<div class="pied"><a class="gros or" href="../joueurs/">Mon personnage</a><button type="button" class="gros fermer">Fermer</button></div>' : '') + '</div>';
    v.onclick = e => {
      const b = e.target.closest('button'); if (!b) return;
      if (b.dataset.id) { J.choisir(b.dataset.id); fermer(); }
      else if (b.dataset.propose) { if (J.creer(proposes[+b.dataset.propose])) fermer(); }
      else if (b.classList.contains('neuf')) creation();
      else if (b.classList.contains('fermer')) fermer();
    };
    if (!c && A.age() === '4') A.dire('Qui joue ? Touche ton personnage.');
  }

  // le bouton de la barre : la tête et le nom de qui joue
  function bouton() { const j = J.actif(); return j ? image(j) + `<b>${A.echappe(j.nom)}</b>` : '<b>Qui joue ?</b>'; }
  window.QuiJoue = { ouvrir, bouton };
})();
