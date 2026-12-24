// Les personnages à l'écran : le bouton de la barre, « Qui joue ? », la création. Les données sont dans paquet.js.
// Une partie d'Académia au même endroit du site se propose comme personnage : même prénom, même héros, même niveau.
(function () {
  'use strict';
  const TETES = ['heros_garcon', 'heros_fille', 'heros_3', 'heros_4', 'heros_5', 'heros_6', 'heros_7'];
  const HEROS_ACADEMIA = [6, 17, 16, 25, 12, 19, 2];   // le héros gardé par Académia (js/jeu/chargement.js, HEROS), dans l'ordre de TETES
  const J = window.Joueurs, A = window.Album;
  const image = t => `<img class="tete" src="../academia/assets/leger/portraits/${TETES.includes(t) ? t : TETES[0]}.png" alt="">`;

  function partiesAcademia() {
    let d; try { d = JSON.parse(localStorage.getItem('academia.v1') || 'null'); } catch (e) { d = null; }
    const pris = J.lire().liste.map(j => j.nom.trim().toLowerCase());
    return Object.values((d && d.profils) || {}).filter(p => p && p.nom && p.age && !pris.includes(p.nom.trim().toLowerCase()))
      .map(p => ({ nom: p.nom, age: p.age, tete: TETES[Math.max(0, HEROS_ACADEMIA.indexOf(p.heros))], academia: p.id }));
  }

  function ouvrir(apres) {
    const v = document.createElement('div'), oblige = !J.courant();
    v.className = 'qui-joue'; document.body.appendChild(v);
    const fermer = () => { v.remove(); if (apres) apres(); };
    const liste = () => {
      const c = J.courant(), l = J.lire().liste, proposes = partiesAcademia();
      if (!l.length && !proposes.length) return fiche(null);
      v.innerHTML = `<div class="boite"><h2>Qui joue ?</h2><div class="gens">` +
        l.map(j => `<div class="un${c && c.id === j.id ? ' ici' : ''}"><button type="button" class="perso" data-id="${j.id}">${image(j.tete)}<b>${A.echappe(j.nom)}</b><small>${J.age(j)} ans</small></button>` +
          `<button type="button" class="changer" data-modifier="${j.id}" aria-label="Changer ${A.echappe(j.nom)}">✏️</button></div>`).join('') +
        proposes.map((p, k) => `<div class="un"><button type="button" class="perso propose" data-propose="${k}">${image(p.tete)}<b>${A.echappe(p.nom)}</b><small>d'Académia</small></button></div>`).join('') +
        `<div class="un"><button type="button" class="perso neuf"><span class="tete plus">+</span><b>Nouveau</b><small>personnage</small></button></div></div>` +
        (oblige ? '' : '<button type="button" class="gros fermer">Fermer</button>') + '</div>';
      v.onclick = e => {
        const b = e.target.closest('button'); if (!b) return;
        if (b.dataset.id) { J.choisir(b.dataset.id); fermer(); }
        else if (b.dataset.modifier) fiche(l.find(j => j.id === b.dataset.modifier));
        else if (b.dataset.propose) { J.creer(proposes[+b.dataset.propose]); fermer(); }
        else if (b.classList.contains('neuf')) fiche(null);
        else if (b.classList.contains('fermer')) fermer();
      };
    };
    const fiche = j => {
      let tete = j ? j.tete : TETES[0], ans = j ? J.age(j) : 0;
      const retour = J.lire().liste.length || partiesAcademia().length;
      v.innerHTML = `<form class="boite"><h2>${j ? 'Ton personnage' : 'Crée ton personnage'}</h2>` +
        `<div class="tetes" role="group" aria-label="Sa tête">${TETES.map(t => `<button type="button" data-tete="${t}" aria-label="Tête ${TETES.indexOf(t) + 1}">${image(t)}</button>`).join('')}</div>` +
        `<label>Son nom <input name="nom" maxlength="14" autocomplete="off" autocapitalize="words" value="${j ? A.echappe(j.nom) : ''}"></label>` +
        `<div class="ans" role="group" aria-label="Son âge"><span>Son âge</span>${[3, 4, 5, 6, 7, 8, 9, 10, 11].map(n => `<button type="button" data-ans="${n}">${n}</button>`).join('')}</div>` +
        `<div class="pied">${retour ? '<button type="button" class="gros revenir">Retour</button>' : ''}<button type="submit" class="gros or">C'est moi !</button></div></form>`;
      const form = v.querySelector('form'), nom = form.elements.nom, ok = form.querySelector('[type=submit]');
      const montrer = () => {
        form.querySelectorAll('[data-tete]').forEach(b => b.setAttribute('aria-pressed', String(b.dataset.tete === tete)));
        form.querySelectorAll('[data-ans]').forEach(b => b.setAttribute('aria-pressed', String(+b.dataset.ans === ans)));
        ok.disabled = !nom.value.trim() || !ans;
      };
      v.onclick = e => {
        const b = e.target.closest('button'); if (!b) return;
        if (b.dataset.tete) tete = b.dataset.tete; else if (b.dataset.ans) ans = +b.dataset.ans; else if (b.classList.contains('revenir')) return liste();
        montrer();
      };
      nom.oninput = montrer;
      form.onsubmit = e => {
        e.preventDefault(); if (ok.disabled) return;
        const o = { nom: nom.value.trim(), age: ans, tete };
        if (j) J.modifier(j.id, o); else J.creer(o);
        fermer();
      };
      montrer();
    };
    liste();
  }

  // le bouton de la barre : la tête et le nom de qui joue
  function bouton() { const j = J.courant(); return j ? image(j.tete) + `<b>${A.echappe(j.nom)}</b>` : '<b>Qui joue ?</b>'; }
  window.QuiJoue = { ouvrir, bouton, image };
})();
