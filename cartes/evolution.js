// La page des évolutions : un savoir qu'on comprend de mieux en mieux, une personne qui grandit avec ses œuvres, une espèce à travers les époques.
// On regarde l'étape suivante, on répond, la carte évolue. Une erreur s'explique, puis la question revient avec d'autres nombres ; rien ne se perd.
(function () {
  'use strict';
  const A = window.Album, V = window.Evoluer, E = window.EVOLUTIONS, zone = A.un('.evo'), T = A.echappe, NIV = {}, CALME = matchMedia('(prefers-reduced-motion: reduce)');
  window.Notions.niveaux.forEach(n => { NIV[n[0]] = n; });
  let boucle = 0, pret = false;

  // ---- un dessin de la carte des idées, vivant dans la page
  function dessin(cadre, nom, reglages) {
    cancelAnimationFrame(boucle); boucle = 0;
    const d = window.DessinsNotions[nom](), mvt = {}, svg = document.createElementNS('http://www.w3.org/2000/svg', 'svg'), dit = document.createElement('p'), z = document.createElement('div');
    svg.setAttribute('viewBox', '0 0 600 340'); svg.setAttribute('class', 'vivant'); dit.className = 'dit'; z.className = 'reglages'; cadre.append(svg, dit); if (reglages) cadre.append(z);
    const peindre = () => { svg.innerHTML = d.vue(d.e); dit.textContent = d.dit(d.e); A.tous('input', z).forEach(i => { i.value = d.e[i.dataset.k]; }); };
    const avancer = t => { boucle = 0; Object.keys(mvt).forEach(k => { const m = mvt[k], u = Math.max(0, Math.min(1, (t - m.t) / (CALME.matches ? 1 : m.ms))); d.e[k] = u === 1 ? m.a : m.de + (m.a - m.de) * (m.droit ? u : u * u * (3 - 2 * u)); if (u === 1) delete mvt[k]; }); if (Object.keys(mvt).length) boucle = requestAnimationFrame(avancer); peindre(); };
    const aller = (k, but, ms, droit) => { mvt[k] = { de: d.e[k], a: but, t: performance.now(), ms: ms || 700, droit }; if (!boucle) boucle = requestAnimationFrame(avancer); };
    if (reglages) {
      d.curseurs.forEach(q => { const l = document.createElement('label'), i = document.createElement('input'); l.append(q[1], i); i.type = 'range'; i.min = q[2]; i.max = q[3]; i.step = q[4]; i.dataset.k = q[0]; i.oninput = () => { delete mvt[q[0]]; d.e[q[0]] = +i.value; if (d.e.t && nom !== 'anneau') d.e.t = 0; peindre(); }; z.append(l); });
      d.boutons.forEach(q => { const b = document.createElement('button'); b.type = 'button'; b.className = 'petit'; b.textContent = q[0]; b.onclick = () => { q[1](d.e, aller); if (!boucle) peindre(); }; z.append(b); });
      let prise = null; const lieu = ev => { const r = svg.getBoundingClientRect(); return [(ev.clientX - r.left) * 600 / r.width, (ev.clientY - r.top) * 340 / r.height]; };
      svg.addEventListener('pointerdown', ev => { const g = ev.target.closest('[data-g]'); if (g && d.tirer) { prise = g.dataset.g; svg.setPointerCapture(ev.pointerId); ev.preventDefault(); } });
      svg.addEventListener('pointermove', ev => { if (prise) { d.tirer(d.e, prise, ...lieu(ev)); peindre(); } });
      ['pointerup', 'pointercancel'].forEach(t => svg.addEventListener(t, () => { prise = null; }));
      svg.addEventListener('click', ev => { const g = ev.target.closest('[data-g]'); if (g && d.toucher) { d.toucher(d.e, g.dataset.g); peindre(); } });
    }
    peindre();
  }
  const ton = (e, niv) => { e.dataset.ton = NIV[niv][2]; };

  // ---- l'accueil : où en est chaque carte
  const possedees = () => CARTES.filter(c => V.vie(c.id) && A.lire().cartes[c.id]);
  function points(n, total) { return '<span class="pas" aria-hidden="true">' + Array.from({ length: total }, (x, i) => '<i' + (i < n ? ' class="ok"' : '') + '></i>').join('') + '</span>'; }
  function accueil() {
    cancelAnimationFrame(boucle); boucle = 0;
    const gens = CARTES.filter(c => V.vie(c.id)), miens = possedees(), autres = gens.filter(c => !miens.includes(c));
    zone.innerHTML = '<section><div class="tete-evo langues"><h2>Les savoirs</h2></div><div class="savoirs"></div></section><section><h2>Les objets</h2><a class="vers-objets" href="objets.html">' + ['cailloux', 'boulier', 'pascaline', 'calculatrice', 'ordinateur'].map(o => '<img src="images/objet-' + o + '.webp" alt="">').join('<i aria-hidden="true">›</i>') + '<b>De mieux en mieux : essaie-les</b></a></section><section><h2>Les personnes et leurs trésors, les animaux et leurs époques</h2><div class="gens"></div></section>';
    if (Joueurs.boutonLangue) A.un('.langues', zone).append(Joueurs.boutonLangue());
    Object.keys(V.savoirs).forEach(s => {
      const n = V.savoirs[s], fait = V.ou(s), c = n.cases[Math.min(fait, n.cases.length - 1)], b = document.createElement('button');
      b.type = 'button'; b.className = 'savoir-tuile'; b.innerHTML = '<div class="vue"></div><b>' + T(n.nom) + '</b><span>' + (fait < n.cases.length ? T((fait ? 'Ensuite : ' : 'Pour commencer : ') + c.nom) : 'Tout est compris') + '</span>' + points(fait, n.cases.length);
      const vue = A.un('.vue', b); ton(vue, c.niv); dessin(vue, c.dessin, false); b.onclick = () => aller(s); A.un('.savoirs', zone).append(b);
    });
    A.un('.gens', zone).innerHTML = miens.concat(autres).map(c => { const a = miens.includes(c), max = V.vie(c.id).etapes.length;
      return '<button type="button" class="gens-tuile' + (a ? '' : ' cachee') + '" data-id="' + c.id + '"><img src="images/' + A.image(c) + '.webp" alt="" loading="lazy"><b>' + (a ? T(c.nom) : '???') + '</b><span>' + (a ? T(c.surnom) : c.gagne ? 'Comprends ' + T(V.nomEtape(c.gagne)) : 'Dans un paquet') + '</span>' + (a ? Tresors.rangee(c.id) || points(V.ou(c.id) + 1, max) : '') + '</button>'; }).join('');
    A.tous('.gens-tuile', zone).forEach(b => { b.onclick = () => { const c = A.parId[b.dataset.id]; aller(b.classList.contains('cachee') ? (c.gagne ? c.gagne.split(':')[0] : '') : c.id); }; });
    A.ecran('Les évolutions. Touche une carte pour la faire grandir.');
  }
  const aller = id => { if (location.hash.slice(1) === id) ouvrir(); else location.hash = id; };
  function ouvrir() { if (!pret) return; A.taire(); const id = location.hash.slice(1); zone.scrollTop = 0; if (V.savoirs[id]) savoir(id); else if (V.vie(id) && A.lire().cartes[id]) vie(id); else accueil(); }
  function entete(nom, dessous) { return '<div class="tete-evo"><button type="button" class="petit revenir">Toutes les évolutions</button><h2>' + T(nom) + '</h2>' + (dessous || '') + '</div>'; }

  // ---- un savoir : ses étapes en file, l'étape choisie au-dessous
  function savoir(s, choisie) {
    const n = V.savoirs[s], fait = V.ou(s), k = choisie === undefined ? Math.min(fait, n.cases.length - 1) : choisie, c = n.cases[k], pouvoirs = Object.keys(E.savoirs[s].pouvoirs), g = E.savoirs[s].gens[c.id];
    zone.innerHTML = entete(n.nom) + '<div class="file" role="group" aria-label="Les étapes">' + n.cases.map((x, i) => '<button type="button" class="' + (i < fait ? 'su' : i === fait ? 'suivante' : 'loin') + '" data-k="' + i + '" aria-pressed="' + (i === k) + '"><small>' + T(NIV[x.niv][1]) + '</small>' + T(x.nom) + '</button>').join('') + '</div>' +
      '<div class="etude"><div class="cadre"></div><div class="mots"><h3>' + T(c.nom) + '</h3><p class="idee">' + T(c.idee) + '</p><p>' + T(c.plus) + '</p>' +
      '<div class="donne">' + pouvoirs.map(p => { const avant = V.a(p, k), apres = V.a(p, k + 1); return A.lire().cartes[p] || k >= fait ? '<p><b>' + T(k < fait ? apres.nom : avant.nom) + '</b>' + (k >= fait && apres.nom !== avant.nom ? ' devient <b>' + T(apres.nom) + '</b>' : '') + '</p>' : ''; }).join('') +
      (g ? '<p class="gens-gagne"><img src="images/' + A.image(A.parId[g[0]]) + '.webp" alt=""><span><b>' + T(V.a(g[0], 0).nom) + '</b> ' + T(g[1]) + '</span></p>' : '') + '</div>' +
      '<div class="actions"><button type="button" class="rond ecoute" aria-label="Écouter">🔊</button>' + (k === fait ? '<button type="button" class="gros or va">Faire évoluer</button>' : k < fait ? '<span class="deja">Compris</span>' : '<span class="deja">Après « ' + T(n.cases[fait].nom) + ' »</span>') + '</div></div></div>';
    zone.scrollTop = 0; const cadre = A.un('.cadre', zone); ton(cadre, c.niv); dessin(cadre, c.dessin, true);
    A.un('.revenir', zone).onclick = () => aller('');
    A.tous('.file button', zone).forEach(b => { b.onclick = () => savoir(s, +b.dataset.k); });
    const vu = A.un('.file [aria-pressed="true"]', zone), f = A.un('.file', zone); f.scrollLeft = vu.offsetLeft - f.clientWidth / 2 + vu.offsetWidth / 2;
    const dit = c.nom + '. ' + c.idee; A.un('.ecoute', zone).onclick = () => A.redire(dit); A.ecran(dit);
    const va = A.un('.va', zone); if (va) va.onclick = async () => {
      const lot = [() => c.quiz.slice(0, 4).concat(c.quiz[4])]; for (let i = 0; i < 2; i++) lot.push(window.Exercices[c.id] || (() => V.savoirs[s].cases[Math.max(0, k - 1)].quiz));
      if (!(await epreuve(c.nom, lot, () => savoir(s)))) return;
      const avant = pouvoirs.map(p => V.a(p, k)); V.monter(s); Joueurs.points(20); document.dispatchEvent(new Event('points'));
      const cartes = pouvoirs.map((p, i) => ({ avant: avant[i], apres: A.parId[p], mienne: A.lire().cartes[p] })).filter(x => x.mienne && x.avant.nom !== x.apres.nom);
      let neuve = null; if (g) { neuve = A.parId[g[0]]; if (!A.gagner(neuve)) neuve = null; }
      fete('Tu as compris : ' + c.nom, cartes, neuve, () => savoir(s), g && neuve ? g[1] : '');
    };
  }

  // ---- une vie, une époque : les étapes déjà vécues se relisent, la suivante reste cachée
  function vie(id, choisie) {
    const v = V.vie(id), n = V.ou(id), k = choisie === undefined ? n : choisie, fin = n === v.etapes.length - 1, c = Object.assign(V.a(id, k), { numero: A.parId[id].numero }), R = Tresors.a(id, k), coffre = R ? '<div class="coffre">' + R.svg + '<p><b>' + T(R.nom) + '</b><span>' + T(R.dit) + '</span><small>Au combat : ' + T(R.effet) + '</small></p></div>' : '';
    zone.innerHTML = entete(V.a(id, n).nom) + '<div class="chemin">' + v.etapes.map((e, i) => i <= n ? '<button type="button" data-k="' + i + '" aria-pressed="' + (i === k) + '"><img src="images/' + (e.image || id + '-' + i) + '.webp" alt="">' + (Tresors.a(id, i) ? Tresors.a(id, i).svg : '') + '<span>' + T(e.titre) + '</span></button>' : '<div class="secret"><b>?</b><span>' + (i === n + 1 ? 'Ensuite' : 'Plus tard') + '</span></div>').join('<i aria-hidden="true">›</i>') + '</div>' +
      '<div class="etude"><div class="grande">' + A.carte(c) + '</div><div class="mots"><h3>' + T(c.surnom) + '</h3><p class="idee">' + T(c.decrit) + '</p><p>' + T(c.fait) + '</p>' + coffre + '<div class="actions"><button type="button" class="rond ecoute" aria-label="Écouter">🔊</button>' +
      (fin ? '<span class="deja">Toute son histoire est là</span>' : '<button type="button" class="gros or va">' + (R ? 'Gagner son prochain trésor' : 'Faire évoluer') + '</button>') + '<a class="source" href="' + T(c.source) + '" target="_blank" rel="noopener">Source</a></div></div></div>';
    A.un('.revenir', zone).onclick = () => aller(''); A.tous('.chemin button', zone).forEach(b => { b.onclick = () => vie(id, +b.dataset.k); });
    const dit = c.surnom + '. ' + c.decrit + ' ' + c.fait; A.un('.ecoute', zone).onclick = () => A.redire(dit); A.ecran(dit);
    const va = A.un('.va', zone); if (va) va.onclick = async () => {
      const lot = [() => v.etapes[n].q.concat(v.etapes[n].decrit + ' ' + v.etapes[n].fait)], x = calcul(v.calcul); if (x) lot.push(x);
      if (!(await epreuve(V.a(id, n).surnom, lot, () => vie(id)))) return;
      const avant = V.a(id, n); V.monter(id); Joueurs.points(10); document.dispatchEvent(new Event('points')); const neuf = Tresors.a(id, n + 1); fete(neuf ? A.parId[id].nom + ' gagne un trésor' : A.parId[id].nom + ' évolue', [{ avant, apres: A.parId[id] }], null, () => vie(id), '', neuf);
    };
  }
  // la question de savoir qui va avec la personne : la sienne si l'enfant l'a déjà comprise, sinon la dernière comprise dans ce savoir ; rien pour qui n'a rien commencé
  function calcul(cle) {
    if (!cle) return null;
    const s = Object.keys(V.savoirs).filter(x => V.savoirs[x].cases.some(c => c.id === cle))[0], l = V.savoirs[s].cases, k = Math.min(l.findIndex(c => c.id === cle), V.ou(s) - 1);
    for (let i = k; i >= 0; i--) if (window.Exercices[l[i].id]) return window.Exercices[l[i].id];
    return null;
  }

  // ---- les questions : rend vrai quand chacune a eu sa bonne réponse
  function epreuve(titre, lot, quitter) {
    return new Promise(fin => {
      const total = lot.length; let faites = 0;
      const f = document.createElement('div'); f.className = 'epreuve'; const ranger = A.fenetre(f, titre, () => sortir());
      const sortir = () => { A.taire(); ranger(); fin(false); quitter(); };
      const poser = () => {
        const q = lot[0]();
        f.innerHTML = '<div class="q-carte"><div class="q-haut"><span>' + points(faites, total) + '</span><button type="button" class="petit sortir">Revoir la carte</button></div><p class="q-texte">' + T(q[0]) + '</p><div class="q-choix">' + A.melange([1, 2, 3]).map(i => [i, q[i]]).map(([i, x]) => '<button type="button" data-ok="' + (i === 1 ? 1 : '') + '">' + T(x) + '</button>').join('') + '</div><div class="q-suite" aria-live="polite"></div></div>';
        A.un('.sortir', f).onclick = sortir; A.ecran(q[0] + ' ' + [q[1], q[2], q[3]].join(', ou ') + ' ?');
        const bs = A.tous('.q-choix button', f);
        bs.forEach(b => { b.onclick = () => {
          const juste = !!b.dataset.ok; bs.forEach(x => { x.disabled = true; if (x.dataset.ok) x.classList.add('juste'); else if (x === b) x.classList.add('faux'); }); A.son(juste);
          const suite = () => { if (lot.length) poser(); else { ranger(); fin(true); } };
          if (juste) { faites++; lot.shift(); A.un('.q-haut span', f).innerHTML = points(faites, total); setTimeout(suite, 900); }
          else { lot.push(lot.shift()); A.un('.q-suite', f).innerHTML = '<p>' + T(q[4] || 'La bonne réponse est ' + q[1] + '. On réessaie avec d’autres nombres.') + '</p><button type="button" class="gros or">Continuer</button>'; A.un('.q-suite button', f).onclick = suite; A.ecran(q[4] || 'La bonne réponse est ' + q[1]); }
        }; });
        bs[0].focus({ preventScroll: true });
      };
      poser();
    });
  }

  // ---- la carte se transforme
  function fete(titre, cartes, neuve, suite, raison, neuf) {
    const f = document.createElement('div'); f.className = 'fete'; const ranger = A.fenetre(f, titre, () => fermer()), fermer = () => { ranger(); suite(); };
    f.innerHTML = '<h2>' + T(titre) + '</h2><div class="scene-evo">' + cartes.map(x => '<div class="mue"><div class="recto">' + A.carte(x.avant) + '</div><div class="verso">' + A.carte(x.apres) + '</div></div>').join('') + (neuve ? '<div class="arrivee">' + A.carte(neuve) + '</div>' : '') + '</div>' + (neuf ? '<div class="coffre neuf">' + neuf.svg + '<p><b>' + T(neuf.nom) + '</b><span>' + T(neuf.dit) + '</span><small>Au combat : ' + T(neuf.effet) + '</small></p></div>' : '') + '<p>' + T(neuf ? 'Il est à ' + cartes[0].apres.nom + ' pour toujours.' : neuve ? neuve.nom + ' rejoint ton album. ' + raison : cartes.length && cartes[0].apres.sorte === 'perso' ? 'Plus de PV, et une nouvelle attaque : ' + cartes[0].apres.attaque + '.' : cartes.length && cartes[0].apres.effet.energie ? cartes[0].apres.nom + ' change d’âge.' : cartes.length ? 'Ton pouvoir est plus fort.' : 'Tu avances d’une étape.') + '</p><button type="button" class="gros or">Continuer</button>';
    A.son(true); A.un('.gros', f).onclick = fermer; A.un('.gros', f).focus({ preventScroll: true }); A.ecran(titre + ' !');
  }

  window.addEventListener('hashchange', ouvrir);
  document.addEventListener('joueur', () => { if (pret) A.demarrer(() => aller('')); });
  A.barre('evolution.html');
  A.demarrer(() => { pret = true; ouvrir(); });
})();
