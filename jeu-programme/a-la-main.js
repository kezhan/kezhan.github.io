/* Répondre à la main, au doigt ou au stylet : une question de temps en temps, dans toutes les classes. jeu.js choisit la question (une par feuille au plus, jamais au contrôle),
 * et chaque geste qui s'y prête dit comment il reçoit une réponse écrite : zone.ecrit = function (texte) { … }.
 *   Gestes.aLaMain(q, prog) : les réponses à écrire (la première est la bonne), ou null quand la question ne s'y prête pas ou que la réponse est longue
 *   Gestes.ecrireALaMain(zone, reponse, o) : l'invitation à écrire, à la place du clavier ; reponse(texte, r) quand l'enfant valide ce que le cahier a lu.
 *     o : bons, consigne, voix, image, autre (le nom du clavier), clavier (oui : le clavier d'abord), choisi(oui : le clavier), bas (où poser le petit bouton), dire, actif, tic
 *     oral (oui : un enfant qui ne lit pas : des dessins sans mots, la voix dit le reste)
 *     r (../ecriture/lire.js) : sens « juste » ou « faux », forme { ch, texte } ou null. Ce que le module n'arrive pas à lire n'arrive jamais ici.
 *   Gestes.montrerLettre(lieu, r, dire) : après une réponse juste, le geste de la lettre la moins réussie, et de quoi la refaire
 * Le module ../ecriture/ (environ 200 Ko) ne se charge que lorsque l'enfant touche le crayon. */
(function (monde) {
  'use strict';
  var G = monde.Gestes, ICI = typeof document !== 'undefined' && document.currentScript ? document.currentScript.src.replace(/[^\/]*$/, '') : '', charge = null;
  function ech(t) { return String(t).replace(/&/g, '&amp;').replace(/</g, '&lt;').replace(/"/g, '&quot;'); }
  var CRAYON = '<svg viewBox="0 0 24 24" aria-hidden="true"><path d="M4 20l1-5L16 4l4 4L9 19zM14 6l4 4"/></svg>', TOUCHES = '<svg viewBox="0 0 24 24" aria-hidden="true"><path d="M3 6h18v12H3zM7 10h.01M11 10h.01M15 10h.01M18 10h.01M8 14h8"/></svg>', CARTES = '<svg viewBox="0 0 24 24" aria-hidden="true"><path d="M4 7h9v13H4zM8 7V4h12v13h-7"/></svg>', OUI = '<svg viewBox="0 0 24 24" aria-hidden="true"><path d="M4 13l5 5L20 6"/></svg>';

  var LETTRES = /lettres? (manquent|se cache|se tait)|faut-il écrire dans ce (mot|verbe)/;
  G.aLaMain = function (q, prog) {
    var fr = /francais$/.test(prog.id), gs = /^\w+-gs-/.test(prog.id), o, t = '', l = /^fr-cp/.test(prog.id) ? 6 : 8;
    if (q.type === 'nombre') t = String(q.bon); else if (q.type === 'ecrire') { l = 8; if (q.bons.every(function (b) { return /^[a-zà-ÿœ]{2,8}$/.test(b); })) return q.bons.slice(); }
    else if (q.type === 'poser' && !q.phrase) { var j = 0; t = q.cases ? q.cases.map(function (c) { return c === '?' ? q.bon[j++] : c; }).join('') : q.bon.join(''); }
    else if (q.type === 'choix') { o = q.options[q.bon]; if (gs && /^\d+$/.test(o.n || '') && !/^Touche (?!le nombre )/.test(q.dit)) t = o.n; else if (fr && LETTRES.test(q.dit) && /^[a-zà-ÿœ]{1,3}$/.test(o.t || '')) t = o.t; }
    return /^\d{1,3}$/.test(t) || /^[a-zà-ÿœ]+$/.test(t) && t.length <= l ? [t] : null;
  };
  // ce que la question demande quand on écrit : « Touche le nombre six. » devient « Écris le nombre six. »
  G.consigneMain = function (t) { return t.replace(/^Touche /, 'Écris ').replace(/^Écris le mot avec les lettres\./, 'Écoute, et écris le mot.'); };
  G.tactile = function () { return !!(navigator.maxTouchPoints > 0 || monde.matchMedia && matchMedia('(any-pointer: coarse)').matches); };

  function module() {
    if (monde.Ecriture) return Promise.resolve(); return charge || (charge = new Promise(function (ok, non) { var s = document.createElement('script'); s.src = ICI + '../ecriture/ecriture.js'; s.onload = ok; s.onerror = function () { charge = null; s.remove(); non(new Error('pas chargé')); }; document.head.appendChild(s); }));
  }
  // l'encre de l'enfant, en petit
  function encre(traits) {
    var x0 = 1e9, x1 = -1e9, y0 = 1e9, y1 = -1e9, i; traits.forEach(function (t) { for (i = 0; i < t.length; i += 3) { x0 = Math.min(x0, t[i]); x1 = Math.max(x1, t[i]); y0 = Math.min(y0, t[i + 1]); y1 = Math.max(y1, t[i + 1]); } });
    return '<svg class="encre" viewBox="' + [x0 - 14, y0 - 14, x1 - x0 + 28, y1 - y0 + 28].map(Math.round).join(' ') + '" role="img" aria-label="Ce que tu as écrit">' + traits.map(function (t) { var d = ''; for (i = 0; i < t.length; i += 3) d += (i ? 'L' : 'M') + t[i].toFixed(0) + ' ' + t[i + 1].toFixed(0); return '<path d="' + d + (t.length < 4 ? 'l1 0' : '') + '"/>'; }).join('') + '</svg>';
  }

  G.ecrireALaMain = function (zone, reponse, o) {
    var P = document.createElement('div'), bas = null, fini = false, r = null, occupe = false; P.className = 'main'; zone.insertBefore(P, zone.firstChild);
    function b(cls, ic, t, f) { var x = document.createElement('button'); x.type = 'button'; x.className = 'btn ' + cls; x.innerHTML = ic + (o.oral ? '' : '<span>' + t + '</span>'); if (o.oral) x.setAttribute('aria-label', t); x.addEventListener('click', function (e) { e.stopPropagation(); if (o.actif() && !occupe) f(); }); return x; }
    function peint(etat, note) {
      if (!P.isConnected && !fini) zone.insertBefore(P, zone.firstChild);      // un geste qui se redessine (les étiquettes d'un mot) vide la zone
      P.innerHTML = ''; if (bas) { bas.remove(); bas = null; } zone.classList.toggle('a-la-main', etat !== 'clavier'); document.getElementById('scene').classList.toggle('ecrit-main', etat !== 'clavier'); if (o.change) o.change(etat !== 'clavier'); if (fini) return;
      if (etat === 'clavier') { bas = b('clair crayon', CRAYON, 'À la main', function () { o.choisi(false); peint('invite'); ecrire(); }); o.bas.appendChild(bas); return; }
      if (note && !o.oral) { var n = document.createElement('p'); n.className = 'petit'; n.textContent = note; P.appendChild(n); }
      if (etat === 'lu') {
        var d = document.createElement('div'); d.className = 'lu'; d.innerHTML = encre(r.traits) + '<p>' + (o.oral ? '' : 'J’ai lu : ') + '<b>' + ech(r.lu) + '</b></p>'; P.appendChild(d); P.appendChild(b('valide', OUI, 'Vérifier', valider)); P.appendChild(b('clair crayon', CRAYON, 'Réécrire', ecrire));
      } else P.appendChild(b('or crayon grand', CRAYON, note ? 'Réécris-le' : 'Écris ta réponse', ecrire));
      P.appendChild(b('clair auclavier', /clavier/.test(o.autre) ? TOUCHES : CARTES, o.autre, function () { o.tic(); o.choisi(true); peint('clavier'); }));
    }
    function ecrire() {
      occupe = true; P.classList.add('charge'); r = null;
      module().then(function () { return monde.Ecriture.demande({ mot: o.bons[0], question: { bons: o.bons, consigne: o.consigne, voix: o.voix, autre: o.autre }, langue: 'fr', image: o.image, petit: o.petit }); }).catch(function () { return { indisponible: true }; }).then(function (x) {
        occupe = false; P.classList.remove('charge'); if (fini || !P.isConnected || !o.actif()) return;
        if (x.indisponible) { peint('clavier'); return; }      // hors ligne : le clavier marche toujours, et son choix d'avant n'est pas changé
        if (x.clavier) { o.choisi(true); peint('clavier'); return; } if (x.passe) { peint('invite'); return; }
        r = x; peint('lu'); var v = P.querySelector('.valide'); if (v) v.focus({ preventScroll: true }); o.dire(/^\d+$/.test(x.lu) ? 'J’ai lu ' + x.lu + '. C’est bien ça ?' : 'Regarde ce que j’ai lu. C’est bien ça ?');
      });
    }
    function valider() {
      var x = r; r = null; P.innerHTML = ''; zone.classList.remove('a-la-main'); document.getElementById('scene').classList.remove('ecrit-main'); reponse(x.lu, x); if (o.actif()) peint('invite', 'Pas encore.'); else finir();
    }
    // un vrai clavier : dès qu'on tape, c'est lui qui répond
    function touche(e) { if (!P.isConnected) { monde.removeEventListener('keydown', touche, true); return; } if (fini || occupe || e.metaKey || e.ctrlKey || !zone.classList.contains('a-la-main') || e.key.length !== 1 || e.key === ' ') return; peint('clavier'); }
    function finir() { fini = true; monde.removeEventListener('keydown', touche, true); P.remove(); if (bas) bas.remove(); }
    monde.addEventListener('keydown', touche, true); peint(o.clavier ? 'clavier' : 'invite'); return { finir: finir };
  };

  /* La réponse était juste : c'est acquis. Ici on parle seulement de la forme, d'une seule lettre, et l'enfant fait ce qu'il veut de ce conseil. */
  G.motForme = function (r) { var f = r.forme; return !f ? 'Et c’est bien écrit !' : !f.ch ? { petit: 'Essaie d’écrire un peu plus grand.', grand: 'Essaie d’écrire un peu plus petit.' }[f.code] || 'On te lit bien.' : f.code === 'miroir' ? 'On te lit bien. Ce chiffre regarde de l’autre côté :' : 'On te lit bien. Regarde comment se fait ' + (/\d/.test(f.ch) ? 'ce chiffre :' : 'cette lettre :'); };
  G.montrerLettre = function (lieu, r, dire) {
    var f = r.forme, d = document.createElement('div'); d.className = 'geste'; d.innerHTML = '<p>' + G.motForme(r) + '</p>'; lieu.appendChild(d); if (!f || !f.ch || !monde.Ecriture) return;
    var m = document.createElement('div'); m.innerHTML = monde.Ecriture.modele(f.ch, /\d/.test(f.ch) ? 'script' : 'lie', 'lettre'); [].forEach.call(m.querySelectorAll('path:not(.lg)'), function (p, i) { p.style.animationDelay = 0.4 + i * 1.1 + 's'; }); d.appendChild(m.firstChild);
    var x = document.createElement('button'); x.type = 'button'; x.className = 'btn clair crayon refaire'; x.innerHTML = CRAYON + '<span>Je m’entraine</span>'; d.appendChild(x);
    x.addEventListener('click', function () { monde.Ecriture.demande({ mot: f.ch, langue: 'fr', petit: true, exercice: true, style: /\d/.test(f.ch) ? 'script' : undefined }).then(function (y) { if (!y.bien || !d.isConnected) return; x.remove(); d.querySelector('p').textContent = 'Voilà un beau geste !'; dire('Voilà un beau geste !'); }); });
  };
  // un mot juste et bien formé est gardé comme partout : il ne paie qu'une fois (../ecriture/ecriture.js)
  G.garderMot = function (r) { if (/^[a-zà-ÿœ]{2,}$/.test(r.lu) && monde.Ecriture) monde.Ecriture.garde(r); };
  G.outils = (G.outils || []).concat(['aLaMain', 'consigneMain', 'tactile', 'ecrireALaMain', 'montrerLettre', 'motForme', 'garderMot']);
})(typeof window === 'undefined' ? global : window);
