/* Le programme de la journée : de vrais cours à de vraies heures, réglés par un parent (agenda-parents.js), et un rappel doux par-dessus le jeu ouvert.
 * Ce n'est jamais une contrainte : rien n'est fermé, rien n'est perdu, un oubli ne se dit pas. Tout reste sur l'appareil.
 * Gardé dans joueurs-agenda-ID : { l: [{ i, n nom, j: [jours, 0 = dimanche], h: 'HH:MM', a: minutes d'avance, q: ce qu'il faut prendre, u: dossier du jeu à ouvrir ('' : cela se fait en vrai) }],
 *   muet: 1 si le rappel ne parle pas, vus: { 'AAAA-MM-JJ': { i: 1 prévenu avant, 2 prévenu à l'heure, 3 parti } }, fois: combien de départs à l'heure }.
 * joueurs.js ne charge ce fichier que si un joueur de l'appareil a un programme. Le calcul (moment, jour, ics) ne touche pas à la page : verifier-agenda.js le rejoue. */
(function (g) {
  'use strict';
  var CLE = 'joueurs-agenda-', JOURS = ['dimanche', 'lundi', 'mardi', 'mercredi', 'jeudi', 'vendredi', 'samedi'], ICS = ['SU', 'MO', 'TU', 'WE', 'TH', 'FR', 'SA'], APRES = 10, MAX = 20, S = null;
  try { S = g.localStorage; } catch (e) { /* mémoire refusée : pas de programme */ }
  function deux(n) { return (n < 10 ? '0' : '') + n; }
  function cle(d) { return d.getFullYear() + '-' + deux(d.getMonth() + 1) + '-' + deux(d.getDate()); }
  function minutes(h) { var m = /^(\d\d):(\d\d)$/.exec(h || ''); return m && +m[1] < 24 && +m[2] < 60 ? m[1] * 60 + +m[2] : -1; }
  function heure(h) { var m = minutes(h); return Math.floor(m / 60) + '\u00a0h' + (m % 60 ? '\u00a0' + deux(m % 60) : ''); }
  function propre(x) {      // une ligne relue, ou null : ce qui vient d'une sauvegarde n'est jamais cru sur parole
    if (!x || typeof x !== 'object') return null; var n = String(x.n || '').trim().slice(0, 40), j = (Array.isArray(x.j) ? x.j : []).filter(function (d, i, l) { return d >= 0 && d < 7 && d % 1 === 0 && l.indexOf(d) === i; }).sort();
    if (!n || !j.length || minutes(x.h) < 0) return null;
    return { i: String(x.i || '').replace(/\W/g, '').slice(0, 20) || 'a' + minutes(x.h), n: n, j: j, h: x.h, a: Math.max(0, Math.min(60, Math.round(+x.a) || 0)), q: String(x.q || '').trim().slice(0, 80), u: /^[\w-]+$/.test(x.u || '') ? x.u : '' };
  }
  function lire(id) { var d = null; try { d = JSON.parse(S.getItem(CLE + id)); } catch (e) { /* illisible : vide */ } d = d && typeof d === 'object' ? d : {}; return { l: (Array.isArray(d.l) ? d.l : []).map(propre).filter(Boolean).slice(0, MAX), muet: d.muet ? 1 : 0, vus: d.vus && typeof d.vus === 'object' ? d.vus : {}, fois: Math.max(0, Math.round(+d.fois) || 0) }; }
  function ecrire(id, d) { try { if (!d.l.length && !d.fois) S.removeItem(CLE + id); else S.setItem(CLE + id, JSON.stringify(d)); return true; } catch (e) { return false; } }
  function jour(d, quand) { return d.l.filter(function (x) { return x.j.indexOf(quand.getDay()) >= 0; }).sort(function (a, b) { return minutes(a.h) - minutes(b.h); }); }
  // ce qu'il faut rappeler maintenant : { x la ligne, reste: minutes avant (0 : c'est l'heure) }, ou null. Un rappel avant, un à l'heure ; dix minutes après, on se tait
  function moment(d, quand) {
    var t = quand.getHours() * 60 + quand.getMinutes(), v = d.vus[cle(quand)] || {}, r = null;
    jour(d, quand).forEach(function (x) { var m = minutes(x.h) - t, vu = v[x.i] || 0; if (r || vu > 2 || m < -APRES || m > x.a) return; if (m > 0 ? !vu : vu < 2) r = { x: x, reste: Math.max(0, m) }; }); return r;
  }
  // etat : 1 ou 2 prévenu, 3 parti. Rend vrai si l'on part à l'heure (cinq minutes de grâce)
  function noter(id, x, etat, quand) {
    var d = lire(id), k = cle(quand), v = d.vus[k] || {}, bien = false, vieux = Object.keys(d.vus).sort();
    if (etat === 3 && v[x.i] !== 3) { bien = quand.getHours() * 60 + quand.getMinutes() <= minutes(x.h) + 5; if (bien) d.fois++; }
    v[x.i] = Math.max(v[x.i] || 0, etat); d.vus[k] = v; while (vieux.length > 13) delete d.vus[vieux.shift()]; ecrire(id, d); return bien;
  }
  // un fichier d'agenda (RFC 5545) : le téléphone sonne même quand le site est fermé. L'heure est celle de l'appareil, sans fuseau
  function ics(d, quand) {
    function texte(t) { return t.replace(/[\\;,]/g, '\\$&').replace(/\r?\n/g, ' '); }
    function pli(l) { var r = '', n = 0; Array.from(l).forEach(function (c) { var o = unescape(encodeURIComponent(c)).length; if (n + o > 73) { r += '\r\n '; n = 1; } r += c; n += o; }); return r; }
    var L = ['BEGIN:VCALENDAR', 'VERSION:2.0', 'PRODID:-//Curiopolis//Programme//FR', 'CALSCALE:GREGORIAN'], fait = quand.toISOString().replace(/[-:]/g, '').replace(/\.\d+/, '');
    d.l.forEach(function (x) {
      var p = new Date(quand.getFullYear(), quand.getMonth(), quand.getDate()); while (x.j.indexOf(p.getDay()) < 0) p.setDate(p.getDate() + 1);
      L.push('BEGIN:VEVENT', 'UID:' + x.i + '-' + x.h.replace(':', '') + '@curiopolis', 'DTSTAMP:' + fait, 'DTSTART:' + cle(p).replace(/-/g, '') + 'T' + x.h.replace(':', '') + '00', 'RRULE:FREQ=WEEKLY;BYDAY=' + x.j.map(function (q) { return ICS[q]; }).join(','), 'SUMMARY:' + texte(x.n));
      if (x.q) L.push('DESCRIPTION:' + texte(x.q)); L.push('BEGIN:VALARM', 'ACTION:DISPLAY', 'DESCRIPTION:' + texte(x.n), 'TRIGGER:-PT' + x.a + 'M', 'END:VALARM', 'END:VEVENT');
    });
    return L.concat('END:VCALENDAR').map(pli).join('\r\n') + '\r\n';
  }

  /* ---------- ce qui se voit ---------- */
  function el(n, c, t) { var e = document.createElement(n); if (c) e.className = c; if (t !== undefined) e.textContent = t; return e; }
  function nom(t) { var e = el('span', 'ag-nom', t); e.setAttribute('translate', 'no'); return e; }      // ce qu'un parent a écrit ne se traduit pas
  function horloge(h) { var m = minutes(h), a = m % 60 * 6, b = m % 720 / 2, i, t = ''; for (i = 0; i < 12; i++) t += '<path d="M24 5v' + (i % 3 ? 3 : 5) + '" transform="rotate(' + i * 30 + ' 24 24)" stroke="#1d2340" stroke-width="2"/>'; return '<svg viewBox="0 0 48 48" width="48" height="48" aria-hidden="true"><circle cx="24" cy="24" r="21.500" fill="#fff" stroke="#1d2340" stroke-width="3"/>' + t + '<g stroke-linecap="round"><path d="M24 24V13" stroke="#1d2340" stroke-width="4" transform="rotate(' + b + ' 24 24)"/><path d="M24 24V8" stroke="#d5502a" stroke-width="3" transform="rotate(' + a + ' 24 24)"/></g></svg>'; }
  function style() {
    if (document.getElementById('ag-style')) return; var s = el('style'); s.id = 'ag-style';
    s.textContent = '#ag-rappel{position:fixed;z-index:2147483000;left:50%;top:calc(8px + env(safe-area-inset-top,0px));transform:translateX(-50%);box-sizing:border-box;width:min(440px,calc(100vw - 16px));padding:12px 14px;border:3px solid #1d2340;border-radius:22px;background:#fff8ec;color:#1d2340;font:600 18px/1.25 "Baloo 2",system-ui,sans-serif;text-align:left;box-shadow:0 8px 24px rgba(29,35,64,.35)}#ag-rappel .ag-haut{display:flex;gap:12px;align-items:center}#ag-rappel svg{flex:none}#ag-rappel b{display:block;font-size:20px}#ag-rappel p{margin:2px 0 0;font-size:17px}#ag-rappel .ag-nom{overflow-wrap:anywhere}#ag-rappel .ag-bas{display:flex;gap:8px;margin-top:10px}#ag-rappel button{flex:1;min-height:48px;padding:4px 12px;border:3px solid #1d2340;border-radius:16px;background:#fff;color:inherit;font:inherit;font-weight:700;cursor:pointer}#ag-rappel .ag-oui{background:#ffc93c}'
      + '.ag-jour{list-style:none;margin:0;padding:0;display:grid;gap:8px}.ag-jour li{display:flex;align-items:center;gap:12px;padding:8px 12px;border-radius:16px;background:#fff}.ag-jour svg{flex:none}.ag-jour b,.ag-jour small{display:block}.ag-jour b{overflow-wrap:anywhere;font-size:19px}.ag-jour small{font-size:16px}.ag-jour .ag-passe{opacity:.62}.ag-jour .ag-la{background:#ffe9b0}';
    document.head.appendChild(s);
  }
  function dans(n) { return n <= 0 ? 'C’est l’heure' : n === 1 ? 'Dans 1 minute' : 'Dans ' + n + ' minutes'; }
  var ouvert = null;
  function rappeler(j, d, r, plusieurs) {
    style(); var b = el('div'), x = r.x, haut = el('div', 'ag-haut'), mots = el('div'), t = el('b'), bas = el('div', 'ag-bas'), oui = el('button', 'ag-oui', x.u ? 'On y va\u00a0!' : 'J’y vais\u00a0!'), non = el('button', '', r.reste ? 'Dans un moment' : 'Fermer');
    b.id = 'ag-rappel'; b.setAttribute('role', 'status'); haut.innerHTML = horloge(x.h); mots.appendChild(el('span', 'ag-quand', dans(r.reste))); t.appendChild(nom(x.n)); mots.appendChild(t);
    if (plusieurs) { var q = el('p'); q.appendChild(nom(j.nom)); mots.insertBefore(q, mots.firstChild); }
    if (x.q) { var p = el('p'); p.appendChild(el('span', '', 'À prendre\u00a0:')); p.appendChild(document.createTextNode(' ')); p.appendChild(nom(x.q)); mots.appendChild(p); } else if (r.reste) mots.appendChild(el('p', '', 'Finis tranquillement ce que tu fais.'));
    haut.appendChild(mots); oui.type = non.type = 'button'; bas.appendChild(oui); bas.appendChild(non); b.appendChild(haut); b.appendChild(bas);
    function fermer() { b.remove(); ouvert = null; }
    ['pointerdown', 'touchstart', 'mousedown', 'click', 'keydown'].forEach(function (n) { b.addEventListener(n, function (e) { e.stopPropagation(); }); });      // le jeu dessous ne reçoit pas ces touches
    non.onclick = fermer;
    oui.onclick = function () { var bien = noter(j.id, x, 3, new Date()); if (x.u) { location.href = g.Joueurs.ICI + '../' + x.u + '/'; return; } bas.remove(); mots.textContent = ''; mots.appendChild(el('b', '', bien ? 'À l’heure\u00a0! Amuse-toi bien.' : 'Amuse-toi bien\u00a0!')); setTimeout(fermer, 2600); };
    noter(j.id, x, r.reste ? 1 : 2, new Date()); document.body.appendChild(b); ouvert = { b: b, r: r, id: j.id };
    if (!d.muet && g.speechSynthesis && g.SpeechSynthesisUtterance) try { var u = new SpeechSynthesisUtterance(dans(r.reste) + ' : ' + x.n + '.'); u.lang = 'fr-FR'; u.rate = 0.95; speechSynthesis.speak(u); } catch (e) { /* sans voix */ }
  }
  function regarder() {
    if (!document.body || document.hidden) return; var J = g.Joueurs, l = J ? J.liste() : [], quand = new Date(), i, d, r, a = J && J.actif(), n = l.filter(function (j) { return lire(j.id).l.length; }).length;
    if (a) l = l.filter(function (j) { return j.id === a.id; }).concat(l.filter(function (j) { return j.id !== a.id; }));
    if (ouvert) {      // il est resté ouvert : le temps passe, il le dit
      var m = minutes(ouvert.r.x.h) - quand.getHours() * 60 - quand.getMinutes(), e = ouvert.b.querySelector('.ag-quand'); if (m < -APRES) { ouvert.b.remove(); ouvert = null; } else { if (e && e.dataset.m !== String(m)) { e.dataset.m = m; e.textContent = dans(m); if (m <= 0) noter(ouvert.id, ouvert.r.x, 2, quand); } return; }
    }
    for (i = 0; i < l.length; i++) { d = lire(l[i].id); r = moment(d, quand); if (r) return rappeler(l[i], d, r, n > 1); }
  }
  function commencer() { if (commencer.oui) return; commencer.oui = 1; regarder(); setInterval(regarder, 10000); document.addEventListener('visibilitychange', regarder); }
  // la journée de l'enfant, dans sa page. Rend faux s'il n'a pas de programme
  function journee(ou, id) {
    var d = lire(id), quand = new Date(), t = quand.getHours() * 60 + quand.getMinutes(), l = jour(d, quand), v = d.vus[cle(quand)] || {}, u; ou.textContent = ''; if (!d.l.length) return false; style();
    if (!l.length) { ou.appendChild(el('p', '', 'Rien de prévu aujourd’hui. La journée est à toi\u00a0!')); return true; }
    u = el('ul', 'ag-jour'); var suivant = l.filter(function (x) { return minutes(x.h) >= t - APRES && v[x.i] !== 3; })[0];
    l.forEach(function (x) { var li = el('li', x === suivant ? 'ag-la' : minutes(x.h) < t ? 'ag-passe' : ''), m = el('div'), b = el('b'), s = el('small', '', heure(x.h)), r = minutes(x.h) - t; li.innerHTML = horloge(x.h); b.appendChild(nom(x.n)); m.appendChild(b); m.appendChild(s); if (x === suivant && r <= 60) m.appendChild(el('small', '', dans(r))); if (x.u) { var a = el('a', 'bouton', 'Jouer'); a.href = '../' + x.u + '/'; li.appendChild(m); li.appendChild(a); a.style.marginLeft = 'auto'; } else li.appendChild(m); u.appendChild(li); });
    ou.appendChild(u); if (d.fois) ou.appendChild(el('p', 'note', d.fois === 1 ? '1 départ à l’heure' : d.fois + ' départs à l’heure')); return true;
  }
  g.Agenda = { CLE: CLE, JOURS: JOURS, MAX: MAX, lire: lire, ecrire: ecrire, propre: propre, jour: jour, moment: moment, noter: noter, ics: ics, heure: heure, minutes: minutes, cle: cle, commencer: commencer, journee: journee, regarder: regarder };
})(typeof window !== 'undefined' ? window : globalThis);
