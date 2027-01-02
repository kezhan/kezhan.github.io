/* Le petit cinéma : lire une vidéo de liste.js sans quitter le site, et en proposer une de temps en temps après une réussite.
 *   Cinema.lire(video)       le lecteur officiel de YouTube (youtube-nocookie.com), en grand. Il n'est chargé qu'à ce moment ; il ne peut pas ouvrir d'autre page
 *                            (sandbox) et il se ferme tout seul à la fin : l'enfant ne tombe pas sur d'autres vidéos.
 *   Cinema.proposer(jeu, j)  appelé par joueurs/joueurs.js quand l'enfant revient au sommaire, à l'île ou au village après une réussite, jamais pendant un jeu. Une petite
 *                            carte, jamais une vidéo qui part seule : une fois par jour et par jeu, deux fois par jour en tout, jamais deux fois la même en un mois, et selon le niveau de l'enfant.
 * Le parent ferme tout dans son espace (« Les vidéos ») : la clé joueurs-videos vaut alors « non ». */
var Cinema = (function () {
  var ICI = (document.currentScript ? document.currentScript.src : '').replace(/lecteur\.js.*$/, '') || '../videos/', S = null, JOUR = 864e5; try { S = window.localStorage; } catch (e) { /* mémoire fermée */ }
  function lireCle(c, d) { try { return JSON.parse(S.getItem(c)) || d; } catch (e) { return d; } }
  function ferme() { try { return S.getItem('joueurs-videos') === 'non'; } catch (e) { return false; } }
  function duree(s) { return s < 100 ? s + ' secondes' : Math.round(s / 60) + ' minutes'; }
  function ombre(id, css, html) {
    var h = document.createElement('div'); h.id = id; var r = h.attachShadow ? h.attachShadow({ mode: 'open' }) : h;
    r.innerHTML = '<style>*{box-sizing:border-box;font-family:"Baloo 2",system-ui,sans-serif}button{min-height:52px;padding:0 20px;border:3px solid #1d2340;border-radius:18px;background:#fff;color:#1d2340;font-size:19px;font-weight:800;cursor:pointer}'
      + 'button.oui{background:#f6c85f}button:focus-visible{outline:4px solid #4a7bd8;outline-offset:2px}' + css + '</style>' + html;
    document.body.appendChild(h); return { h: h, q: function (s) { return r.querySelector(s); } };
  }
  // Nos films portent leur titre et leurs phrases dessinés en français. Sur une page dans une autre langue, deux bandes de la couleur du fond les couvrent, et la page y récrit le texte (traduit par joueurs/langues.js). z entoure l'image, au même format.
  function legender(z, v) {
    var E = window.VIDEOS_ECRITS && VIDEOS_ECRITS[v[0]]; if (!etranger() || !E) return null; var c = document.createElement('div'), un = function (g, h, l, t, px, texte) { var d = document.createElement('div'); d.style.cssText = 'position:absolute;display:flex;align-items:center;justify-content:center;text-align:center;background:#fff8ec;color:#1d2340;font-weight:700;font-style:normal;line-height:1.08;padding:0 2%;left:' + g + '%;top:' + h + '%;width:' + l + '%;height:' + t + '%;font-size:' + px + 'cqw'; d.textContent = texte; c.appendChild(d); return d; };
    c.className = 'legende'; c.setAttribute('aria-hidden', 'true'); c.style.cssText = 'position:absolute;inset:0;overflow:hidden;border-radius:inherit;pointer-events:none;container-type:inline-size'; z.appendChild(c);
    var h = un(0, 0, 100, 15, 4.6, v[1]), b = un(0, 81, 100, 19, 3.6, E[0]), m = E.slice(1).map(function (x) { var d = un(x[1], x[2], x[3], x[4], 5, x[5]); d.style.visibility = 'hidden'; return [x[0], d]; });
    return function (t, phrase, reste) { h.textContent = reste > 1 ? v[1] : ''; b.textContent = reste > 1 ? phrase : ''; m.forEach(function (x) { x[1].style.visibility = t >= x[0] && reste > 1 ? '' : 'hidden'; }); };
  }
  function lire(v, fini) {
    if (document.getElementById('cinema')) return; var nous = v[3] === 'm';
    var o = ombre('cinema', ':host{position:fixed;inset:0;z-index:2147483600}.f{position:absolute;inset:0;display:flex;flex-direction:column;gap:10px;padding:max(10px,env(safe-area-inset-top)) max(10px,env(safe-area-inset-right)) max(10px,env(safe-area-inset-bottom)) max(10px,env(safe-area-inset-left));background:#12162e;color:#fff}'
      + '.h{display:flex;align-items:center;gap:12px}h2{flex:1;min-width:0;margin:0;font-size:clamp(17px,2.6vw,25px);line-height:1.15}.e{flex:1;min-height:0;display:grid;place-items:center;container-type:size}iframe,video{width:min(100cqw,177.78cqh);aspect-ratio:16/9;border:0;border-radius:16px;background:#000}.cadre{position:relative;border-radius:16px;width:min(100cqw,177.78cqh);aspect-ratio:16/9}.cadre video{display:block;width:100%;height:100%}'
      + '.b{text-align:center}.b p{font-size:24px;font-weight:800;margin:0 0 16px}.s{margin:0;font-size:15px;opacity:.8}@media (max-height:430px){.s{display:none}}',
      '<div class="f" role="dialog" aria-modal="true"><div class="h"><h2></h2><button class="oui">Fermer</button></div><div class="e"></div><p class="s"></p></div>');
    var avant = document.activeElement, e = o.q('.e'), f = document.createElement(nous ? 'video' : 'iframe'), t, dites = -1, cadre = null, ecrit = null;
    o.q('h2').textContent = v[1]; o.q('.f').setAttribute('aria-label', v[1]); o.q('.s').textContent = nous ? 'Touche le film pour l’arrêter ou le reprendre.' : 'Une vidéo de « ' + VIDEOS_SOURCES[v[3]] + ' », lue sur YouTube.';
    if (nous) film(); else youtube();
    function youtube() {
    f.title = v[1]; f.allow = 'autoplay; encrypted-media; fullscreen; picture-in-picture'; f.allowFullscreen = true; f.referrerPolicy = 'strict-origin-when-cross-origin';
    f.setAttribute('sandbox', 'allow-scripts allow-same-origin allow-presentation');
    f.src = 'https://www.youtube-nocookie.com/embed/' + v[0] + '?autoplay=1&playsinline=1&rel=0&iv_load_policy=3&hl=fr&enablejsapi=1&origin=' + encodeURIComponent(location.origin); f.onload = function () { suivre(); t = setInterval(suivre, 700); setTimeout(function () { clearInterval(t); }, 20000); };
    }
    // notre film : lu ici, et chaque phrase écrite est aussi dite
    function film() {
      f.src = ICI + 'films/' + v[0] + '.mp4'; f.playsInline = true; f.style.cursor = 'pointer'; f.poster = ICI + 'films/' + v[0] + '.jpg'; f.setAttribute('aria-label', v[1]); f.onended = finie;
      fetch(ICI + 'films/' + v[0] + '.json').then(function (r) { return r.json(); }).then(function (d) {
        f.ontimeupdate = function () { var i = -1; d.paroles.forEach(function (p, k) { if (p[0] <= f.currentTime) i = k; }); if (ecrit && (f.currentTime || !f.paused)) ecrit(f.currentTime, i < 0 ? '' : d.paroles[i][1], d.duree - f.currentTime); if (i !== dites && !f.paused) { dites = i; if (i >= 0) parler(d.paroles[i][1]); } };
      }).catch(function () { /* sans paroles : elles sont écrites dans le film */ });
      // on touche le film pour l'arrêter ou le reprendre ; la phrase en cours est alors redite
      f.onpause = taire; f.onplay = function () { dites = -1; }; f.onclick = function () { if (f.paused) f.play(); else f.pause(); };
      setTimeout(function () { var p = f.play(); if (p && p.catch) p.catch(function () { f.controls = true; }); }, 0);
    }
    function taire() { try { speechSynthesis.cancel(); } catch (x) { /* pas de voix ici */ } }
    function parler(p) { taire(); if (f.muted || !f.volume) return; try { var u = new SpeechSynthesisUtterance(p); u.lang = 'fr-FR'; u.rate = 0.95; speechSynthesis.speak(u); } catch (x) { /* pas de voix ici */ } }
    function suivre() { try { f.contentWindow.postMessage('{"event":"listening","id":1,"channel":"widget"}', 'https://www.youtube-nocookie.com'); } catch (x) { /* pas encore */ } }
    function entendu(m) {
      if (m.origin !== 'https://www.youtube-nocookie.com' || m.source !== f.contentWindow) return; var d; try { d = JSON.parse(m.data); } catch (x) { return; }
      clearInterval(t); var i = d.info, etat = d.event === 'onStateChange' ? i : i && typeof i === 'object' ? i.playerState : null; if (etat === 0) finie();
    }
    function finie() {
      if (!f.parentNode) return; (cadre || f).remove(); try { var c = lireCle('joueurs-cinema', {}); c.vues = c.vues || {}; c.vues[v[0]] = Date.now(); S.setItem('joueurs-cinema', JSON.stringify(c)); } catch (x) { /* mémoire fermée */ }
      e.innerHTML = '<div class="b"><p>La vidéo est finie !</p><button class="oui">Retour</button> <button class="encore">Revoir</button></div>'; e.querySelector('.oui').onclick = sortir; e.querySelector('.encore').onclick = function () { sortir(); lire(v, fini); }; e.querySelector('.oui').focus();
    }
    function sortir() { clearInterval(t); if (nous) { f.pause(); taire(); } window.removeEventListener('message', entendu); document.removeEventListener('keydown', touche, true); o.h.remove(); if (avant && avant.focus) avant.focus(); if (fini) fini(); }
    function touche(k) { if (k.key === 'Escape') { k.stopPropagation(); sortir(); } }
    window.addEventListener('message', entendu); document.addEventListener('keydown', touche, true); o.q('button').onclick = sortir; if (nous) { cadre = document.createElement('div'); cadre.className = 'cadre'; cadre.appendChild(f); e.appendChild(cadre); ecrit = legender(cadre, v); } else e.appendChild(f); o.q('button').focus();
  }
  function etranger() { return !!(window.Langues && Langues.active); }      // un enfant qui ne joue pas en français : la carte ne lui propose que nos films, dits dans sa langue
  function choisir(jeu, niveau, vues) {
    var t = Date.now(), l = VIDEOS.filter(function (v) { return (' ' + v[6] + ' ').indexOf(' ' + jeu + ' ') >= 0 && v[4] <= niveau + 1 && v[2] < 400 && (!etranger() || v[3] === 'm') && !(vues[v[0]] > t - 30 * JOUR); });
    l.sort(function (a, b) { return (b[3] === 'm') - (a[3] === 'm') || Math.abs(a[4] - niveau) - Math.abs(b[4] - niveau); }); return l[0] || null;
  }
  function proposer(jeu, j, niveau) {
    if (!S || ferme() || navigator.onLine === false || document.getElementById('cinema') || document.getElementById('cinema-carte')) return;
    var c = lireCle('joueurs-cinema', {}), jour = new Date().toDateString(), p = c[j.id]; if (!p || p.jour !== jour) p = { jour: jour, n: 0, jeux: {} };
    p.jeux[jeu] = (p.jeux[jeu] || 0) + 1; c[j.id] = p; c.vues = c.vues || {};
    var v = p.jeux[jeu] < 100 && p.n < 2 ? choisir(jeu, niveau, c.vues) : null;
    if (v) { p.jeux[jeu] = 100; p.n++; c.vues[v[0]] = Date.now(); }
    try { S.setItem('joueurs-cinema', JSON.stringify(c)); } catch (e) { return; } if (v) carte(v);
  }
  function carte(v) {
    var o = ombre('cinema-carte', ':host{position:fixed;left:0;right:0;bottom:max(12px,env(safe-area-inset-bottom));z-index:2147483500;display:flex;justify-content:center;pointer-events:none}'
      + '.c{pointer-events:auto;display:flex;align-items:center;gap:14px;width:min(560px,calc(100vw - 24px));padding:12px 16px;border:3px solid #1d2340;border-radius:24px;background:#fff8ec;color:#1d2340;box-shadow:0 12px 34px rgba(29,35,64,.35);animation:m .3s ease-out}'
      + 'svg{flex:none;width:58px;height:58px}.t{flex:1;min-width:0}p{margin:0;font-size:16px;line-height:1.2}b{display:block;font-size:19px;line-height:1.15;margin:2px 0 8px}.r{display:flex;flex-wrap:wrap;gap:8px}button{min-height:48px;font-size:18px;padding:0 16px}@keyframes m{from{transform:translateY(40px);opacity:0}}@media (prefers-reduced-motion:reduce){.c{animation:none}}',
      '<div class="c" role="group" aria-label="Une vidéo"><svg viewBox="0 0 58 58" aria-hidden="true"><circle cx="29" cy="29" r="26" fill="#f6c85f" stroke="#1d2340" stroke-width="3"/><path d="M23 18l18 11-18 11z" fill="#1d2340"/></svg><div class="t"><p></p><b></b><div class="r"><button class="oui">Regarder</button><button class="non">Plus tard</button></div></div></div>');
    o.q('p').textContent = 'Une petite vidéo de ' + duree(v[2]) + ' ?'; o.q('b').textContent = v[1];
    var t = setTimeout(function () { o.h.remove(); }, 15000);
    o.q('.oui').onclick = function () { clearTimeout(t); o.h.remove(); lire(v); }; o.q('.non').onclick = function () { clearTimeout(t); o.h.remove(); };
  }
  return { lire: lire, proposer: proposer, ferme: ferme, duree: duree, choisir: choisir, legender: legender };
})();
