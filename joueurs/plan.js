/* Le plan des missions d'un jeu : on voit tout avant d'entrer, on touche la mission que l'on veut. Un seul plan pour tous les jeux qui entraient droit dans une mission.
 * PlanDuJeu.ouvrir({ titre, phrase, fond, series: [{ nom, ici, ouvrir }], missions: [{ nom, quoi, image }], faits: [rangs], suite: rang ou -1, choisir(i), retour })
 *   image : du SVG en texte, ou un élément (canvas). defs : les dégradés dont ces SVG ont besoin (le plan ne voit pas ceux de la page). suite : la carte qui brille. Rien n'est jamais fermé.
 * PlanDuJeu.faits(jeu, serie, n) : les missions réussies ; tant que rien n'est noté, les n premières. noter(…, i) en ajoute une ; vider(…) repart de zéro.
 * PlanDuJeu.manque(faits, total, debut) : la première mission pas encore réussie à partir de « debut », ou -1.
 * Les robots des jeux qui jouent les missions de suite posent window.PLAN_DIRECT : le plan ne s'ouvre pas. Le plan a son robot : joueurs/outils/plan.js. */
(function (R) {
  'use strict';
  var CLE = 'jeux-plan', hote = null, touche = null;
  function lire() { try { var x = JSON.parse(localStorage.getItem(CLE)); return x && typeof x === 'object' && !Array.isArray(x) ? x : {}; } catch (e) { return {}; } }
  function ecrire(x) { try { localStorage.setItem(CLE, JSON.stringify(x)); } catch (e) { /* le plan vivra le temps de la page */ } }
  function suite(n) { var l = []; for (var i = 0; i < n; i++) l.push(i); return l; }
  function faits(jeu, serie, n) { var l = lire()[jeu + '.' + serie]; return Array.isArray(l) ? l.filter(function (i, k) { return i >= 0 && i % 1 === 0 && l.indexOf(i) === k; }) : suite(n || 0); }
  function noter(jeu, serie, i, n) { var l = faits(jeu, serie, n), x = lire(); if (l.indexOf(i) < 0) l.push(i); x[jeu + '.' + serie] = l; ecrire(x); return l; }
  function vider(jeu, serie) { var x = lire(); x[jeu + '.' + serie] = []; ecrire(x); }
  function manque(l, total, debut) { for (var i = debut || 0; i < total; i++) if (l.indexOf(i) < 0) return i; return -1; }
  function insec(t) { return String(t).replace(/<[^>]+>/g, '').replace(/'/g, '’').replace(/ ([?!:;»])/g, '\u00a0$1').replace(/« /g, '«\u00a0'); }
  function fermer() { if (touche) document.removeEventListener('keydown', touche, true); touche = null; if (hote) hote.remove(); hote = null; }
  var STYLE = '<style>:host{all:initial}*{box-sizing:border-box}'
    + '.p{position:absolute;inset:0;overflow:auto;display:flex;flex-direction:column;gap:14px;padding:16px max(16px,env(safe-area-inset-right)) 18px max(16px,env(safe-area-inset-left));font:700 18px/1.15 "Baloo 2",Baloo,Nunito,system-ui,sans-serif;color:#1d2340;background:var(--f);-webkit-tap-highlight-color:transparent}'
    + 'button{font:inherit;color:inherit;cursor:pointer;margin:0;border:0;touch-action:manipulation}button:focus-visible{outline:4px solid #fff;outline-offset:2px;box-shadow:0 0 0 8px #1d2340}'
    + '.h{flex:none;display:flex;align-items:center;gap:14px;color:#fff;max-width:1300px;width:100%;margin:0 auto}.h div{flex:1;min-width:0}h2{margin:0;font-size:30px;line-height:1.05;font-weight:800}.h p{margin:2px 0 0;font-size:18px;opacity:.94}'
    + '.r{flex:none;width:52px;height:52px;border-radius:50%;background:#fff;display:grid;place-items:center}.r svg{width:28px;height:28px}.n{flex:none;background:#fff;color:#1d2340;border-radius:99px;padding:9px 16px;white-space:nowrap}'
    + '.s{flex:none;display:flex;flex-wrap:wrap;gap:8px;max-width:1300px;width:100%;margin:0 auto}.s button{flex:1 1 auto;min-height:48px;border-radius:99px;padding:8px 18px;background:rgba(255,255,255,.2);color:#fff}.s .on{background:#fff;color:#1d2340}'
    + '.g{flex:1 0 auto;display:grid;gap:14px;grid-template-columns:repeat(5,minmax(0,1fr));grid-auto-rows:minmax(150px,1fr);max-width:1300px;max-height:760px;width:100%;margin:0 auto;padding:0;list-style:none}li{display:flex;min-width:0}'
    + '.k{position:relative;flex:1;min-width:0;display:flex;flex-direction:column;align-items:center;justify-content:center;gap:7px;padding:12px 10px;border-radius:22px;background:#fffaf0;box-shadow:0 5px 0 rgba(0,0,0,.28);text-align:center}.k:active{transform:translateY(3px);box-shadow:0 2px 0 rgba(0,0,0,.28)}'
    + '.i{position:relative;flex:1 1 60px;min-height:56px;width:100%;pointer-events:none}.i>*{position:absolute;left:50%;top:50%;transform:translate(-50%,-50%);max-width:100%;max-height:100%}.i>svg{height:100%;width:100%}.i>canvas,.i>.c{border-radius:14px}.i>.d{display:flex;justify-content:center;align-items:center;gap:4px;height:100%;width:100%}.d svg{height:100%;min-width:0;flex:0 1 auto;max-width:46%}'
    + '.t{flex:none;font-size:19px;overflow-wrap:break-word;max-width:100%}.q{flex:none;font-size:15px;color:#4c5475;max-width:100%}'
    + '.b{position:absolute;left:8px;top:8px;min-width:32px;height:32px;border-radius:99px;background:#1d2340;color:#fff;display:grid;place-items:center;font-size:17px;z-index:1}.v{position:absolute;right:8px;top:8px;width:32px;height:32px;border-radius:50%;background:#2f9e6e;display:grid;place-items:center;z-index:1}.v svg{width:20px;height:20px}'
    + '.fait{background:#e4f7ec}.ici{background:#fff0b8;box-shadow:0 0 0 5px #ffc83a,0 9px 0 rgba(0,0,0,.28);animation:b 1.8s ease-in-out infinite}.ici .b{background:#c23b22}@keyframes b{50%{transform:scale(1.025)}}@media(prefers-reduced-motion:reduce){.ici{animation:none}}'
    + '@media(max-width:899px){.g{max-height:none}}@media(max-width:899px) and (orientation:portrait){.g{grid-template-columns:repeat(2,minmax(0,1fr));grid-auto-rows:minmax(132px,1fr)}}'
    + '@media(min-width:900px) and (orientation:portrait){.g{grid-template-columns:repeat(3,minmax(0,1fr));max-height:none}}'
    + '@media(max-width:480px){.p{padding:10px 10px 14px;gap:10px}.h{gap:10px}h2{font-size:23px}.h p{font-size:16px}.g{gap:10px}.s button{padding:6px 12px;font-size:16px;min-height:44px}.t{font-size:17px}.n{padding:7px 12px;font-size:16px}.r{width:46px;height:46px}}'
    + '@media(max-height:480px) and (orientation:landscape){.p{padding-top:8px;gap:8px}.h p{display:none}h2{font-size:23px}.r{width:44px;height:44px}.s{flex-wrap:nowrap}.s button{min-height:44px;padding:4px 14px}.g{gap:10px;grid-auto-rows:minmax(126px,1fr)}.k{padding:8px 6px;gap:3px;border-radius:16px}.t{font-size:16px}.q{font-size:14px}.b,.v{left:5px;top:5px;min-width:26px;height:26px;font-size:15px}.v{left:auto;right:5px;width:26px}}</style>';
  function ouvrir(o) {
    fermer(); hote = document.createElement('div'); hote.id = 'plan-jeu'; hote.style.cssText = 'position:fixed;inset:0;z-index:2147470000'; var r = hote.attachShadow({ mode: 'open' }), n = o.missions.length, fini = o.missions.filter(function (m, i) { return o.faits.indexOf(i) >= 0; }).length;
    r.innerHTML = STYLE + (o.defs ? '<svg width="0" height="0" style="position:absolute" aria-hidden="true"><defs>' + o.defs + '</defs></svg>' : '') + '<div class="p" role="dialog" aria-modal="true" aria-labelledby="h"><div class="h"><button type="button" class="r" aria-label="Revenir à l’accueil du jeu"><svg viewBox="0 0 24 24" aria-hidden="true"><path d="M3 11.5 12 4l9 7.5M6 10v9h12v-9" fill="none" stroke="#1d2340" stroke-width="2.6" stroke-linecap="round" stroke-linejoin="round"/></svg></button><div><h2 id="h"></h2><p></p></div><span class="n"></span></div><div class="s" role="group" aria-label="Les séries"></div><ol class="g"></ol></div>';
    var q = function (s) { return r.querySelector(s); }; q('.p').style.setProperty('--f', o.fond || '#1d2340'); q('h2').textContent = insec(o.titre); q('p').textContent = insec(o.phrase || ''); q('.n').textContent = fini + '\u00a0/\u00a0' + n; q('.n').setAttribute('aria-label', fini + ' missions réussies sur ' + n);
    if ((o.series || []).length > 1) o.series.forEach(function (s) { var b = document.createElement('button'); b.type = 'button'; b.textContent = insec(s.nom); if (s.ici) { b.className = 'on'; b.setAttribute('aria-current', 'true'); } b.onclick = function () { if (!s.ici) s.ouvrir(); }; q('.s').appendChild(b); }); else q('.s').remove();
    o.missions.forEach(function (m, i) {
      var li = document.createElement('li'), b = document.createElement('button'), im = document.createElement('span'), ok = o.faits.indexOf(i) >= 0; b.type = 'button'; b.className = 'k' + (ok ? ' fait' : '') + (i === o.suite ? ' ici' : '');
      b.setAttribute('aria-label', insec('Mission ' + (i + 1) + ' : ' + m.nom + (m.quoi ? ', ' + m.quoi : '') + (ok ? ', réussie' : i === o.suite ? ', la prochaine' : ''))); b.innerHTML = '<span class="b">' + (i + 1) + '</span>' + (ok ? '<span class="v"><svg viewBox="0 0 24 24"><path d="M5 13l5 5 9-11" fill="none" stroke="#fff" stroke-width="4" stroke-linecap="round" stroke-linejoin="round"/></svg></span>' : '');
      im.className = 'i'; if (typeof m.image === 'string') im.innerHTML = m.image; else if (m.image) im.appendChild(m.image); b.appendChild(im);
      [['t', m.nom], ['q', m.quoi]].forEach(function (x) { if (!x[1]) return; var s = document.createElement('span'); s.className = x[0]; s.textContent = insec(x[1]); b.appendChild(s); });
      b.onclick = function () { fermer(); o.choisir(i); }; li.appendChild(b); q('.g').appendChild(li);
    });
    function sortir() { fermer(); o.retour(); } q('.r').onclick = sortir;
    touche = function (e) { if (document.getElementById('joueurs-fil')) return; if (e.key === 'Escape') { e.stopPropagation(); sortir(); } else if (e.key === 'Tab') { var l = r.querySelectorAll('button'), a = r.activeElement; if (e.shiftKey && a === l[0]) { e.preventDefault(); l[l.length - 1].focus(); } else if (!e.shiftKey && a === l[l.length - 1]) { e.preventDefault(); l[0].focus(); } } };
    document.addEventListener('keydown', touche, true); document.body.appendChild(hote); var c = q('.ici') || q('.k'); c.focus({ preventScroll: true }); if (c.getBoundingClientRect().bottom > innerHeight) c.scrollIntoView({ block: 'center' });
  }
  R.PlanDuJeu = { ouvrir: ouvrir, fermer: fermer, ouvert: function () { return !!hote; }, direct: function () { return !!R.PLAN_DIRECT; }, faits: faits, noter: noter, vider: vider, manque: manque };
  if (typeof module === 'object') module.exports = R.PlanDuJeu;
})(typeof window === 'undefined' ? globalThis : window);
