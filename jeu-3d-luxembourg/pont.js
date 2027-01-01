/* Le pont Adolphe : au fond de la vallée de la Pétrusse, sous le pont Adolphe. Trois secrets ici, et trois choses à finir sur place.
 * Le lieu en 3D : monde-pont.js ; les calculs et les textes : secrets-pont.js ; le déroulé commun : joueurs/secrets3d.js.
 * Gardé : luxembourg-v1 { faits } ; luxembourg-v1-journal { muet, vrai: { pas: [nombre, centimètres], arches: 1, tram: 1 } }. Ce que l'enfant déclare avoir fait là-bas attend le oui d'un parent (joueurs/missions.js). */
import { ouvrir, LIEUX, THREE, V } from './monde-pont.js?v=7';
import { surPlace } from './surplace.js?v=2';
import { jouer } from '../joueurs/secrets3d.js?v=10';
const S = window.Secrets, CLE = 'luxembourg-v1'; let M = null, E = null;
const DESSINS = { arc: '<path d="M7 40V28a17 17 0 0 1 34 0v12M17 40V29a7 7 0 0 1 14 0v11M24 11v11M10 19l9 6M38 19l-9 6" fill="none" stroke="#1d2340" stroke-width="4" stroke-linecap="round" stroke-linejoin="round"/>', bois: '<path d="M4 38a10 14 0 0 1 20 0M24 38a10 14 0 0 1 20 0M4 12h32" fill="none" stroke="#1d2340" stroke-width="4.500" stroke-linecap="round"/><path d="M33 5l9 7-9 7z" fill="#1d2340"/>', pas: '<ellipse cx="13" cy="31" rx="7" ry="4.500" fill="#1d2340"/><ellipse cx="33" cy="20" rx="7" ry="4.500" fill="#1d2340"/><path d="M5 42H43M5 38v8M24 38v8M43 38v8" stroke="#1d2340" stroke-width="3.500" stroke-linecap="round"/>' };

/* ---------- le plan : le pont vu de côté, ses vraies mesures ---------- */
function planche() {
  const y = m => 60 - m, d = S.ARCHE / 2, g = []; for (let i = 0; i <= 40; i++) { const x = -d + 2 * d * i / 40; g.push(x.toFixed(1) + ' ' + y(8 + 31 * (1 - Math.pow(Math.abs(x) / d, 2.3))).toFixed(1)); } const cote = s => `M${s * 69.4} ${y(20)}V${y(27.6)}A10.8 10.8 0 0 ${s < 0 ? 1 : 0} ${s * 47.8} ${y(27.6)}V${y(6)}H${s * 69.4}z`;
  return `<svg viewBox="-92 -6 184 92" role="img" aria-label="Le pont : 153 mètres de long, 42 mètres de haut, une grande arche de 85 mètres"><path d="M-92 ${y(41)}H-78Q-52 ${y(34)} -40 ${y(6)}Q-32 ${y(0)} 0 ${y(0)}T40 ${y(6)}Q52 ${y(34)} 78 ${y(41)}H92V86H-92z" fill="#7da05a"/><path d="M-76.500 ${y(42)}H76.500V${y(20)}H69V${y(8)}H42.300L${g.reverse().join('L')}V${y(8)}H-69V${y(20)}H-76.500z" fill="#d9c08d"/>${[-1, 1].map(s => `<path d="${cote(s)}" fill="#8fae70"/>`).join('')}<path d="M-88 ${y(42)}H88" stroke="#1d2340" stroke-width="2"/><g stroke="#1d2340" stroke-width=".9" fill="none"><path d="M-76.500 5H76.500M-76.500 2v6M76.500 2v6M-42.300 ${y(8)}V72M42.300 ${y(8)}V72M-42.300 69H42.300M0 ${y(0)}V${y(42)}"/></g><g font-size="9" font-weight="800" fill="#1d2340" text-anchor="middle"><text y="2">153 m</text><text y="79">85 m</text><text x="13" y="${y(17)}">42 m</text></g></svg>`;
}

/* ---------- à finir sur place : ce que l'écran ne peut pas donner ---------- */
const enPlus = surPlace({ cle: CLE, E: () => E, ou: 'Le vrai pont est à Luxembourg-ville. Vas-y un jour avec un grand : on descend dans la vallée à pied.',
  liste: [['pas', 'Mesurer la passerelle avec mes pas', 'Traverse-la avec un grand, du côté des piétons, et compte.'], ['arches', 'Me mettre sous le pont et lever la tête', 'Entre les deux arches, que vois-tu ? Dessine-le ou prends-le en photo.'], ['tram', 'Écouter passer le tram, les yeux fermés', 'D’en bas, l’entends-tu avant de le voir ? Trouve pourquoi.']],
  formulaire: { k: 'pas', html: v => `<label>Mes pas <input id="mPas" inputmode="numeric" maxlength="4" autocomplete="off" value="${v.pas ? +v.pas[0] : ''}"></label><label>Un pas (cm) <input id="mCm" inputmode="numeric" maxlength="3" autocomplete="off" value="${v.pas ? +v.pas[1] : ''}"></label>`, note: () => {
    const p = parseInt(document.getElementById('mPas').value, 10), c = parseInt(document.getElementById('mCm').value, 10); if (!(p > 0 && p < 5000 && c > 9 && c < 200)) return { dit: 'Il faut deux nombres : combien de pas, et la longueur d’un pas en centimètres.' };
    const r = S.juger(p, c), m = E.nb(Math.round(r.metres * 10) / 10), d = p + ' × ' + c + ' cm = ' + m + ' m. La vraie passerelle mesure 154 m : '; return r.bien ? { bon: true, garde: [p, c], note: p + ' pas de ' + c + ' cm : ' + m + ' m', dit: d + 'quelle belle mesure !' } : { garde: [p, c], dit: d + 'il y a ' + r.ecart + ' m d’écart. ' + (r.trop ? 'Tes pas étaient peut-être plus courts.' : 'Tes pas étaient peut-être plus longs, ou tu en as oublié.') + ' Mesure ton pas encore une fois !' }; } } });

/* ---------- les trois gestes ---------- */
function gestes(e) {
  E = e; const { $, VITE, demander, reussir, aider, minute, son, note, noter, ajuster } = E;
  const vueArc = { c: LIEUX.arc.clone().add(V(0, 1.25, 0)), d: V(-.18, .16, 1), l: 2.3, h: 1.6 }, vuePont = { c: V(0, 20, 5), d: V(.16, .02, 1), l: 50, h: 27, f: 45 };
  const boutons = l => `<div class="actes">${l.map(([a, t, c]) => `<button type="button" class="gros ${c || 'clair'}" data-a="${a}">${t}</button>`).join('')}</div>`, s = v => VITE ? .05 : E.calme ? .3 : v;
  const verrou = v => document.querySelectorAll('#geste button, #geste input').forEach(b => { b.disabled = v; });
  // enlever le bois : l'arc tient, ou tombe, selon le calcul
  const essai = (arc, charges, complet, remettre) => {
    verrou(true); $('aide').hidden = true; const c = complet ? S.chemin(arc, charges) : null, A = M.arc; son.craque();
    M.animer(s(.9), k => { A.bois.position.y = -.35 * k; }, () => { A.bois.visible = false; M.ombrer(); if (c) { A.trace(c.ligne); son.fer(); if (!E.rates) noter(true); $('question').textContent = 'Elle tient toute seule !'; $('geste').innerHTML = ''; ajuster(); minute(reussir, 2600); return; }
      A.tomber(); M.heros.mine('surprise', 1.4); [0, .12, .3].forEach(q => note(130 - q * 90, q, .2, .06)); if (!E.rates) noter(false); E.rates++; minute(() => { M.animer(0, () => {}, null); remettre(); verrou(false); M.ombrer(); }, 1500); });
  };
  return {
    arc(n) {
      const A = M.arc; M.placer(LIEUX.arc.x - 2.6, LIEUX.arc.z + .9, 2.2); M.plan(vueArc); if (E.niv === 0) {
        const arc = S.faire(0); let g = 0, d = 0, cle = false; const vu = i => i < g || i > 8 - d || i === 4 && cle, mettre = () => { A.montrer(arc, vu); M.ombrer(); }; mettre(); demander(n.q); $('geste').innerHTML = boutons([['g', 'À gauche'], ['d', 'À droite'], ['o', 'Enlever le bois', 'or']]); ajuster();
        $('geste').onclick = e => { const b = e.target.closest('[data-a]'); if (!b || b.disabled) return; const a = b.dataset.a; if (a === 'o') { essai(arc, [], cle, () => { mettre(); aider(n.aide); }); return; }
          const x = a === 'g' ? g : d, y = a === 'g' ? d : g; if (x === 4) { if (y === 4 && !cle) { cle = true; A.voir(vu); son.bon(); M.ombrer(); aider('La dernière pierre est posée. Enlève le bois !'); return; } son.touche(); aider(cle ? 'Toutes les pierres sont là. Enlève le bois !' : 'Ce côté est fini. Va de l’autre côté.'); return; }
          if (x - y >= 2) { son.non(); aider('Le bois penche ! Pose aussi des pierres de l’autre côté.'); return; } if (a === 'g') g++; else d++; $('aide').hidden = true; A.voir(vu); note(200 + (g + d) * 26, 0, .1, .06); M.ombrer(); };
      } else if (E.niv === 1) {
        const F = S.ARCS[1]; let p = F.depart; const mettre = () => A.montrer(S.faire(1, p)); mettre(); demander(n.q); const px = u => 100 + u * 62, ch = Array.from({ length: 25 }, (_, i) => { const u = -1 + i / 12; return [px(u), 8 + S.chaine(F.demi, F.h, u) * 41]; }), trait = () => { let t = ''; for (let i = 0; i <= 40; i++) { const u = -1 + i / 20; t += (i ? 'L' : 'M') + (310 + u * 62).toFixed(1) + ' ' + (96 - F.h * (1 - Math.pow(Math.abs(u), p)) * 41).toFixed(1); } return t; };
        $('geste').innerHTML = `<svg id="chaine" viewBox="0 0 410 104" role="img" aria-label="À gauche une chaîne pend entre deux clous ; à droite la forme de ton arche">${ch.map(c => `<ellipse cx="${c[0].toFixed(1)}" cy="${c[1].toFixed(1)}" rx="4.500" ry="3.500" fill="none" stroke="#6b7480" stroke-width="2.500"/>`).join('')}<circle cx="38" cy="8" r="5"/><circle cx="162" cy="8" r="5"/><path id="mienne" d="${trait()}" fill="none" stroke="#c08a4e" stroke-width="9" stroke-linecap="round"/></svg><div class="regle"><svg viewBox="0 0 40 40" width="36" height="36" aria-hidden="true"><path d="M5 35L20 6l15 29" fill="none" stroke="#1d2340" stroke-width="5" stroke-linejoin="round" stroke-linecap="round"/></svg><input id="forme" type="range" min="${F.min}" max="${F.max}" step="0.05" value="${p}" aria-label="La forme de l’arche, du toit pointu à la boîte"><svg viewBox="0 0 40 40" width="36" height="36" aria-hidden="true"><path d="M6 35V8h28v27" fill="none" stroke="#1d2340" stroke-width="5" stroke-linejoin="round" stroke-linecap="round"/></svg></div>` + boutons([['o', 'Enlever le bois', 'or']]); ajuster();
        $('forme').oninput = e => { p = +e.target.value; mettre(); $('mienne').setAttribute('d', trait()); $('aide').hidden = true; }; $('forme').onchange = () => M.ombrer();
        $('geste').onclick = e => { if (!e.target.closest('[data-a]') || e.target.closest('[data-a]').disabled) return; essai(S.faire(1, p), [], true, () => { mettre(); if (E.rates > 1) { const L = []; for (let i = 0; i <= 24; i++) { const u = -1 + i / 12; L.push([u * F.demi, S.chaine(F.demi, F.h, u)]); } A.trace(L); } aider(E.rates > 1 ? n.aide + ' La ligne jaune, c’est la chaîne retournée.' : p > 2.4 ? 'Trop carrée : le haut est plat, il s’écroule. Essaie une autre forme.' : 'Trop pointue : les côtés sont droits, ils se cassent. Essaie une autre forme.'); }); };
      } else {
        const F = S.ARCS[2], arc = S.faire(2); let i = 0; const mettre = () => { A.montrer(arc); A.sac(0, F.charge); A.sac(1, i); }; mettre(); demander(n.q); $('geste').innerHTML = `<div class="regle"><input id="sac" type="range" min="0" max="8" step="1" value="0" aria-label="La place du deuxième sac, de gauche à droite"></div>` + boutons([['o', 'Enlever le bois', 'or']]); ajuster();
        $('sac').oninput = e => { i = +e.target.value; A.sac(1, i); $('aide').hidden = true; note(300 + i * 30, 0, .06, .03); }; $('sac').onchange = () => M.ombrer();
        $('geste').onclick = e => { const b = e.target.closest('[data-a]'); if (!b || b.disabled) return; essai(arc, [[F.charge, F.poids], [i, F.poids]], true, () => { mettre(); aider(i <= 3 ? n.aide : 'C’est trop loin : le bord pousse mal vers le bas. Rapproche-toi un peu du milieu.'); }); };
      }
    },
    bois(n) {
      const C = M.chantier; M.plan(vuePont); if (E.niv) { C.ouvrir(); C.montrer(E.niv === 1 ? 1 : 2); demander(n.q, n); return; }
      C.ouvrir(); let ou = 0, haut = true, occupe = false; const fait = [false, false]; demander(n.q); $('geste').innerHTML = boutons([['p', 'Poser les pierres'], ['b', 'Baisser le bois'], ['g', 'Glisser le bois'], ['d', 'Démonter le bois']]); ajuster();
      const dit = t => { E.rates++; son.non(); aider(t); }, faire = () => { occupe = true; verrou(true); $('aide').hidden = true; }, fini = () => { occupe = false; verrou(false); };
      $('geste').onclick = e => { const b = e.target.closest('[data-a]'); if (!b || occupe) return; const a = b.dataset.a;
        if (a === 'p') { if (fait[ou]) dit('Cette arche est déjà finie. Il faut le bois de l’autre côté.'); else if (!haut) dit('Le bois est trop bas pour porter les pierres. Remonte-le.'); else { faire(); let k = 0; const j = E.jeton, toc = () => { if (j === E.jeton && occupe) { note(200 + k++ % 5 * 24, 0, .08, .05); setTimeout(toc, 190); } }; if (!VITE) toc(); C.pierres(ou, s(3.4), () => { fait[ou] = true; fini(); son.fer(); if (fait[0] && fait[1]) { verrou(true); noter(E.rates < 3); $('question').textContent = 'Deux arches, un seul bois !'; minute(reussir, 1800); } else aider('La première arche tient toute seule. Et l’autre ?'); }); } }
        if (a === 'b') { faire(); haut = !haut; son.craque(); C.lever(haut ? 0 : -3.4, s(1.2), () => { b.textContent = haut ? 'Baisser le bois' : 'Remonter le bois'; fini(); }); }
        if (a === 'g') { if (haut && fait[ou]) dit('Le bois est coincé sous les pierres ! Baisse-le d’abord.'); else { faire(); ou = 1 - ou; son.craque(); C.glisser(ou, s(2.2), fini); } }
        if (a === 'd') dit('Le démonter, puis tout refaire de l’autre côté ? Ce serait deux fois le même travail. Cherche mieux.'); };
    },
    pas(n) {
      if (E.niv) { if (E.niv === 1) M.plan({ c: V(0, 34, 0), d: V(.35, -.3, 1), l: 34, h: 13, f: 40 }); else M.plan({ c: LIEUX.pas.clone().add(V(2.500, .7, 0)), d: V(0, .3, 1), l: 3.3, h: 1.4 }); demander(n.q, n); return; }
      const total = S.RUBAN / S.PAS; let k = 0, occupe = false; M.debutPas(); M.plan({ c: LIEUX.pas.clone().add(V(2.500, .65, 0)), d: V(0, .34, 1), l: 3.2, h: 1.3 }); demander(n.q); $('geste').innerHTML = boutons([['u', 'Un pas', 'or']]); ajuster();
      $('geste').onclick = e => { if (!e.target.closest('[data-a]') || occupe || k >= total) return; occupe = true; k++; note(k % 2 ? 330 : 392, 0, .1, .05); M.marche(k, s(.42), () => { occupe = false; if (k === total) { $('geste').innerHTML = ''; demander(n.suite, n); } }); };
    } };
}
jouer({ cle: CLE, S, dessins: DESSINS, planche, enPlus, ouvrir, vue: { c: V(0, 22, 0), d: V(.28, .16, 1), l: 82, h: 36, f: 45 }, gestes, pret: m => { M = m; }, repos: () => M.repos(), nettoyer: () => { M.repos(); document.getElementById('geste').onclick = null; }, reussi: () => {},
  mots: { plan: 'Le pont Adolphe', retour: 'Retour dans la vallée', revoila: 'Te revoilà ! La vallée est à toi.', sans: 'Le pont ne peut pas se dessiner ici : cet appareil n’affiche pas la 3D, ou le réseau est coupé.' } });
