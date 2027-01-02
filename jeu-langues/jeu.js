// L'école des langues : l'écran, les voix, le micro et ce que l'enfant sait déjà.
// Le luxembourgeois ne passe jamais par la voix de l'appareil (elle n'existe pas ou se trompe) : seulement de vrais enregistrements.
(function () {
  'use strict';
  window.Cahier.habiller(document.body, (window.Joueurs && Joueurs.possible && Joueurs.actif() || {}).age || 8, 'F', 'langues');      // the common style: letters, sizes and inks follow the age
  var D = window.Cours, L = window.Lecons, M = D.MOTS, CLE = 'ecole-langues-v1', $ = function (id) { return document.getElementById(id); };
  var etat = { v: 1, lecons: { lb: {}, de: {}, en: {}, zh: {} }, mots: { lb: {}, de: {}, en: {}, zh: {} }, niveau: 7 }, lang = 'lb', S = null, tour = 0;
  try { var lu = JSON.parse(localStorage.getItem(CLE) || 'null'); if (lu && lu.v === 1) L.TOUTES.forEach(function (l) { etat.lecons[l] = propre(lu.lecons && lu.lecons[l], function (x) { return x >= 1 && x <= 3; }); etat.mots[l] = propre(lu.mots && lu.mots[l], function (x) { return Array.isArray(x) && x[0] >= 0 && x[0] <= 6 && isFinite(x[1]); }); }); if (lu && lu.niveau >= 3 && lu.niveau <= 14) etat.niveau = lu.niveau; if (lu && lu.dessin) etat.dessin = 1; } catch (e) { /* partie abîmée : on recommence */ }
  function propre(o, ok) { var r = {}; if (o && typeof o === 'object') Object.keys(o).forEach(function (k) { if (ok(o[k])) r[k] = o[k]; }); return r; }
  function garde() { try { localStorage.setItem(CLE, JSON.stringify(etat)); } catch (e) { /* sans mémoire, on joue quand même */ } }
  function jour() { var d = new Date(); return Math.floor((d.getTime() - d.getTimezoneOffset() * 6e4) / 864e5); }
  // le niveau : celui du joueur s'il y en a un, sinon celui que ce jeu suit lui-même, de la même façon
  function niveau() { var d = window.Joueurs && Joueurs.difficulte ? Joueurs.difficulte() : null; return d || etat.niveau; }
  function resultat(juste) { if (window.Joueurs && Joueurs.difficulte && Joueurs.difficulte()) Joueurs.resultat(juste); else etat.niveau = Math.max(3, Math.min(14, etat.niveau + (juste ? .08 : -.24))); }
  function petit() { return niveau() < 6; }
  var h = Math.random, V = D.VRAIES || {};

  /* ---------- les voix ---------- */
  var son = new Audio(), fin = null, etrangeres = {}; son.preload = 'auto'; try { son.preservesPitch = true; } catch (e) { /* vieux navigateur */ }
  function tais() { var f = fin; fin = null; try { son.pause(); } catch (e) { /* rien ne jouait */ } if (window.speechSynthesis) speechSynthesis.cancel(); if (f) f(false); }
  function joue(l, id, lent) {
    return new Promise(function (ok) {
      var fini = false, t; function bout(x) { if (fini) return; fini = true; clearTimeout(t); if (fin === bout) fin = null; gesteAmi('repos'); ok(x !== false); }
      tais(); if (document.hidden) return ok(false); fin = bout; gesteAmi('parle'); son.src = 'audio/' + (V[id] ? 'lod' : l) + '/' + id + '.mp3'; son.playbackRate = lent ? .7 : 1; son.onended = function () { bout(true); }; son.onerror = function () { bout(false); };
      t = setTimeout(function () { bout(false); }, V[id] ? 14000 : 9000); var p = son.play(); if (p) p.catch(function () { bout(false); });
    });
  }
  function voixDe(code) { var v = []; try { v = speechSynthesis.getVoices() || []; } catch (e) { /* pas de voix */ } return v.filter(function (x) { return x.lang.replace('_', '-').toLowerCase() === code.toLowerCase(); })[0] || v.filter(function (x) { return x.lang.slice(0, 2).toLowerCase() === code.slice(0, 2); })[0]; }
  if (window.speechSynthesis) voixDe('fr-FR');
  function dis(texte, code) {
    return new Promise(function (ok) {
      var v, u, t, fini = false; function bout(x) { if (fini) return; fini = true; clearTimeout(t); if (fin === bout) fin = null; ok(x !== false); }
      tais(); if (!window.speechSynthesis || document.hidden) return ok(false); v = voixDe(code || 'fr-FR'); if (!v && code) return ok(false); fin = bout;
      u = new SpeechSynthesisUtterance(texte); u.lang = code || 'fr-FR'; if (v) u.voice = v; u.rate = .95; u.onend = function () { bout(true); }; u.onerror = function () { bout(false); }; t = setTimeout(function () { bout(false); }, 2500 + texte.length * 110); speechSynthesis.speak(u);
    });
  }
  function attends(ms) { return new Promise(function (ok) { setTimeout(ok, ms); }); }
  document.addEventListener('visibilitychange', function () { if (document.hidden) tais(); });
  window.addEventListener('pagehide', tais);
  var AC = null;
  function note(juste) {
    try { AC = AC || new (window.AudioContext || window.webkitAudioContext)(); if (AC.state === 'suspended') AC.resume(); (juste ? [659, 988] : [262, 220]).forEach(function (f, i) { var o = AC.createOscillator(), g = AC.createGain(), t = AC.currentTime + i * .11; o.type = 'triangle'; o.frequency.value = f; g.gain.setValueAtTime(.0001, t); g.gain.exponentialRampToValueAtTime(.13, t + .02); g.gain.exponentialRampToValueAtTime(.0001, t + .28); o.connect(g).connect(AC.destination); o.start(t); o.stop(t + .3); }); } catch (e) { /* sans bruitage */ }
  }

  /* ---------- les dessins ---------- */
  function esc(t) { return String(t).replace(/&/g, '&amp;').replace(/</g, '&lt;').replace(/>/g, '&gt;').replace(/"/g, '&quot;'); }
  // l'ami en volume (ami3d.js) : téléchargé à la première leçon, posé sur son dessin ; sans lui, le dessin suffit
  var A3 = null, A3v = null;
  function volume() { if (etat.dessin) return Promise.resolve(null); return A3v || (A3v = import('./ami3d.js').then(function (m) { return A3 = m.possible() ? m : null; }, function () { A3v = null; return null; })); }
  function enVolume(hote, l, n, or, g) { if (hote) volume().then(function (a) { if (a && !etat.dessin && hote.isConnected) a.montre(hote, L.LANGUES[l].ami + n, or).then(function (ok) { if (ok && g) a.geste(g); }); }); }
  function gesteAmi(g) { if (A3 && !etat.dessin) A3.geste(g); }
  function poseAmi(pose) {
    var s = stade(lang), H = $('ami'); if (A3 && !etat.dessin && A3.la(H, L.LANGUES[lang].ami + s.forme)) { if (pose) A3.geste(pose); return; }
    H.classList.remove('en3d'); H.innerHTML = ami(lang, pose); enVolume(H, lang, s.forme, s.legende, pose);
  }
  function image(id) {
    var e = M[id].e, x; if (/^#[0-9A-F]{6}$/i.test(e)) return '<svg class="tache" viewBox="0 0 100 100" aria-hidden="true"><path d="M50 8c16-6 32 6 34 22 12 8 14 26 3 36-2 18-22 28-37 20-16 8-36-3-37-21C1 54 4 36 17 29 19 14 34 3 50 8z" fill="' + e + '" stroke="#26314f" stroke-opacity=".35" stroke-width="3"/><ellipse cx="38" cy="30" rx="12" ry="7" fill="#fff" opacity=".45" transform="rotate(-25 38 30)"/></svg>';
    if (e[0] === '#') return '<b class="chiffre">' + e.slice(1) + '</b>';
    if (/^📅/.test(e)) { x = +e.slice(-1); return '<svg class="jour" viewBox="0 0 100 100" aria-hidden="true"><rect x="10" y="16" width="80" height="74" rx="12" fill="#fff" stroke="#26314f" stroke-width="4"/><path d="M10 38h80V28a12 12 0 0 0-12-12H22a12 12 0 0 0-12 12z" fill="#e2543b" stroke="#26314f" stroke-width="4"/>' + [1, 2, 3, 4, 5, 6, 7].map(function (i) { var cx = 22 + ((i - 1) % 4) * 18.700, cy = i < 5 ? 54 : 74; return '<circle cx="' + cx + '" cy="' + cy + '" r="' + (i === x ? 8.500 : 5) + '" fill="' + (i === x ? '#e2543b' : '#cfd6e6') + '"/>'; }).join('') + '</svg>'; }
    return '<span class="emo" aria-hidden="true">' + e + '</span>';
  }
  var DRAPEAUX = { lb: '<rect width="60" height="13.400" fill="#ed2939"/><rect y="13.300" width="60" height="13.400" fill="#fff"/><rect y="26.600" width="60" height="13.400" fill="#00a1de"/>', de: '<rect width="60" height="13.400" fill="#1b1b1b"/><rect y="13.300" width="60" height="13.400" fill="#d00"/><rect y="26.600" width="60" height="13.400" fill="#ffce00"/>', en: '<rect width="60" height="40" fill="#012169"/><path d="M0 0l60 40M60 0L0 40" stroke="#fff" stroke-width="8"/><path d="M0 0l60 40M60 0L0 40" stroke="#c8102e" stroke-width="3"/><path d="M30 0v40M0 20h60" stroke="#fff" stroke-width="13"/><path d="M30 0v40M0 20h60" stroke="#c8102e" stroke-width="7.500"/>', zh: '<rect width="60" height="40" fill="#de2910"/><path d="M11 4l1.800 5.400h5.700l-4.600 3.400 1.700 5.400-4.600-3.300-4.600 3.300 1.700-5.400-4.600-3.400h5.700z" fill="#ffde00"/><g fill="#ffde00"><circle cx="23" cy="4.500" r="1.900"/><circle cx="27" cy="9" r="1.900"/><circle cx="27" cy="14.500" r="1.900"/><circle cx="23" cy="19" r="1.900"/></g>' };
  function drapeau(l) { return '<svg class="drapeau" viewBox="0 0 60 40" role="img" aria-label="' + L.LANGUES[l].nom + '">' + DRAPEAUX[l] + '</svg>'; }
  // l'ami grandit avec les chapitres finis
  function stade(l) { return L.stade(l, etat.lecons[l]); }
  function forme(l, n, pose, or) { return '<img' + (or ? ' class="legende"' : '') + ' src="images/' + L.LANGUES[l].ami + n + '_' + (pose || 'face') + '.webp" alt="">'; }
  function ami(l, pose) { var s = stade(l); return forme(l, s.forme, pose, s.legende); }
  var PAYSAGES = { lb: ['chateau', 'arbre', 'buisson_fleuri', 'arbre_long'], de: ['montagne1', 'sapin', 'montagne2', 'sapin'], en: ['phare', 'maison', 'voilier', 'buisson_fleuri'], zh: ['montagne1', 'pagode', 'montagne2', 'bambou'] };
  function paysage(l) { return '<div class="paysage p-' + l + '"><i class="ciel"></i><i class="colline loin"></i>' + PAYSAGES[l].map(function (n, i) { return '<img class="d' + i + '" src="images/' + n + (/pagode|bambou/.test(n) ? '.svg' : '.webp') + '" alt="">'; }).join('') + '<img class="n1" src="images/nuage1.webp" alt=""><img class="n2" src="images/nuage3.webp" alt=""><i class="colline pres"></i></div>'; }
  function parleur(cls) { return '<svg class="hp ' + (cls || '') + '" viewBox="0 0 24 24" aria-hidden="true"><path d="M4 9v6h4l5 4V5L8 9H4z" fill="currentColor"/><path d="M16 8.500a5 5 0 0 1 0 7M18.500 6a8.500 8.500 0 0 1 0 12" fill="none" stroke="currentColor" stroke-width="2.200" stroke-linecap="round"/></svg>'; }
  function etoiles(n) { return '<span class="etoiles" aria-label="' + n + (n > 1 ? ' étoiles' : ' étoile') + '">' + [1, 2, 3].map(function (i) { return '<i class="' + (i <= n ? 'oui' : '') + '">★</i>'; }).join('') + '</span>'; }
  // le chinois s'affiche avec son pinyin : chaque syllabe au-dessus de son caractère
  function hanzi(t, p) { var s = p.split(' '), i = 0; return '<span class="hanzi" lang="zh-CN">' + Array.from(t.replace(/[_ ]/g, '')).map(function (c) { return /[。！？]/.test(c) ? c : '<ruby>' + c + '<rt>' + (s[i++] || '') + '</rt></ruby>'; }).join('') + '</span>'; }
  function mot(id, l) { l = l || lang; return l === 'zh' ? hanzi(M[id].zh, M[id].p) : '<span lang="' + l + '">' + esc(M[id][l]) + '</span>'; }
  // le pinyin de chaque caractère du cours, pour les étiquettes ; celui de la phrase d'abord (一 change de ton)
  var SYLLABE = {}; function apprend(t, p, o) { var s = p.split(' '); Array.from(t.replace(/[^\u4e00-\u9fff]/g, '')).forEach(function (c, i) { if (s[i]) o[c] = s[i]; }); return o; }
  Object.keys(D.PHRASES).forEach(function (k) { apprend(D.PHRASES[k].zh[0], D.PHRASES[k].p, SYLLABE); }); Object.keys(M).forEach(function (k) { if (!/T/.test(M[k].zh)) apprend(M[k].zh, M[k].p, SYLLABE); });
  function etiquette(x, q) { if (lang !== 'zh') return esc(x); var o = q.t === 'phrase' ? apprend(D.PHRASES[q.id].zh[0], D.PHRASES[q.id].p, {}) : apprend(M[q.id].zh, M[q.id].p, {}); return hanzi(x, Array.from(x).map(function (c) { return o[c] || SYLLABE[c] || ''; }).join(' ')); }
  function phraseEcrite(p) { return lang === 'zh' ? hanzi(p.zh[0], p.p) : esc(L.phrase(p[lang][0], lang)); }

  /* ---------- les écrans ---------- */
  function ecran(nom) {
    tour++; tais(); arreteMicro(); document.body.dataset.ecran = nom; document.body.dataset.lang = nom === 'accueil' ? '' : lang; ['accueil', 'carte', 'jeu', 'fin', 'carnet'].forEach(function (x) { $(x).hidden = x !== nom; });
    $('maison').hidden = nom === 'accueil'; $('retour').hidden = nom !== 'accueil'; $('avance').hidden = nom !== 'jeu'; $('reecouter').hidden = nom !== 'jeu' && !(petit() && (nom === 'accueil' || nom === 'carte')); $('feuille').hidden = true; $('decor').innerHTML = nom === 'accueil' ? '' : paysage(lang); window.scrollTo(0, 0);
  }
  function accueil() {
    S = null; ecran('accueil'); $('titre').textContent = '';
    $('portes').innerHTML = L.TOUTES.map(function (l) { var n = Object.keys(etat.mots[l]).length; return '<button type="button" class="porte" data-lang="' + l + '">' + paysage(l) + '<span class="ami">' + ami(l) + '</span><span class="nom">' + drapeau(l) + '<b lang="' + l + '">' + L.LANGUES[l].titre + '</b><small>' + (n ? n + (n > 1 ? ' mots appris' : ' mot appris') : 'Le ' + L.LANGUES[l].nom).replace('Le allemand', 'L’allemand').replace('Le anglais', 'L’anglais') + '</small></span></button>'; }).join('');
  }
  function carte() {
    S = null; ecran('carte'); var f = etat.lecons[lang], d = niveau(), vus = L.visibles(d, function (id) { var c = L.chapitre(id); return L.parties(c).some(function (p) { return f[id + p]; }); }), ici = vus.filter(function (c) { return !L.fini(c, f); })[0], dus = L.dus(etat.mots[lang], jour());
    $('titre').innerHTML = drapeau(lang) + ' <span lang="' + lang + '">' + L.LANGUES[lang].titre + '</span>';
    $('outils').innerHTML = '<button type="button" class="hote" id="evolutions" aria-label="Les évolutions de ' + stade(lang).nom + '">' + ami(lang, 'joie') + '<span class="rang">' + [1, 2, 3, 4, 5].slice(0, L.FORMES[lang].length + 1).map(function (i) { return '<i class="' + (i <= stade(lang).rang ? 'oui' : '') + '"></i>'; }).join('') + '</span></button><button type="button" id="reviser" class="gros"' + (dus.length < 3 ? ' hidden' : '') + '>Réviser <b>' + Math.min(dus.length, 10) + ' mots</b></button>' + (lang === 'lb' && L.vraiesDe(Object.keys(etat.mots.lb), d).length > 4 ? '<button type="button" id="ecouterVraies" class="gros clair">' + parleur() + ' De vraies phrases</button>' : '') + '<button type="button" id="ouvrirHistoires" class="gros clair">📖 Histoires</button><button type="button" id="ouvrirCarnet" class="gros clair"' + (Object.keys(etat.mots[lang]).length ? '' : ' hidden') + '>Mon carnet</button>' + (lang === 'zh' && !petit() ? '<a class="gros clair" href="../jeu-chinois/">Tracer au pinceau</a>' : '');
    $('chemin').innerHTML = vus.map(function (c, i) { var ps = L.parties(c), n = ps.filter(function (p) { return f[c.id + p]; }).length, ok = L.fini(c, f); return '<button type="button" class="etape' + (ok ? ' faite' : '') + (c === ici ? ' ici' : '') + '" data-ch="' + c.id + '"><span class="vignette">' + c.e + '</span><b>' + esc(c.nom) + '</b><span class="barrette" aria-label="' + n + ' sur ' + ps.length + '">' + ps.map(function (p) { return '<i class="' + (f[c.id + p] ? 'oui' : '') + (p === 'Z' ? ' defi' : '') + '"></i>'; }).join('') + '</span>' + (ok ? '<em aria-hidden="true">✓</em>' : '') + '</button>'; }).join('');
    var b = $('chemin').querySelector('.ici'); if (b && b.getBoundingClientRect().bottom > innerHeight) window.scrollTo(0, b.offsetTop - innerHeight / 2);
    if (petit()) consigneCarte();
  }
  function consigneCarte() { dis(document.body.dataset.ecran === 'accueil' ? 'Touche un ami pour apprendre sa langue.' : 'Touche l’image qui brille.'); }
  function feuille(c) {
    var f = etat.lecons[lang], ps = L.parties(c), s = L.suite(c, f), num = 0;
    $('feuille').innerHTML = '<div class="carton" role="dialog" aria-modal="true" aria-label="' + esc(c.nom) + '"><button type="button" class="ferme" aria-label="Fermer">×</button><h2><span aria-hidden="true">' + c.e + '</span> ' + esc(c.nom) + '</h2>' + (c.astuce ? '<p class="astuce">' + esc(c.astuce[lang]) + '</p>' : '') +
      '<div class="lecons">' + ps.map(function (p) { num++; return '<button type="button" class="lecon' + (p === s ? ' ici' : '') + (p === 'Z' ? ' defi' : '') + '" data-p="' + p + '"><b>' + (p === 'Z' ? 'Le défi' : c.verbe ? 'Le verbe' : 'Leçon ' + num) + '</b>' + (f[c.id + p] ? etoiles(f[c.id + p]) : '<small>' + (p === 'Z' ? 'Je sais déjà tout !' : c.verbe ? lang === 'zh' ? '6 personnes' : '6 formes' : L.contenu(c, p).length + (c.genre === 'phrases' ? ' phrases' : ' mots')) + '</small>') + '</button>'; }).join('') + '</div></div>';
    $('feuille').dataset.ch = c.id; $('feuille').hidden = false; $('feuille').querySelector('.lecon.ici').focus({ preventScroll: true });
  }
  function carnet() {
    ecran('carnet'); $('titre').textContent = 'Mon carnet'; var m = etat.mots[lang], autres = lang === 'zh' ? ['en'] : L.TOUTES.filter(function (l) { return l !== lang && l !== 'zh'; });
    $('carnet').innerHTML = '<p class="histoire">Touche un mot pour l’entendre. ' + (lang === 'zh' ? '' : 'Compare avec les langues cousines&nbsp;!') + '</p>' + D.CHAPITRES.map(function (c) {
      var w = c.mots.filter(function (x) { return m[x]; }); return w.length ? '<h2>' + c.e + ' ' + esc(c.nom) + '</h2><ul>' + w.map(function (x) { return '<li><span class="im">' + image(x) + '</span><span class="fr">' + esc(M[x].fr) + jauge(m[x][0]) + '</span>' + [lang].concat(autres).map(function (l, i) { return '<button type="button" class="dit' + (i ? ' cousin' : '') + '" data-id="' + x + '" data-l="' + l + '">' + drapeau(l) + mot(x, l) + '</button>'; }).join('') + '</li>'; }).join('') + '</ul>' : '';
    }).join('');
  }
  function jauge(b) { return '<span class="jauge" aria-label="su à ' + b + ' sur 6">' + [1, 2, 3, 4, 5, 6].map(function (i) { return '<i class="' + (i <= b ? 'oui' : '') + '"></i>'; }).join('') + '</span>'; }

  /* ---------- une leçon ---------- */
  function lecon(c, p) {
    var dus = L.dus(etat.mots[lang], jour()).filter(function (x) { return L.duChapitre(x) !== c.id; });
    commence({ c: c, p: p, titre: c.nom, liste: L.lecon(lang, c, p, niveau(), etat.mots[lang], dus, h) });
  }
  function ecouter() { commence({ c: null, p: '', titre: 'De vraies phrases', liste: L.ecoutes(etat.mots.lb, niveau(), h) }); }
  function reviser() { var dus = L.dus(etat.mots[lang], jour()); if (dus.length) commence({ c: null, p: '', titre: 'Je révise', liste: L.revision(lang, dus, niveau(), etat.mots[lang], h) }); }
  function commence(s) { S = s; S.i = 0; S.justes = 0; S.total = 0; S.mots = {}; S.premiers = S.liste.length; ecran('jeu'); $('titre').textContent = s.titre; montre(); }
  var T = {};
  function montre() {
    if (S.i >= S.liste.length) return arrivee(); tais(); arreteMicro(); tour++; var q = S.q = S.liste[S.i]; S.faute = false; S.verrou = false; S.pris = []; $('avance').firstElementChild.style.width = 100 * S.i / S.liste.length + '%';
    $('mot').innerHTML = ''; $('mot').className = ''; $('suite').hidden = true; poseAmi(); $('zone').className = 'z-' + q.t; $('zone').innerHTML = T[q.t](q); $('zone').scrollTop = 0; dire(q, true);
  }
  function choixImages(q) { return '<div class="choix images n' + q.choix.length + '">' + q.choix.map(function (x) { return '<button type="button" class="rep" data-v="' + x + '" aria-label="' + esc(M[x].fr) + '">' + image(x) + (L.abstrait(x) ? '<small>' + esc(M[x].fr) + '</small>' : '') + '</button>'; }).join('') + '</div>'; }
  function choixMots(q, fr) { return '<div class="choix mots">' + q.choix.map(function (x) { return '<button type="button" class="rep" data-v="' + x + '">' + (fr ? esc(M[x].fr) : mot(x)) + '</button>'; }).join('') + '</div>'; }
  function gros(t) { return '<button type="button" class="ecoute" data-dit="1" aria-label="Écouter">' + parleur() + (t ? '<span>' + t + '</span>' : '') + '</button>'; }
  function consigne(t) { return '<p class="consigne">' + t + '</p>'; }
  T.carte = function (q) {
    var a = lang === 'zh' ? [] : L.TOUTES.filter(function (l) { return l !== lang && l !== 'zh'; }); return '<div class="fiche"><div class="im">' + image(q.id) + '</div><div class="droite"><p class="cible">' + mot(q.id) + '</p><p class="sens">' + esc(M[q.id].fr) + '</p><div class="ecoutes">' + gros('Écouter') + '<button type="button" class="ecoute lent" data-lent="1">' + parleur() + '<span>Doucement</span></button></div>' +
      (petit() || !a.length ? '' : '<div class="cousins"><small>Ses cousins</small>' + a.map(function (l) { return '<button type="button" class="dit" data-id="' + q.id + '" data-l="' + l + '">' + drapeau(l) + mot(q.id, l) + '</button>'; }).join('') + '</div>') + '</div></div>';
  };
  T.image = function (q) { return consigne('Écoute, et touche la bonne image') + gros() + choixImages(q); };
  T.ecoute = function (q) { return consigne('Quel mot entends-tu&nbsp;?') + gros() + choixMots(q); };
  T.mot = function (q) { return consigne('Comment dit-on&nbsp;: <b>' + esc(M[q.id].fr) + '</b>&nbsp;?') + '<div class="modele">' + image(q.id) + '</div>' + choixMots(q); };
  T.traduire = T.mot;
  T.sens = function (q) { return consigne('Que veut dire ce mot&nbsp;?') + '<p class="cible">' + mot(q.id) + '</p>' + choixMots(q, true); };
  T.article = function (q) { return consigne('Quel petit mot va devant&nbsp;?') + '<div class="modele">' + image(q.id) + '</div><p class="cible"><span class="trou">…</span> <span lang="' + lang + '">' + esc(L.nu(q.id, lang)) + '</span></p><div class="choix mots petits">' + q.choix.map(function (x) { return '<button type="button" class="rep" lang="' + lang + '" data-v="' + x + '">' + x + '</button>'; }).join('') + '</div>'; };
  T.ton = function (q) { return consigne('Écoute bien la mélodie. Laquelle entends-tu&nbsp;?') + '<p class="cible"><span lang="zh-CN">' + esc(M[q.id].zh) + '</span></p>' + gros() + '<div class="choix mots petits tons">' + q.choix.map(function (x) { return '<button type="button" class="rep" lang="zh-CN" data-v="' + x + '">' + x + '</button>'; }).join('') + '</div>'; };
  T.lettres = function (q) { return consigne(q.dicte ? 'Écris le mot que tu entends' : 'Écris le mot&nbsp;: <b>' + esc(M[q.id].fr) + '</b>') + (q.dicte ? '' : '<div class="modele">' + image(q.id) + '</div>') + gros() + '<div class="ligne lettres" lang="' + lang + '">' + q.mot.split('').map(function () { return '<span></span>'; }).join('') + '</div>' + tuiles(q); };
  // de vraies phrases de lod.lu : l'enfant y reconnaît un mot, puis comprend le tout
  function vraie(v) { return '<b lang="lb">' + esc(V[v][1]) + '</b>'; }
  function ecoutesVraie() { return '<div class="ecoutes">' + gros('Écouter') + '<button type="button" class="ecoute lent" data-lent="1">' + parleur() + '<span>Doucement</span></button></div>'; }
  T.vraieimage = function (q) { return consigne('Une vraie phrase&nbsp;! Quel mot reconnais‑tu&nbsp;?') + gros() + choixImages(q); };
  T.vraie = function (q) { return consigne(L.calcul(q.id) ? 'Quel calcul entends-tu&nbsp;?' : 'Écoute la phrase. Que veut-elle dire&nbsp;?') + '<p class="cible phrase">' + (q.cache ? '<span class="trou">…</span>' : vraie(q.id)) + '</p>' + ecoutesVraie() + '<div class="choix mots ' + (L.calcul(q.id) ? 'petits calculs' : 'longs') + '">' + q.choix.map(function (x) { return '<button type="button" class="rep" data-v="' + x + '">' + esc(V[x][2]) + '</button>'; }).join('') + '</div>'; };
  // les petites histoires : une page par phrase, puis « quelle image va avec cette phrase ? », puis des questions en français
  function francais(id) { return V[id] ? V[id][2] : D.PHRASES[id].fr; }
  function phraseMontree(id) { return V[id] ? vraie(id) : '<b lang="' + lang + '">' + phraseSonnee(D.PHRASES[id]) + '</b>'; }
  T.page = function (q) { return '<div class="fiche page"><div class="im scene">' + scene(q) + '</div><div class="droite"><p class="cible phrase">' + phraseMontree(q.id) + '</p><p class="sens">' + (q.cache ? '<button type="button" class="voile">En français&nbsp;?</button>' : esc(francais(q.id))) + '</p><div class="ecoutes">' + gros('Écouter') + '<button type="button" class="ecoute lent" data-lent="1">' + parleur() + '<span>Doucement</span></button></div></div></div><p class="folio">' + q.n + ' / ' + q.sur + '</p>'; };
  T.scenes = function (q) { return consigne('Quelle image va avec cette phrase&nbsp;?') + gros() + '<div class="choix images n' + q.choix.length + '">' + q.choix.map(function (p) { return '<button type="button" class="rep scene" data-v="' + p.id + '" aria-label="' + esc(francais(p.id)) + '">' + scene(p) + '</button>'; }).join('') + '</div>'; };
  T.compris = function (q) { return consigne('<b>' + esc(q.q) + '</b>') + '<div class="choix mots longs reponses">' + q.choix.map(function (x) { var i = x.indexOf(' '); return '<button type="button" class="rep" data-v="' + esc(x) + '"><span class="emo" aria-hidden="true">' + x.slice(0, i) + '</span> ' + esc(x.slice(i + 1)) + '</button>'; }).join('') + '</div>'; };
  function histoires() {
    var f = etat.lecons[lang], s = L.histoires(lang), ici = s.filter(function (H) { return !f['h-' + H.id]; })[0];
    $('feuille').innerHTML = '<div class="carton" role="dialog" aria-modal="true" aria-label="Les histoires"><button type="button" class="ferme" aria-label="Fermer">×</button><h2>📖 Les histoires</h2><div class="lecons">' + s.map(function (H) { return '<button type="button" class="lecon conte' + (H === ici ? ' ici' : '') + '" data-h="' + H.id + '"><span class="emo" aria-hidden="true">' + H.e + '</span><b>' + esc(H.nom) + '</b>' + (f['h-' + H.id] ? etoiles(f['h-' + H.id]) : '') + '</button>'; }).join('') + '</div></div>';
    $('feuille').hidden = false; ($('feuille').querySelector('.ici') || $('feuille').querySelector('.conte')).focus({ preventScroll: true }); if (petit()) dis('Choisis une histoire.');
  }
  function conte(id) { var H = L.histoires(lang).filter(function (x) { return x.id === id; })[0]; commence({ c: null, p: '', conte: 'h-' + id, titre: H.nom, liste: L.histoire(lang, H, niveau(), h) }); }
  function tuiles(q) { return '<div class="tuiles" lang="' + lang + '">' + q.tuiles.map(function (x, i) { return '<button type="button" class="tuile" data-i="' + i + '">' + etiquette(x, q) + '</button>'; }).join('') + '</div><button type="button" class="efface" hidden>Effacer</button>'; }
  T.modele = function (q) { var p = D.PHRASES[q.id]; return '<div class="fiche"><div class="im scene">' + scene(p) + '</div><div class="droite"><p class="cible phrase" lang="' + lang + '">' + phraseSonnee(p) + '</p><p class="sens">' + esc(p.fr) + '</p>' + (phraseSonne(p) ? '<div class="ecoutes">' + gros('Écouter') + '<button type="button" class="ecoute lent" data-lent="1">' + parleur() + '<span>Doucement</span></button></div>' : /dit-mot/.test(phraseSonnee(p)) ? '<p class="petit">Touche les mots soulignés pour les entendre.</p>' : '') + '</div></div>'; };
  // une phrase luxembourgeoise n'a pas d'enregistrement entier : ses mots qui en ont un se touchent
  var SONNE = {}; Object.keys(M).forEach(function (id) { var x = L.nu(id, 'lb'); if (!/ /.test(x)) SONNE[x.toLowerCase()] = id; });
  function phraseSonne(p) { return lang === 'zh' || lang !== 'lb' && p.son; }
  function phraseSonnee(p) {
    if (lang === 'zh') return phraseEcrite(p);
    var t = L.phrase(p[lang][0]); if (lang !== 'lb') return esc(t);
    return t.split(' ').map(function (x) { var y = /^(D'|d')?(.+?)([.!?]?)$/.exec(x), id = SONNE[y[2].toLowerCase()]; return id ? esc(y[1] || '') + '<button type="button" class="dit-mot" data-mot="' + id + '">' + esc(y[2]) + '</button>' + y[3] : esc(x); }).join(' ');
  }
  function scene(p) { return p.e.split(' ').map(function (x) { return '<span class="emo" aria-hidden="true">' + x + '</span>'; }).join(''); }
  T.phrase = function (q) { var p = D.PHRASES[q.id]; return consigne(q.ecoute ? 'Écris la phrase que tu entends' : 'Dis-le avec les étiquettes&nbsp;: <b>' + esc(p.fr) + '</b>') + '<div class="modele scene">' + (q.ecoute ? '' : scene(p)) + '</div>' + (q.ecoute ? gros() : '') + '<div class="ligne" lang="' + lang + '"></div>' + tuiles(q); };
  T.tableau = function (q) { var c = L.chapitre(q.verbe); var z = lang === 'zh'; return consigne('Le verbe <b>' + esc(c.nom.toLowerCase()) + '</b>. Lis-le bien&nbsp;!') + '<div class="tableau">' + c.verbe[lang].map(function (x, i) { x = x.split('|'); return '<button type="button" class="forme" data-forme="' + i + '"><span lang="' + lang + '">' + (z ? hanzi(x[0] + x[1], x[2]) : x[0] + ' <b>' + x[1] + '</b>') + '</span><small>' + c.verbe.fr[i] + '</small></button>'; }).join('') + '</div>'; };
  T.verbe = function (q) { var c = L.chapitre(q.verbe), x = c.verbe[lang][q.k].split('|'); return consigne('Complète&nbsp;: <b>' + c.verbe.fr[q.k] + '</b>') + '<p class="cible" lang="' + lang + '">' + (lang === 'zh' ? '<span class="trou">…</span> ' + x[1] : x[0] + ' <span class="trou">…</span>') + '</p><div class="choix mots petits' + (q.choix.length === 6 ? ' six' : '') + '" lang="' + lang + '">' + q.choix.map(function (y) { return '<button type="button" class="rep" data-v="' + y + '">' + y + '</button>'; }).join('') + '</div>'; };
  T.parle = function (q) { return consigne('À toi de parler&nbsp;! Écoute, puis dis-le bien fort.') + '<div class="fiche"><div class="im">' + image(q.id) + '</div><div class="droite"><p class="cible">' + mot(q.id) + '</p><div class="ecoutes">' + gros('Écouter') + (peutEnregistrer() ? '<button type="button" class="ecoute micro" id="micro"><span class="point" aria-hidden="true"></span><span>M’enregistrer</span></button>' : '') + '</div><p class="petit">' + (peutEnregistrer() ? 'Ta voix reste ici&nbsp;: elle n’est ni gardée, ni envoyée.' : '') + '</p></div></div>'; };

  // ce qui se dit en arrivant sur une question, ou quand on la réécoute
  async function dire(q, arrive) {
    var t = ++tour, ok = function () { return t === tour && S && S.q === q; }, p = petit();
    if (arrive) await attends(250); if (!ok()) return;
    if (q.t === 'carte') {
      suite(p ? 1500 : 0); if (p) { await dis(M[q.id].fr); if (!ok()) return; await attends(150); if (!ok()) return; }
      await joue(lang, q.id); if (!ok()) return; if (arrive) { await attends(600); if (ok()) await joue(lang, q.id, true); }
    } else if (q.t === 'parle') { suite(); if (p && arrive) { await dis('À toi ! Écoute, puis dis-le bien fort.'); if (!ok()) return; } await joue(lang, q.id); }
    else if (q.t === 'ton' || q.t === 'image' || q.t === 'ecoute' || q.t === 'sens' || q.t === 'lettres' && q.dicte) { if (p && arrive && !S.dit) { S.dit = true; await dis('Écoute, et touche la bonne image.'); if (!ok()) return; } await joue(lang, q.id); }
    else if (q.t === 'vraie') await joue('lb', q.id); else if (q.t === 'vraieimage') { if (arrive && p) { await dis('Écoute la phrase, et touche l’image du mot que tu reconnais.'); if (!ok()) return; } await joue('lb', q.id); }
    else if (q.t === 'page') { suite(p ? 1200 : 0); if (p) { await dis(francais(q.id)); if (!ok()) return; await attends(200); if (!ok()) return; } if (sonne(q.id)) await joue(lang, q.id); }
    else if (q.t === 'scenes') { if (p && arrive) { await dis('Écoute, et touche la bonne image.'); if (!ok()) return; } await joue(lang, q.id); }
    else if (q.t === 'compris') { if (p || !arrive) await dis(q.q); }
    else if (q.t === 'modele') { suite(); if (phraseSonne(D.PHRASES[q.id])) await joue(lang, q.id); } else if (q.t === 'phrase') { if (q.ecoute) await joue(lang, q.id); else if (!arrive) await dis(D.PHRASES[q.id].fr); }
    else if (q.t === 'tableau') suite(); else if (q.t === 'mot' || q.t === 'traduire' || q.t === 'lettres' || q.t === 'article') { if (!arrive || niveau() < 7) await dis(M[q.id].fr); } else if (q.t === 'verbe' && !arrive) await dis(L.chapitre(q.verbe).verbe.fr[q.k]);
  }
  function suite(ms) { var q = S.q, b = $('suite'); b.textContent = 'Continuer'; if (!ms) b.hidden = false; else setTimeout(function () { if (S && S.q === q) b.hidden = false; }, ms); }
  function avance() { if (!S) return; S.i++; montre(); }

  function sonne(id) { return V[id] || D.PHRASES[id] && phraseSonne(D.PHRASES[id]); }
  // « 小龙, le petit dragon » : seul le nom est du chinois, le reste se traduit
  function enChinois(t) { var i = t.indexOf(','); return '<span lang="zh-CN">' + t.slice(0, i) + '</span>' + t.slice(i); }
  function reponse(q) { return q.t === 'compris' ? '<b>' + esc(q.bon) + '</b>' : q.t === 'scenes' ? phraseMontree(q.id) + '<br>' + esc(francais(q.id)) : V[q.id] ? vraie(q.id) + '<br>' + esc(V[q.id][2]) : q.id && M[q.id] ? '<b>' + mot(q.id) + '</b>&nbsp;: ' + esc(M[q.id].fr) : q.t === 'phrase' ? '<b><span lang="' + lang + '">' + phraseEcrite(D.PHRASES[q.id]) + '</span></b>' : lang === 'zh' ? '<b>' + hanzi(L.chapitre(q.verbe).verbe.zh[q.k].split('|').slice(0, 2).join(''), L.chapitre(q.verbe).verbe.zh[q.k].split('|')[2]) + '</b>&nbsp;: ' + L.chapitre(q.verbe).verbe.fr[q.k] : '<b><span lang="' + lang + '">' + esc(L.chapitre(q.verbe).verbe[lang][q.k].replace('|', ' ')) + '</span></b>&nbsp;: ' + L.chapitre(q.verbe).verbe.fr[q.k]; }
  function compte(q, juste) {      // une seule fois par question : c'est la première réponse qui compte
    if (S.faute || S.compte === S.i) return; S.compte = S.i; S.total++; if (juste) S.justes++; resultat(juste); if (q.id && M[q.id]) { if (S.mots[q.id] === undefined) S.mots[q.id] = true; if (!juste) S.mots[q.id] = false; }
  }
  async function gagne(q) {
    var t = ++tour; compte(q, true); S.verrou = true; note(true); poseAmi('joie'); $('ami').classList.remove('saute', 'penche'); void $('ami').offsetWidth; $('ami').classList.add('saute'); $('mot').className = 'bravo'; $('mot').innerHTML = (S.faute ? 'Voilà&nbsp;! ' : 'Bravo&nbsp;! ') + reponse(q); $('mot').scrollIntoView && $('pied').scrollIntoView({ block: 'nearest' });
    await attends(420); if (t !== tour) return; if (q.id && M[q.id]) await joue(lang, q.id); else if (q.id && sonne(q.id)) await joue(lang, q.id); else if (q.t === 'compris' && petit()) await dis(q.bon.slice(q.bon.indexOf(' ') + 1)); else await attends(900); if (t !== tour) return; await attends(V[q.id] ? 1500 : q.t === 'phrase' || q.t === 'verbe' ? 900 : 550); if (t === tour && S && S.q === q) avance();
  }
  async function rate(q, texte, bon) {
    var t = ++tour; compte(q, false); if (!S.faute) { S.faute = true; if (S.liste.length < S.premiers + 4 && q.t !== 'verbe') S.liste.push(Object.assign({}, q, q.choix ? { choix: L.melange(q.choix, h) } : {}, { encore: 1 })); }
    note(false); $('ami').classList.remove('saute', 'penche'); void $('ami').offsetWidth; $('ami').classList.add('penche'); gesteAmi('cherche'); $('mot').className = 'aide'; $('mot').innerHTML = texte; $('pied').scrollIntoView({ block: 'nearest' }); if (bon) bon.classList.add('indice');
    await attends(500); if (t !== tour) return; if (petit() && /image$/.test(q.t)) { await dis('Ça, c’est ' + M[bon.dataset.autre || q.id].fr + '. Écoute encore.'); if (t !== tour) return; } if (q.t === 'compris' && petit()) await dis('Regarde, la réponse s’éclaire.'); if (q.t !== 'phrase' && sonne(q.id) || q.id && M[q.id] && q.t !== 'mot' && q.t !== 'traduire') await joue(lang, q.id);
  }
  function choisit(b) {
    var q = S.q, v = b.dataset.v, bon; if (S.verrou || b.disabled) return; bon = Array.from($('zone').querySelectorAll('.rep')).filter(function (x) { return x.dataset.v === q.bon; })[0];
    if (v === q.bon) { b.classList.add('juste'); if (q.t === 'article') $('zone').querySelector('.trou').textContent = v; if (q.t === 'verbe') $('zone').querySelector('.trou').textContent = v; return gagne(q); }
    b.disabled = true; b.classList.add('faux'); bon.dataset.autre = M[v] ? v : '';
    rate(q, q.t === 'vraie' || q.t === 'scenes' ? 'Réécoute.<br>' + reponse(q) : q.t === 'compris' ? 'C’est ' + reponse(q) + '. La bonne réponse s’éclaire.' : q.t === 'ton' ? 'Réécoute&nbsp;: ' + reponse(q) + '. La voix suit le petit trait.' : q.t === 'article' ? 'On dit ' + reponse(q) + '. ' + (lang === 'lb' && v !== 'd’' && q.bon !== 'd’' ? 'On écrit « den » devant une voyelle et devant n, d, t, z, h. Sinon « de ».' : lang === 'en' ? 'On écrit « an » devant une voyelle.' : 'Retiens-les ensemble !') : q.t === 'verbe' ? 'On dit ' + reponse(q) + '.' : q.t === 'sens' ? 'Regarde&nbsp;: ' + reponse(q) + '.' : 'Ça, c’est <b>' + mot(v) + '</b>&nbsp;: ' + esc(M[v].fr) + '. Le bon s’éclaire.', bon);
  }
  function pose(b) {
    var q = S.q, l = $('zone').querySelector('.ligne'), dit, n; if (S.verrou || b.disabled) return; b.disabled = true; S.pris.push(+b.dataset.i); dit = S.pris.map(function (i) { return q.tuiles[i]; }); n = q.t === 'lettres' ? q.mot.length : q.mots.length;
    dessineLigne(q, l, dit); $('zone').querySelector('.efface').hidden = false; if (dit.length < n) return;
    if (q.t === 'lettres' ? dit.join('') === q.mot : L.phraseJuste(q.id, lang, dit)) { l.classList.add('juste'); $('zone').querySelector('.efface').hidden = true; return gagne(q); }
    l.classList.add('faux'); S.verrou = true; rate(q, 'Presque&nbsp;! C’est ' + reponse(q) + '. Essaie encore.'); setTimeout(function () { if (S && S.q === q) { S.verrou = false; efface(); } }, 1700);
  }
  function dessineLigne(q, l, dit) { if (q.t === 'lettres') [].forEach.call(l.children, function (s, i) { s.innerHTML = dit[i] ? etiquette(dit[i], q) : ''; }); else l.innerHTML = dit.map(function (x) { return '<span>' + etiquette(x, q) + '</span>'; }).join(''); }
  function efface(une) { var q = S.q, l = $('zone').querySelector('.ligne'); if (!l || S.verrou) return; l.classList.remove('faux'); S.pris = une ? S.pris.slice(0, -1) : []; [].forEach.call($('zone').querySelectorAll('.tuile'), function (b) { b.disabled = S.pris.indexOf(+b.dataset.i) >= 0; }); dessineLigne(q, l, S.pris.map(function (i) { return q.tuiles[i]; })); $('zone').querySelector('.efface').hidden = !S.pris.length; }

  /* ---------- le micro : la voix de l'enfant reste dans la page, le temps de se réécouter ---------- */
  var micro = null;
  function peutEnregistrer() { return !!(window.MediaRecorder && navigator.mediaDevices && navigator.mediaDevices.getUserMedia); }
  function arreteMicro() { if (!micro) return; var m = micro; micro = null; m.jete = true; clearTimeout(m.t); try { if (m.r && m.r.state !== 'inactive') m.r.stop(); } catch (e) { /* déjà arrêté */ } if (m.flux) m.flux.getTracks().forEach(function (p) { p.stop(); }); }
  async function enregistre() {
    var q = S.q, b = $('micro'), m; if (micro) { if (micro.r && micro.r.state === 'recording') micro.r.stop(); return; } tour++; tais(); m = micro = {};
    try { m.flux = await navigator.mediaDevices.getUserMedia({ audio: true }); } catch (e) { if (micro === m) { micro = null; $('mot').className = 'aide'; $('mot').textContent = 'Pas de micro ici. Dis-le bien fort, puis touche Continuer.'; b.hidden = true; } return; }
    if (m.jete || !S || S.q !== q) { m.flux.getTracks().forEach(function (p) { p.stop(); }); return; }
    var bouts = [], ici = ++tour; m.r = new MediaRecorder(m.flux); m.r.ondataavailable = function (e) { if (e.data.size) bouts.push(e.data); };
    m.r.onstop = async function () {
      m.flux.getTracks().forEach(function (p) { p.stop(); }); if (m.jete) return; clearTimeout(m.t); micro = null; b.classList.remove('rouge'); b.lastElementChild.textContent = 'Recommencer'; var u = URL.createObjectURL(new Blob(bouts, { type: m.r.mimeType })), a = new Audio(u);
      await joue(lang, q.id); if (ici !== tour) return URL.revokeObjectURL(u); await attends(250); $('mot').className = 'bravo'; $('mot').textContent = 'Et voici ta voix !'; a.onended = function () { URL.revokeObjectURL(u); }; if (ici === tour) a.play().catch(function () { /* rien à réécouter */ });
    };
    b.classList.add('rouge'); b.lastElementChild.textContent = 'Je t’écoute…'; m.r.start(); m.t = setTimeout(function () { if (m.r.state === 'recording') m.r.stop(); }, 3500);
  }

  /* ---------- la fin ---------- */
  function arrivee() {
    var s = S, n = L.etoiles(s.justes, s.total), c = s.c, f = etat.lecons[lang], k = c ? c.id + s.p : s.conte, avant = stade(lang).rang, neuf = k && !f[k], j = jour(), appris = Object.keys(s.mots), adresse = '', serie = niveau() < 6 ? '4' : '7';
    appris.forEach(function (id) { L.range(etat.mots[lang], id, s.mots[id], j, s.p === 'Z' && n >= 2); }); if (k) f[k] = Math.max(f[k] || 0, n); garde(); var grandit = stade(lang).rang > avant;
    if (neuf && window.Paquet) adresse = Paquet.donner(serie, 'langues-' + lang + '-' + k);
    ecran('fin'); $('titre').textContent = s.titre; var suiv = c && !(L.fini(c, f)) && L.suite(c, f);
    $('fin').innerHTML = '<div class="diplome"><span class="grand">' + ami(lang, 'joie') + '</span><h2>' + (grandit ? 'Ton ami a évolué&nbsp;!' : n === 3 ? 'Magnifique&nbsp;!' : n === 2 ? 'Très bien&nbsp;!' : 'Bien travaillé&nbsp;!') + '</h2>' + etoiles(n) + (appris.length ? '<div class="appris">' + appris.slice(0, 12).map(function (x) { return '<button type="button" class="dit' + (s.mots[x] ? '' : ' revoir') + '" data-id="' + x + '" data-l="' + lang + '">' + image(x) + mot(x) + '</button>'; }).join('') + '</div>' : '') +
      (appris.some(function (x) { return !s.mots[x]; }) ? '<p class="petit">Les mots en orange reviendront demain dans « Réviser ».</p>' : '') + (c && c.astuce && !petit() ? '<p class="astuce">' + esc(c.astuce[lang]) + '</p>' : '') + (adresse ? '<a class="cadeau" href="' + adresse + '">🎁 <b>Un paquet de cartes pour toi&nbsp;!</b></a>' : '') +
      '<div class="boutons">' + (suiv ? '<button type="button" class="gros" data-p="' + suiv + '" data-ch="' + c.id + '">' + (suiv === 'Z' ? 'Le défi' : 'Leçon suivante') + '</button>' : '') + '<button type="button" class="gros' + (suiv ? ' clair' : '') + '" id="versCarte">Mon chemin</button>' + (s.conte ? '<button type="button" class="gros clair" id="versHistoires">Une autre histoire</button>' : '') + '</div></div>';
    // « Vas-y, écris ! » : de temps en temps, un bouton que l’enfant touche s’il en a envie (../ecriture/ecriture.js)
    if (window.Ecriture) Ecriture.invite($('fin').querySelector('.boutons'), { langue: lang, petit: petit(), mots: appris.filter(function (x) { return M[x]; }).map(function (x) { return { mot: M[x][lang], sens: M[x].fr, pinyin: lang === 'zh' ? M[x].p : '', image: image(x), audio: 'audio/' + lang + '/' + x + '.mp3' }; }) });
    S = null; note(true); if (grandit) return evolue(lang, avant); enVolume($('fin').querySelector('.grand'), lang, stade(lang).forme, stade(lang).legende, 'joie'); if (petit()) dis(s.conte ? 'Bravo ! Tu as compris l’histoire.' : 'Bravo ! Tu as appris de nouveaux mots.');
  }

  /* ---------- les évolutions : l'enfant donne l'énergie en touchant son ami, puis l'ami change de forme ---------- */
  function evolue(l, avant) {
    var F = L.FORMES[l], s = stade(l), n = 0, b = $('evolution'), t = null, touche; if (avant < 1) avant = 1; var vieux = Math.min(avant, F.length), or = s.legende && s.forme === vieux;
    b.innerHTML = '<div class="scene-evo"><i class="rayons"></i><i class="halo"></i><button type="button" class="oeuf" aria-label="Donner de l’énergie à ' + F[vieux - 1][1] + '">' + forme(l, vieux) + '</button><div class="energie"><i></i></div><p>' + F[vieux - 1][1] + ' brille&nbsp;! Touche-le pour lui donner de l’énergie.</p></div>'; b.hidden = false; b.className = 'e0'; b.querySelector('.oeuf').focus({ preventScroll: true }); enVolume(b.querySelector('.oeuf'), l, vieux); volume().then(function (a) { if (a) a.prepare(L.LANGUES[l].ami + s.forme); });
    if (petit()) dis('Oh ! ' + F[vieux - 1][1] + ' brille ! Touche-le vite !');
    var jauge = b.querySelector('.energie'); touche = b.querySelector('.oeuf').onclick = function () {
      if (n >= 6 || b.hidden || !b.contains(jauge)) return clearTimeout(t); n++; b.className = 'e' + n; b.querySelector('.energie i').style.width = n / 6 * 100 + '%'; bip(330 * Math.pow(2, n / 6)); gesteAmi('joie'); var o = b.querySelector('.oeuf'); o.classList.remove('coup'); void o.offsetWidth; o.classList.add('coup'); clearTimeout(t); if (n < 6) { t = setTimeout(touche, 6000); return; }
      tais(); setTimeout(function () {
        b.className = 'eclat'; [523, 659, 784, 1047].forEach(function (f, i) { setTimeout(function () { bip(f); }, i * 120); }); o.outerHTML = '<div class="oeuf neuf">' + forme(l, s.forme, 'joie', s.legende) + '</div>'; enVolume(b.querySelector('.oeuf'), l, s.forme, s.legende, 'attaque');
        for (var i = 0, e = ''; i < 18; i++) e += '<i class="etincelle" style="--a:' + i * 20 + 'deg;--d:' + (i % 3) * .08 + 's"></i>'; b.querySelector('.scene-evo').insertAdjacentHTML('beforeend', e);
        b.querySelector('.energie').remove(); b.querySelector('p').innerHTML = '<b>' + (or ? F[vieux - 1][1] + ' devient légendaire&nbsp;!' : F[vieux - 1][1] + ' évolue en ' + F[s.forme - 1][1] + '&nbsp;!') + '</b>' + (F[s.forme - 1][2] && !or ? '<br>' + enChinois(F[s.forme - 1][2]) : ''); b.querySelector('.scene-evo').insertAdjacentHTML('beforeend', '<button type="button" class="gros" id="finEvolution">Génial&nbsp;!</button>'); $('finEvolution').focus({ preventScroll: true });
        if (petit()) dis('Bravo ! ' + (or ? F[vieux - 1][1] + ' devient légendaire !' : 'Voici ' + F[s.forme - 1][1] + ' !'));
      }, 450);
    };
    t = setTimeout(touche, 9000);
  }
  function bip(f) { try { if (!AC) return; var o = AC.createOscillator(), g = AC.createGain(), t = AC.currentTime; o.type = 'triangle'; o.frequency.value = f; g.gain.setValueAtTime(.12, t); g.gain.exponentialRampToValueAtTime(.0001, t + .35); o.connect(g).connect(AC.destination); o.start(t); o.stop(t + .36); } catch (e) { /* sans bruitage */ } }
  // toutes les formes de l'ami : celles qui viennent restent dans l'ombre
  function album() {
    var F = L.FORMES[lang], s = stade(lang), n = F.length;
    $('feuille').innerHTML = '<div class="carton" role="dialog" aria-modal="true" aria-label="Les évolutions"><button type="button" class="ferme" aria-label="Fermer">×</button><h2>Les évolutions de ' + F[0][1] + '</h2><div class="formes">' + F.map(function (f, i) { var ok = i < s.forme; return '<div class="' + (ok ? 'ok' : 'ombre') + (i === s.forme - 1 && !s.legende ? ' ici' : '') + '">' + forme(lang, i + 1) + '<b>' + (ok ? f[1] : '?') + '</b>' + (ok && f[2] ? '<small>' + enChinois(f[2]) + '</small>' : '') + '</div>'; }).join('') + '<div class="' + (s.legende ? 'ok ici' : 'ombre') + '">' + forme(lang, n, 'joie', s.legende) + '<b>' + (s.legende ? 'Légendaire' : '?') + '</b></div></div>' + (s.reste ? '<p class="astuce">Encore <b>' + s.reste + (s.reste > 1 ? ' chapitres' : ' chapitre') + '</b> à finir avant la prochaine évolution.</p>' : '<p class="astuce">Toutes les évolutions sont là. Bravo&nbsp;!</p>') + (window.WebGL2RenderingContext ? '<button type="button" class="gros clair" id="vue3d">' + (etat.dessin ? 'Voir mon ami en 3D' : 'Voir mon ami en dessin') + '</button>' : '') + '</div>'; $('feuille').hidden = false; $('feuille').querySelector('.ferme').focus({ preventScroll: true });
    if (petit()) dis(s.reste ? 'Apprends encore, et ton ami va évoluer !' : 'Bravo ! Toutes les évolutions sont là !');
  }

  /* ---------- les gestes ---------- */
  document.addEventListener('click', function (e) {
    if (S && $('ami').contains(e.target)) return gesteAmi('joie');
    var b = e.target.closest('button'), c, q = S && S.q; if (b && b.classList.contains('oeuf')) return; if (!b) { if (e.target === $('feuille')) $('feuille').hidden = true; return; }
    if (b.classList.contains('porte')) { lang = b.dataset.lang; joue(lang, 'hello'); var l = lang; b.classList.add('ouvre'); setTimeout(function () { if (document.body.dataset.ecran === 'accueil' && l === lang) { var f = fin; fin = null; carteSansCouper(f); } }, 650); return; }
    if (b.id === 'maison') { var x = document.body.dataset.ecran; return x === 'carte' ? accueil() : carte(); }
    if (b.classList.contains('etape')) { c = L.chapitre(b.dataset.ch); return petit() ? lecon(c, L.fini(c, etat.lecons[lang]) ? 'A' : L.suite(c, etat.lecons[lang])) : feuille(c); }
    if (b.classList.contains('ferme')) { $('feuille').hidden = true; return; }
    if (b.dataset.h) return conte(b.dataset.h); if (b.classList.contains('voile')) { b.outerHTML = esc(francais(q.id)); return; }
    if (b.id === 'versHistoires') { carte(); return histoires(); } if (b.id === 'ouvrirHistoires') return histoires();
    if (b.classList.contains('lecon')) return lecon(L.chapitre($('feuille').dataset.ch), b.dataset.p);
    if (b.id === 'evolutions') return album(); if (b.id === 'finEvolution') { $('evolution').hidden = true; $('evolution').innerHTML = ''; enVolume($('fin').querySelector('.grand'), lang, stade(lang).forme, stade(lang).legende, 'joie'); return; }
    if (b.id === 'vue3d') { if (etat.dessin) delete etat.dessin; else { etat.dessin = 1; if (A3) A3.cache(); } garde(); return album(); }
    if (b.id === 'reviser') return reviser(); if (b.id === 'ecouterVraies') return ecouter(); if (b.id === 'ouvrirCarnet') return carnet(); if (b.id === 'versCarte') return carte();
    if (b.dataset.p && b.dataset.ch) return lecon(L.chapitre(b.dataset.ch), b.dataset.p);
    if (b.classList.contains('dit')) { tour++; if (S && S.q.t === 'carte') S.dit = true; return joue(b.dataset.l, b.dataset.id); }
    if (b.dataset.mot) { tour++; return joue('lb', b.dataset.mot); }
    if (b.id === 'reecouter') return S ? dire(q) : consigneCarte();
    if (!S) return;
    if (b.id === 'suite') return avance(); if (b.id === 'micro') return enregistre();
    if (b.dataset.lent) { tour++; return joue(lang, q.id, true); } if (b.dataset.dit) { tour++; return joue(lang, q.id); }
    if (b.dataset.forme) { tour++; if (lang !== 'lb') dis(L.chapitre(q.verbe).verbe[lang][+b.dataset.forme].split('|').slice(0, 2).join(lang === 'zh' ? '' : ' '), L.LANGUES[lang].code); return; }
    if (b.classList.contains('rep')) return choisit(b); if (b.classList.contains('tuile')) return pose(b); if (b.classList.contains('efface')) return efface(true);
  });
  // le bonjour de l'ami continue pendant que le chemin s'ouvre
  function carteSansCouper(f) { var p = son.pause; son.pause = function () {}; try { carte(); } finally { son.pause = p; } fin = f; }
  document.addEventListener('keydown', function (e) { if (e.key === 'Escape' && !$('feuille').hidden) $('feuille').hidden = true; });
  accueil();
  // under 6 the entrance speaks: on arrival, or at the first touch beside a button when the browser wants one first
  if (petit()) {
    var dite = false, redit = function (e) { if (e && e.target.closest('button, a')) { dite = true; } if (dite || document.body.dataset.ecran !== 'accueil') return; consigneCarte(); if (e) dite = true; };
    setTimeout(redit, 500); document.addEventListener('pointerdown', redit);
  }
  window.EcoleLangues = { etat: function () { return etat; }, ecran: function () { return document.body.dataset.ecran; }, partie: function () { return S; }, niveau: niveau, evolue: evolue, langue: function (l) { lang = l; carte(); }, entre: function (ch, p) { lecon(L.chapitre(ch), p); } };
})();
