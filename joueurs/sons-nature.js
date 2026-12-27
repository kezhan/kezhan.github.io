// Les sons doux d'un dehors, fabriqués ici (aucun fichier) : vent, insectes, oiseaux, grenouilles, gouttes, pluie, vagues. Pour tous les jeux.
//   import { creeAmbiance } from '../joueurs/sons-nature.js';
//   const air = creeAmbiance(() => Son.actif && Son.ctx);         // rend le contexte audio du jeu, ou rien si le son est coupé (ou pas encore permis par un toucher)
//   air.regle({ vent: .6, criquets: .4, oiseaux: .5 });           // de 0 à 1 ; ce qui n'est pas nommé se tait. À rappeler une fois par seconde ou à chaque changement : c'est là que le son se coupe aussi.
// Jamais fort (volume .05 au plus), et moitié moins pendant que la voix parle. Rien ne se crée tant que l'enfant n'a pas touché l'écran.
const VOLUME = .05;
export function creeAmbiance(contexte) {
  let c = null, sortie = null, pistes = {}, prochain = {};
  const alea = (a, b) => a + Math.random() * (b - a);
  function souffle(type, freq, q, lfo, prof) {      // un bruit qui boucle, filtré, dont la force ondule
    const n = c.sampleRate * 3, b = c.createBuffer(1, n, c.sampleRate), x = b.getChannelData(0); let v = 0;
    for (let i = 0; i < n; i++) { v = v * .97 + (Math.random() * 2 - 1) * .03; x[i] = type === 'lowpass' ? v * 6 : Math.random() * 2 - 1; }
    for (let i = 0; i < 4000; i++) { const k = i / 4000; x[i] = x[i] * k + x[n - 4000 + i] * (1 - k); }      // la boucle ne claque pas
    const s = c.createBufferSource(), f = c.createBiquadFilter(), o = c.createGain(), g = c.createGain(), l = c.createOscillator(), lg = c.createGain();
    s.buffer = b; s.loop = true; s.loopEnd = (n - 4000) / c.sampleRate; f.type = type; f.frequency.value = freq; f.Q.value = q; o.gain.value = 1 - prof; l.frequency.value = lfo; lg.gain.value = prof; l.connect(lg).connect(o.gain); s.connect(f).connect(o).connect(g); g.gain.value = 0; g.connect(sortie); s.start(); l.start(); return g;
  }
  function stridule(freq, bat, lent) {              // les insectes : une note aiguë hachée très vite, par vagues
    const s = c.createOscillator(), h = c.createGain(), l = c.createOscillator(), lg = c.createGain(), w = c.createGain(), m = c.createOscillator(), mg = c.createGain(), g = c.createGain();
    s.type = 'triangle'; s.frequency.value = freq; h.gain.value = .5; l.type = 'square'; l.frequency.value = bat; lg.gain.value = .5; l.connect(lg).connect(h.gain); w.gain.value = .5; m.frequency.value = lent; mg.gain.value = .5; m.connect(mg).connect(w.gain);
    s.connect(h).connect(w).connect(g); g.gain.value = 0; g.connect(sortie); s.start(); l.start(); m.start(); return g;
  }
  function note(f, f2, d, vol, quand, type = 'sine') { const t = c.currentTime + quand, o = c.createOscillator(), g = c.createGain(); o.type = type; o.frequency.setValueAtTime(f, t); o.frequency.exponentialRampToValueAtTime(f2, t + d); g.gain.setValueAtTime(0, t); g.gain.linearRampToValueAtTime(vol, t + d * .25); g.gain.exponentialRampToValueAtTime(.0005, t + d); o.connect(g).connect(sortie); o.start(t); o.stop(t + d + .02); }
  const CONTINUS = { vent: () => souffle('lowpass', 420, .4, .11, .45), pluie: () => souffle('bandpass', 2600, .35, .3, .1), vagues: () => souffle('lowpass', 700, .3, .17, .7), criquets: () => stridule(4300, 34, .23), cigales: () => stridule(5600, 61, .09) }, FORCE = { vent: 1.5, pluie: .8, vagues: 1.2, criquets: .1, cigales: .07 };
  const PONCTUELS = {                               // [écart en secondes, le son]
    oiseaux: [[2.5, 7], k => { const f = alea(1500, 2900), n = 2 + Math.floor(Math.random() * 4), s = Math.random() < .5 ? 1.3 : .75; for (let i = 0; i < n; i++) note(f * (1 + i * .04), f * s, .11, k * .34, i * .16); }],
    grenouilles: [[3, 8], k => { const f = alea(420, 760); for (let i = 0; i < 6; i++) note(f, f * 1.12, .06, k * .3, i * .085, 'triangle'); }],
    gouttes: [[1.2, 4], k => { const f = alea(900, 1500); note(f, f * 1.7, .07, k * .3, 0); }],
    grave: [[14, 30], k => { note(alea(70, 95), 52, 1.6, k * .9, 0); }]                // un grand animal, très loin (une idée : personne n'a entendu un dinosaure)
  };
  return {
    regle(L) {
      const x = contexte();
      if (!x) { if (c) sortie.gain.setTargetAtTime(0, c.currentTime, .05); return; }
      if (x !== c) { c = x; sortie = c.createGain(); sortie.gain.value = 0; sortie.connect(c.destination); pistes = {}; prochain = {}; }
      if (c.state !== 'running') return;
      let parle = false; try { parle = speechSynthesis.speaking; } catch (e) {}
      sortie.gain.setTargetAtTime(VOLUME * (parle ? .4 : 1), c.currentTime, .4);
      for (const n in CONTINUS) { const k = L[n] || 0; if (k && !pistes[n]) pistes[n] = CONTINUS[n](); if (pistes[n]) pistes[n].gain.setTargetAtTime(k * FORCE[n], c.currentTime, .8); }
      for (const n in PONCTUELS) { const k = L[n] || 0, [[a, b], f] = PONCTUELS[n]; if (!k) continue; if (!prochain[n]) prochain[n] = c.currentTime + alea(a, b) * .6; if (c.currentTime > prochain[n]) { f(k); prochain[n] = c.currentTime + alea(a, b); } }
    }
  };
}
