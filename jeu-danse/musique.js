/* La musique du studio : trois petits airs à nous, fabriqués note par note. Une horloge donne le temps (battement) à la danse, même quand le son est coupé.
 *   const M = musique(() => muet);  M.jouer('douce', 100);  M.temps() ; M.arreter(); */
const AIRS = {      // accords (basse, puis notes), mélodie par temps (0 : silence), et ce qui marque le rythme
  douce: { bpm: 92, par: 4, accords: [[131, 330, 392, 523], [110, 330, 440, 523], [175, 349, 440, 523], [196, 294, 392, 494]], chant: [659, 0, 784, 0, 659, 587, 523, 0, 698, 0, 880, 784, 784, 0, 587, 0], type: 'triangle' },
  rythmee: { bpm: 112, par: 4, accords: [[110, 330, 440, 523], [87, 349, 440, 523], [131, 330, 392, 523], [98, 294, 392, 494]], chant: [880, 0, 784, 659, 0, 698, 659, 0, 784, 0, 659, 587, 0, 587, 659, 0], type: 'square', batterie: true },
  valse: { bpm: 138, par: 3, accords: [[131, 330, 392, 523], [131, 330, 392, 523], [98, 294, 349, 494], [98, 294, 349, 494], [110, 330, 440, 523], [175, 349, 440, 523], [98, 294, 392, 494], [131, 330, 392, 523]], chant: [659, 0, 698, 784, 0, 0, 698, 0, 784, 880, 0, 0, 1046, 0, 880, 784, 0, 698, 587, 0, 659, 523, 0, 0], type: 'triangle' }
};
export const NOMS = { douce: 'Douce', rythmee: 'Rythmée' };
export function musique(muet) {
  let ctx = null, sortie = null, air = null, spb = 0.6, t0 = 0, fait = 0, horloge = 0; const maintenant = () => performance.now() / 1000;
  function note(f, quand, d, v, type) { const o = ctx.createOscillator(), g = ctx.createGain(); o.type = type; o.frequency.value = f; g.gain.setValueAtTime(0.0001, quand); g.gain.exponentialRampToValueAtTime(v, quand + 0.015); g.gain.exponentialRampToValueAtTime(0.0001, quand + d); o.connect(g); g.connect(sortie); o.start(quand); o.stop(quand + d + 0.05); }
  function peau(quand, v, aigu) { const n = ctx.sampleRate * 0.12 | 0, b = ctx.createBuffer(1, n, ctx.sampleRate), x = b.getChannelData(0); for (let i = 0; i < n; i++) x[i] = (Math.random() * 2 - 1) * Math.pow(1 - i / n, aigu ? 9 : 4); const s = ctx.createBufferSource(), f = ctx.createBiquadFilter(), g = ctx.createGain(); s.buffer = b; f.type = aigu ? 'highpass' : 'bandpass'; f.frequency.value = aigu ? 6000 : 1500; g.gain.value = v; s.connect(f); f.connect(g); g.connect(sortie); s.start(quand); }
  function gros(quand) { const o = ctx.createOscillator(), g = ctx.createGain(); o.frequency.setValueAtTime(130, quand); o.frequency.exponentialRampToValueAtTime(45, quand + 0.12); g.gain.setValueAtTime(0.32, quand); g.gain.exponentialRampToValueAtTime(0.0001, quand + 0.18); o.connect(g); g.connect(sortie); o.start(quand); o.stop(quand + 0.2); }
  function semer() {      // on prépare les notes un peu d'avance
    if (!air) return; const A = AIRS[air], n0 = (maintenant() - t0) / spb; if (!ctx || muet()) { fait = Math.max(fait, Math.ceil(n0)); return; }
    while (fait < n0 + 0.4 / spb) { const quand = ctx.currentTime + Math.max(0, t0 + fait * spb - maintenant()), i = fait; fait++; if (i < 0) { peau(quand, 0.25, false); continue; } const p = i % A.par, c = A.accords[Math.floor(i / A.par) % A.accords.length], ch = A.chant[i % A.chant.length];
      if (p === 0) note(c[0], quand, spb * 1.6, 0.2, 'triangle'); else c.slice(1).forEach(f => note(f, quand, spb * 0.7, 0.032, 'triangle')); if (A.batterie) { if (p % 2 === 0) gros(quand); else peau(quand, 0.2, false); peau(quand + spb / 2, 0.06, true); } else if (p === 0) peau(quand, 0.05, true); if (ch) note(ch, quand, spb * 0.95, A.type === 'square' ? 0.03 : 0.085, A.type); }
  }
  return {
    jouer(nom, vitesse, avance = 0) { this.arreter(); try { ctx = ctx || new (window.AudioContext || window.webkitAudioContext)(); if (ctx.state === 'suspended') ctx.resume(); if (!sortie) { sortie = ctx.createDynamicsCompressor(); const g = ctx.createGain(); g.gain.value = 0.8; sortie.connect(g); g.connect(ctx.destination); } } catch (e) { ctx = null; } air = nom; spb = 60 / (vitesse || AIRS[nom].bpm); t0 = maintenant() + 0.12 + avance * spb; fait = -avance; horloge = setInterval(semer, 90); semer(); },
    arreter() { clearInterval(horloge); air = null; }, joue: () => air, temps: () => air ? (maintenant() - t0) / spb : 0, spb: () => spb, par: n => AIRS[n].par, bpm: n => AIRS[n].bpm,
    retard() { return ctx ? (ctx.outputLatency || ctx.baseLatency || 0) : 0; }, bref(f, d) { if (muet() || !ctx || !sortie) return; note(f, ctx.currentTime, d || 0.3, 0.1, 'triangle'); }
  };
}
