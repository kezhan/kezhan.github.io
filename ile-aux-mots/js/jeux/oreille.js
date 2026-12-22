/* L'Île aux Mots : jeu « L'oreille fine » (apprendre à écouter), catégorie Musique et danse, ticket 2026-09-29_jeu-oreille.
   Animals drawn in SVG sing sounds made with the Web Audio API (no audio file); their mouths (or beaks) open on every note.
   1 (the little one, all by picture and voice): a frog, a cat, a dog, a pig or a duck sings. Loud like the lion 🦁📢, or quiet
     like the mouse 🐭🤫? High like the bird 🐦⬆️, or low like the bear 🐻⬇️? The two models sing first (and again after a miss).
   2: two animals sing: who sings the long sound (the short one)? who sings fast (slowly)? how many times does the drum go boom (1 to 4)?
      The drum does not move with each beat: the child counts with the ears.
   3 (the big one): which drawing shows the tune (up, down, up then down, down then up: four choices)? which of three animals sings
     a different note (3 to 5 semitones away)? three singers (low, middle, high, an octave apart) sing, then three notes are sung
     in hiding behind a cloud (a singer can come back): tap the singers in the same order.
   4 (the big one, questions to read, the voice only on request 🔊): two tunes of four notes, the same or different (one note moved
     by a third)? which of five notes has changed? four notes in hiding from three singers who are now close (do, mi, sol).
   The little one keeps the voice at every level. English, German, Luxembourgish or Chinese, never French.
   #test: no sound at all, waits of 10 ms at most, the right answer (or the next singer to tap) carries data-ok.

   Facts used (checked):
   1. Pitch: a higher frequency sounds higher. Equal temperament with A4 = 440 Hz: f = 440 × 2^((n − 69) / 12) for MIDI note n.
      Level 1 models: high motif around A5 to C6 (880 to 1047 Hz), low motif around C3 to E flat 3 (131 to 156 Hz), more than
      two octaves apart. Memory singers, level 3: G3 (196 Hz), G4 (392 Hz), G5 (784 Hz), an octave apart each (an octave
      doubles f); level 4: C4 (261.6 Hz), E4 (329.6 Hz), G4 (392 Hz), do, mi, sol: a major third (4 semitones) then a minor
      third (3 semitones).
   2. Loudness: a bigger amplitude sounds louder. The quiet sound is a tenth of the loud one's amplitude (20 dB lower).
      Pitch and tempo stay the same between the two, so only loudness differs; in length and speed rounds only that differs.
   3. The tunes of levels 3 and 4 are taken from the C major scale (G3 to G5); moving a note by two scale steps is a third,
      3 or 4 semitones (C to E 4, E to G 3, B to D 3, F to A 4); the odd note of level 3 is 3 to 5 semitones away from the
      other two, which sing a note of the scale (D4 to B4), so the odd one is not always in the scale.
   4. Lions roar loudly and mice squeak quietly; small birds sing high and bears growl low: the pictures are reminders,
      the child answers by listening (the mystery singer's mouth opens the same way whatever the sound).
   Luxembourgish checked on lod.lu (API, 29/09/2026): haart (4: laut, "Schwätz e bësse méi haart"), lues (1: leise, 2: langsam),
   sangen (séngs, séngt), Sänger (m., pl. Sänger), Tromm (f., pl. Trommen), dacks (oft, "wéi dacks"), kuerz, anescht,
   selwecht ("dat selwecht"), Reiefolleg (f.), erop (adv.); from other games: héich, déif, laang, séier, Toun (m., pl. Téin),
   Nout (f.), Melodie (f.), verstoppt, Bild (n.). Eifel rule by hand: "de laangen Toun", "de kuerzen Toun", "en aneren Toun".
   To be proofread by a Luxembourgish speaker: "Hei séngt de Léiw haart!", "Lauschter! Elo séngt …!" (the animal keeps its
   lowercase article from the lexicon, so its lod.lu recording is still found and played), "Wien séngt de laangen Toun?",
   "Wéi dacks mécht d'Tromm „bum“?", "Tipp op d'Bild vun der Melodie!", "erop an dann erof", "Wien séngt en aneren Toun?",
   "Lauschter: dat sinn déi dräi Sänger!", "Elo sangen se verstoppt …", "Tipp op d'Sänger an der selwechter Reiefolleg!",
   "Sinn déi zwou Melodien d'selwecht oder anescht?", "Wéi eng Nout huet sech geännert?", the title "Lauschter gutt!".
   Luxembourgish has no voice: only the animal names are heard (lod.lu recordings of the lexicon), the rest is written. */
(() => {
const ID = "oreille", INK = "#1B2D45";
const LS = ["en", "de", "lb", "zh"];
const all = f => ({en:f("en"), de:f("de"), lb:f("lb"), zh:f("zh")});
const WORD = en => THEMES.animals.words.find(w => w.en === en);

/* ---------- texts, in the language being learnt ---------- */
const TX = {
  en:{again:"Again", oops:"Oops! Listen again.",
    hear:n => `Listen: the ${n} is singing!`,
    loudQ:"Loud like the lion, or quiet like the mouse?", pitchQ:"High like the bird, or low like the bear?",
    lion:"The lion sings loud!", mouse:"The mouse sings quietly!", bird:"The bird sings high!", bear:"The bear sings low!",
    loud:"loud", quiet:"quiet", high:"high", low:"low",
    long:"Who sings the long sound?", short:"Who sings the short sound?", fast:"Who sings fast?", slow:"Who sings slowly?",
    count:"How many times does the drum go boom?",
    shape:"Which drawing shows the tune?", up:"up", down:"down", arch:"up, then down", valley:"down, then up",
    odd:"Who sings a different note?",
    meet:"Listen: here are the three singers!", hidden:"Now they sing in hiding…", order:"Tap the singers in the same order!",
    same:"Are the two tunes the same or different?", yes:"the same", no:"different",
    which:"Which note has changed?"},
  de:{again:"Nochmal", oops:"Hoppla! Hör noch mal zu.",
    hear:n => `Hör zu! Jetzt singt ${n}!`,
    loudQ:"Laut wie der Löwe oder leise wie die Maus?", pitchQ:"Hoch wie der Vogel oder tief wie der Bär?",
    lion:"Der Löwe singt laut!", mouse:"Die Maus singt leise!", bird:"Der Vogel singt hoch!", bear:"Der Bär singt tief!",
    loud:"laut", quiet:"leise", high:"hoch", low:"tief",
    long:"Wer singt den langen Ton?", short:"Wer singt den kurzen Ton?", fast:"Wer singt schnell?", slow:"Wer singt langsam?",
    count:"Wie oft macht die Trommel „bum“?",
    shape:"Welches Bild zeigt die Melodie?", up:"nach oben", down:"nach unten", arch:"hoch, dann runter", valley:"runter, dann hoch",
    odd:"Wer singt einen anderen Ton?",
    meet:"Hör zu: Das sind die drei Sänger!", hidden:"Jetzt singen sie versteckt …", order:"Tipp die Sänger in derselben Reihenfolge an!",
    same:"Sind die zwei Melodien gleich oder verschieden?", yes:"gleich", no:"verschieden",
    which:"Welcher Ton hat sich verändert?"},
  lb:{again:"Nach eng Kéier", oops:"Hoppla! Lauschter nach eng Kéier.",
    hear:n => `Lauschter! Elo séngt ${n}!`,
    loudQ:"Haart wéi de Léiw oder lues wéi d'Maus?", pitchQ:"Héich wéi de Vull oder déif wéi de Bier?",
    lion:"Hei séngt de Léiw haart!", mouse:"Hei séngt d'Maus lues!", bird:"Hei séngt de Vull héich!", bear:"Hei séngt de Bier déif!",
    loud:"haart", quiet:"lues", high:"héich", low:"déif",
    long:"Wien séngt de laangen Toun?", short:"Wien séngt de kuerzen Toun?", fast:"Wien séngt séier?", slow:"Wien séngt lues?",
    count:"Wéi dacks mécht d'Tromm „bum“?",
    shape:"Tipp op d'Bild vun der Melodie!", up:"erop", down:"erof", arch:"erop an dann erof", valley:"erof an dann erop",
    odd:"Wien séngt en aneren Toun?",
    meet:"Lauschter: dat sinn déi dräi Sänger!", hidden:"Elo sangen se verstoppt …", order:"Tipp op d'Sänger an der selwechter Reiefolleg!",
    same:"Sinn déi zwou Melodien d'selwecht oder anescht?", yes:"d'selwecht", no:"anescht",
    which:"Wéi eng Nout huet sech geännert?"},
  zh:{again:"再听一次", oops:"哎呀！再听一次。",
    hear:n => `听，${n}在唱歌！`,
    loudQ:"像狮子一样大声，还是像老鼠一样小声？", pitchQ:"像小鸟一样高，还是像熊一样低？",
    lion:"狮子大声唱！", mouse:"老鼠小声唱。", bird:"小鸟唱得高高的！", bear:"熊唱得低低的。",
    loud:"大声", quiet:"小声", high:"高", low:"低",
    long:"谁唱的是长音？", short:"谁唱的是短音？", fast:"谁唱得快？", slow:"谁唱得慢？",
    count:"鼓敲了几下？",
    shape:"哪张图画的是这段旋律？", up:"往上", down:"往下", arch:"先上后下", valley:"先下后上",
    odd:"谁唱的音和别人不一样？",
    meet:"听，这是三位小歌手！", hidden:"现在它们躲起来唱……", order:"按同样的顺序点小歌手！",
    same:"两段旋律一样，还是不一样？", yes:"一样", no:"不一样",
    which:"哪个音变了？"}
};

/* ---------- sounds: Web Audio API on the shared context woken by son.js; nothing at all in test mode ---------- */
const hz = m => 440 * Math.pow(2, (m - 69) / 12);
const snd = (() => {
  let noise = null;
  const ctx = () => { if (TEST) return null; try { ac = ac || new (window.AudioContext || window.webkitAudioContext)(); if (ac.state === "suspended") ac.resume(); return ac; } catch(e) { return null; } };
  // a sung "oo": a sawtooth and a triangle softened by a low-pass filter, a light vibrato on the long notes
  function note(m, dur, at = 0, vol = .3){
    const a = ctx(); if (!a) return;
    const f = hz(m), t = a.currentTime + .03 + at, end = t + dur;
    const v = vol * (m >= 79 ? .6 : m >= 72 ? .8 : 1);   // the ear hears high notes louder: same felt loudness
    const g = a.createGain(), lp = a.createBiquadFilter(), o = a.createOscillator(), o2 = a.createOscillator(), g2 = a.createGain();
    lp.type = "lowpass"; lp.frequency.value = Math.min(3200, f * 3 + 500); lp.Q.value = .7;
    o.type = "sawtooth"; o.frequency.value = f; o2.type = "triangle"; o2.frequency.value = f; g2.gain.value = .6;
    const att = Math.min(.04, dur / 4), rel = Math.min(.08, dur / 3);
    g.gain.setValueAtTime(0, t); g.gain.linearRampToValueAtTime(v, t + att);
    g.gain.setValueAtTime(v, end - rel); g.gain.linearRampToValueAtTime(0, end);
    if (dur > .45) {
      const lfo = a.createOscillator(), lg = a.createGain();
      lfo.frequency.value = 5.5; lg.gain.setValueAtTime(0, t); lg.gain.linearRampToValueAtTime(f * .006, t + .35);
      lfo.connect(lg); lg.connect(o.frequency); lg.connect(o2.frequency); lfo.start(t); lfo.stop(end + .05);
    }
    o.connect(lp); o2.connect(g2); g2.connect(lp); lp.connect(g); g.connect(a.destination);
    o.start(t); o2.start(t); o.stop(end + .05); o2.stop(end + .05);
  }
  // a hand drum: a falling tone (heard even on a tablet speaker) and the tap of the stick
  function drum(at = 0){
    const a = ctx(); if (!a) return;
    const t = a.currentTime + .03 + at;
    const o = a.createOscillator(), g = a.createGain();
    o.type = "triangle"; o.frequency.setValueAtTime(300, t); o.frequency.exponentialRampToValueAtTime(120, t + .16);
    g.gain.setValueAtTime(.0001, t); g.gain.exponentialRampToValueAtTime(.8, t + .006); g.gain.exponentialRampToValueAtTime(.001, t + .3);
    o.connect(g); g.connect(a.destination); o.start(t); o.stop(t + .32);
    if (!noise) { noise = a.createBuffer(1, Math.floor(a.sampleRate * .05), a.sampleRate); const d = noise.getChannelData(0); for (let k = 0; k < d.length; k++) d[k] = (Math.random() * 2 - 1) * (1 - k / d.length); }
    const s = a.createBufferSource(), bp = a.createBiquadFilter(), ng = a.createGain();
    s.buffer = noise; bp.type = "bandpass"; bp.frequency.value = 1800; ng.gain.value = .4;
    s.connect(bp); bp.connect(ng); ng.connect(a.destination); s.start(t);
  }
  return {unlock:() => { ctx(); }, note, drum,
    yay:() => { [72, 76, 79, 84].forEach((m, j) => note(m, j === 3 ? .3 : .09, j * .09, .18)); },
    boo:() => { note(62, .14, 0, .14); note(58, .26, .15, .14); }};
})();
// a little "la-la-la" (sol, mi, sol) around a note
const LA = m => [[m + 3, .28, .08], [m, .28, .08], [m + 3, .5]];
// C major from G3 to G5, for the tunes of levels 3 and 4
const SC = [55, 57, 59, 60, 62, 64, 65, 67, 69, 71, 72, 74, 76, 77, 79];
// the three memory singers (low, middle, high): level 3 G3, G4, G5 (an octave apart); level 4 C4, E4, G4 (do, mi, sol: 4 and 3 semitones)
const PITCH = {3:[55, 67, 79], 4:[60, 64, 67]};
const COMP = ["cat", "dog", "pig", "duck", "frog", "lion", "mouse"];  // singers for comparisons (not the bird and the bear: "high", "low")

/* ---------- drawings: faces with a mouth (or a beak) that opens ---------- */
const O = `stroke="${INK}" stroke-width="2.5"`;
const eye = (x, y, r = 5.5) => `<circle cx="${x}" cy="${y}" r="${r}" fill="${INK}"/><circle cx="${(x + r * .35).toFixed(1)}" cy="${(y - r * .35).toFixed(1)}" r="${(r * .38).toFixed(1)}" fill="#fff"/>`;
const eyes = (y, dx = 13, r) => eye(60 - dx, y, r) + eye(60 + dx, y, r);
const cheeks = (y, dx = 24) => `<ellipse cx="${60 - dx}" cy="${y}" rx="6.5" ry="4" fill="#FF7A93" opacity=".45"/><ellipse cx="${60 + dx}" cy="${y}" rx="6.5" ry="4" fill="#FF7A93" opacity=".45"/>`;
// the mouth hangs from its top edge: closed it is a thin line, open a round "O" with a tongue
const mouth = (y, rx = 8, ry = 7) => `<g class="or-m"><ellipse cx="60" cy="${y + ry}" rx="${rx}" ry="${ry}" fill="#7A1F2B" stroke="${INK}" stroke-width="1.5"/><ellipse cx="60" cy="${(y + ry * 1.45).toFixed(1)}" rx="${(rx * .45).toFixed(1)}" ry="${(ry * .35).toFixed(1)}" fill="#FF8A9A"/></g>`;
const whisk = y => `<path d="M46 ${y}L22 ${y - 6}M46 ${y + 4}L22 ${y + 6}M74 ${y}L98 ${y - 6}M74 ${y + 4}L98 ${y + 6}" stroke="${INK}" stroke-width="1.6" stroke-linecap="round"/>`;
const DRAW = {
  lion:() => {
    let m = "";
    for (let k = 0; k < 12; k++) { const a = k * Math.PI / 6; m += `<circle cx="${(60 + 41 * Math.cos(a)).toFixed(1)}" cy="${(62 + 41 * Math.sin(a)).toFixed(1)}" r="16" fill="#D9771E"/>`; }
    return m + `<circle cx="60" cy="62" r="42" fill="#E8891C"/><circle cx="36" cy="36" r="9" fill="#FFC857" ${O}/><circle cx="84" cy="36" r="9" fill="#FFC857" ${O}/>`
      + `<circle cx="60" cy="64" r="32" fill="#FFC857" ${O}/>` + eyes(56) + `<ellipse cx="60" cy="77" rx="15" ry="10" fill="#FFE3A3"/>`
      + `<path d="M54 69h12l-6 6z" fill="#7A4A1E"/>` + mouth(79) + cheeks(72);
  },
  mouse:() => `<circle cx="28" cy="36" r="21" fill="#AEB5C2" ${O}/><circle cx="28" cy="36" r="12" fill="#FFB3C1"/><circle cx="92" cy="36" r="21" fill="#AEB5C2" ${O}/><circle cx="92" cy="36" r="12" fill="#FFB3C1"/>`
    + `<ellipse cx="60" cy="68" rx="33" ry="31" fill="#C5CBD6" ${O}/>` + eyes(60, 12, 5) + whisk(76)
    + `<circle cx="60" cy="74" r="4.5" fill="#FF7A93" stroke="${INK}" stroke-width="1.5"/>` + mouth(81, 6, 6) + cheeks(74, 22),
  bear:() => `<circle cx="30" cy="32" r="13" fill="#8B5A2B" ${O}/><circle cx="30" cy="32" r="6.5" fill="#D9A066"/><circle cx="90" cy="32" r="13" fill="#8B5A2B" ${O}/><circle cx="90" cy="32" r="6.5" fill="#D9A066"/>`
    + `<circle cx="60" cy="66" r="36" fill="#A0673A" ${O}/><ellipse cx="60" cy="80" rx="20" ry="15" fill="#E8C39E"/>` + eyes(58, 14)
    + `<ellipse cx="60" cy="72" rx="7" ry="5" fill="${INK}"/>` + mouth(79) + cheeks(76, 27),
  bird:() => `<ellipse cx="52" cy="24" rx="4" ry="10" transform="rotate(-25 52 24)" fill="#0277BD"/><ellipse cx="60" cy="21" rx="4" ry="11" fill="#0277BD"/><ellipse cx="68" cy="24" rx="4" ry="10" transform="rotate(25 68 24)" fill="#0277BD"/>`
    + `<ellipse cx="24" cy="74" rx="10" ry="18" transform="rotate(20 24 74)" fill="#29B6F6" ${O}/><ellipse cx="96" cy="74" rx="10" ry="18" transform="rotate(-20 96 74)" fill="#29B6F6" ${O}/>`
    + `<circle cx="60" cy="64" r="36" fill="#4FC3F7" ${O}/><ellipse cx="60" cy="87" rx="20" ry="11" fill="#E1F5FE"/>` + eyes(56) + mouth(72, 7, 7)
    + `<g class="or-bk"><path d="M51 74L69 74L60 85Z" fill="#F57C00" stroke="${INK}" stroke-width="1.5" stroke-linejoin="round"/></g>`
    + `<path d="M48 69Q60 62 72 69L60 79Z" fill="#FFB300" stroke="${INK}" stroke-width="1.5" stroke-linejoin="round"/>` + cheeks(72),
  frog:() => `<circle cx="38" cy="40" r="15" fill="#66BB6A" ${O}/><circle cx="82" cy="40" r="15" fill="#66BB6A" ${O}/><ellipse cx="60" cy="72" rx="46" ry="32" fill="#66BB6A" ${O}/>`
    + `<circle cx="38" cy="40" r="9.5" fill="#fff" stroke="${INK}" stroke-width="1.5"/><circle cx="82" cy="40" r="9.5" fill="#fff" stroke="${INK}" stroke-width="1.5"/>` + eye(38, 41, 4.5) + eye(82, 41, 4.5)
    + `<circle cx="55" cy="62" r="1.8" fill="${INK}"/><circle cx="65" cy="62" r="1.8" fill="${INK}"/>` + mouth(72, 20, 10) + cheeks(80, 32),
  cat:() => `<path d="M28 50L32 14L56 36Z" fill="#F6A04D" ${O} stroke-linejoin="round"/><path d="M33 42L35 22L48 35Z" fill="#FFB3C1"/><path d="M92 50L88 14L64 36Z" fill="#F6A04D" ${O} stroke-linejoin="round"/><path d="M87 42L85 22L72 35Z" fill="#FFB3C1"/>`
    + `<circle cx="60" cy="66" r="34" fill="#F6A04D" ${O}/><path d="M60 34V44M51 36L53 44M69 36L67 44" stroke="#C7661A" stroke-width="3" stroke-linecap="round"/>`
    + eyes(60) + `<path d="M55 71H65L60 76Z" fill="#FF7A93"/>` + whisk(76) + mouth(79, 7, 7) + cheeks(74),
  dog:() => `<ellipse cx="27" cy="58" rx="12" ry="25" transform="rotate(18 27 58)" fill="#6D4C41" ${O}/><ellipse cx="93" cy="58" rx="12" ry="25" transform="rotate(-18 93 58)" fill="#6D4C41" ${O}/>`
    + `<circle cx="60" cy="62" r="33" fill="#D7B48A" ${O}/><ellipse cx="74" cy="52" rx="11" ry="10" fill="#B8895A"/><ellipse cx="60" cy="76" rx="18" ry="13" fill="#F1DEC4"/>`
    + eyes(54) + `<ellipse cx="60" cy="69" rx="7" ry="5" fill="${INK}"/>` + mouth(76, 7, 7) + cheeks(70, 25),
  pig:() => `<path d="M30 42L26 14L52 32Z" fill="#F48FB1" ${O} stroke-linejoin="round"/><path d="M90 42L94 14L68 32Z" fill="#F48FB1" ${O} stroke-linejoin="round"/>`
    + `<circle cx="60" cy="66" r="34" fill="#F8BBD0" ${O}/>` + eyes(54, 14)
    + `<ellipse cx="60" cy="70" rx="14" ry="10" fill="#F48FB1" ${O}/><ellipse cx="55" cy="70" rx="2.6" ry="3.6" fill="#AD1457"/><ellipse cx="65" cy="70" rx="2.6" ry="3.6" fill="#AD1457"/>`
    + mouth(84, 7, 6) + cheeks(76, 26),
  duck:() => `<circle cx="60" cy="62" r="36" fill="#FFE082" ${O}/><path d="M56 27C54 18 60 14 66 18" fill="none" stroke="#F9A825" stroke-width="4" stroke-linecap="round"/>`
    + eyes(54, 14) + mouth(74, 12, 7)
    + `<g class="or-bk"><ellipse cx="60" cy="83" rx="16" ry="6" fill="#EF6C00" ${O}/></g>`
    + `<ellipse cx="60" cy="75" rx="21" ry="8" fill="#FB8C00" ${O}/><circle cx="55" cy="73" r="1.4" fill="${INK}"/><circle cx="65" cy="73" r="1.4" fill="${INK}"/>` + cheeks(70, 27)
};
const DRUM = `<svg class="or-face" viewBox="0 0 120 110" aria-hidden="true">
<path d="M18 50V86A42 13 0 0 0 102 86V50Z" fill="#E53935" stroke="${INK}" stroke-width="3" stroke-linejoin="round"/>
<path d="M21 60L34 84L48 60L62 86L76 60L90 84L99 62" fill="none" stroke="#FFE082" stroke-width="3" stroke-linejoin="round"/>
<ellipse cx="60" cy="50" rx="42" ry="13" fill="#FFF8E1" stroke="${INK}" stroke-width="3"/>
<path d="M22 8L50 44M98 8L70 44" stroke="#8D6E63" stroke-width="5" stroke-linecap="round"/>
<circle cx="22" cy="8" r="6" fill="#FFC43D" stroke="${INK}" stroke-width="2"/><circle cx="98" cy="8" r="6" fill="#FFC43D" stroke="${INK}" stroke-width="2"/></svg>`;
// the four tune shapes of level 3: the height of each of the four notes (a smaller y is higher)
const SHAPE_Y = {up:[50, 36, 22, 8], down:[8, 22, 36, 50], arch:[46, 26, 8, 34], valley:[12, 32, 50, 24]};
const shapeSVG = k => {
  const ys = SHAPE_Y[k], xs = [14, 40, 66, 92];
  return `<svg class="or-curve" viewBox="0 0 106 58" aria-hidden="true"><polyline points="${xs.map((x, j) => x + "," + ys[j]).join(" ")}" fill="none" stroke="#1C7FA6" stroke-width="4" stroke-linecap="round" stroke-linejoin="round"/>`
    + xs.map((x, j) => `<circle cx="${x}" cy="${ys[j]}" r="6" fill="#FFC43D" stroke="${INK}" stroke-width="2.5"/>`).join("") + `</svg>`;
};

addStyle(`
.or-stage{display:flex; flex-direction:column; align-items:center; gap:12px; width:100%}
.or-row{display:flex; justify-content:center; align-items:stretch; gap:10px; width:100%}
.or-singer{position:relative; flex:1 1 0; min-width:0; max-width:170px; padding:8px 6px 6px; background:#fff; border-radius:18px;
  display:flex; flex-direction:column; align-items:center; gap:2px; color:var(--ink); font:inherit; transition:transform .15s, background-color .15s}
div.or-singer{border:3px solid var(--ink)}
.or-solo{flex:none; width:clamp(120px,36vw,170px); background:#FFF3DA}
.or-face{display:block; width:100%; max-width:130px; height:auto; overflow:visible; pointer-events:none}
.or-name{font-family:var(--display); font-weight:600; font-size:clamp(14px,3.8vw,18px); line-height:1.1; text-align:center; overflow-wrap:anywhere}
.or-badge{position:absolute; top:-12px; right:-8px; width:clamp(34px,10vw,46px); height:clamp(34px,10vw,46px); display:flex; align-items:center; justify-content:center;
  font-size:clamp(18px,5.5vw,26px); line-height:1; background:#fff; border:3px solid var(--ink); border-radius:50%}
.or-singer.or-on{background:#FFF3B0; transform:translateY(-4px)}
.or-m{transform-box:fill-box; transform-origin:50% 0; transform:scaleY(.14); transition:transform .08s ease-out}
.or-open .or-m{transform:scaleY(1)} .or-soft.or-open .or-m{transform:scaleY(.45)}
.or-bk{transition:transform .08s ease-out} .or-open .or-bk{transform:translateY(9px)} .or-soft.or-open .or-bk{transform:translateY(4px)}
.or-open .or-face{animation:or-bob .22s ease-in-out infinite alternate}
@keyframes or-bob{from{transform:translateY(0)} to{transform:translateY(-4px) rotate(-2deg)}}
.or-ok{background:#C9F2DF!important} .or-ko{background:#FFD6CF!important; animation:shake .4s}
.or-choices{display:grid; grid-template-columns:repeat(2,minmax(0,1fr)); gap:10px; width:100%; max-width:460px}
.or-choices.or-4{grid-template-columns:repeat(4,minmax(0,1fr))}
.or-ch{background:#fff; padding:10px 6px; min-height:78px; display:flex; flex-direction:column; align-items:center; justify-content:center; gap:4px;
  font-family:var(--display); font-weight:600; font-size:clamp(15px,4vw,19px); line-height:1.15; text-align:center; color:var(--ink); overflow-wrap:anywhere}
.or-ch b{font-size:clamp(30px,8vw,40px); line-height:1}
.or-dots{font-size:13px; letter-spacing:1px; white-space:nowrap}
.or-curve{display:block; width:100%; max-width:120px; height:auto}
.or-bubs{display:flex; gap:8px; justify-content:center; flex-wrap:wrap}
.or-bub{width:clamp(46px,13vw,58px); height:clamp(46px,13vw,58px); padding:0; border-radius:50%; background:#fff; color:var(--ink);
  display:flex; align-items:center; justify-content:center; font-family:var(--display); font-weight:700; font-size:24px}
.or-bub.or-lit{background:#FFE45C; transform:scale(1.15)}
.or-slots{display:flex; gap:8px; justify-content:center; flex-wrap:wrap}
.or-slot{width:50px; height:50px; display:flex; align-items:center; justify-content:center; font-size:28px; line-height:1;
  background:#fff; border:3px dashed var(--ink); border-radius:14px}
.or-slot.or-done{border-style:solid; background:#C9F2DF}
.or-cloud{position:relative; width:clamp(130px,38vw,190px); height:84px; display:flex; align-items:center; justify-content:center;
  font-size:70px; line-height:1; transition:transform .1s}
.or-cloud span{position:absolute; right:14%; top:4px; font-size:28px; opacity:.35; transition:opacity .1s}
.or-cloud.or-open{transform:scale(1.14)} .or-cloud.or-open span{opacity:1}
.or-drum{width:clamp(130px,38vw,180px); padding:8px; background:#FFF3DA; border:3px solid var(--ink); border-radius:24px}
.or-drum.or-on{animation:or-wig .3s ease-in-out infinite alternate}
@keyframes or-wig{from{transform:rotate(-4deg)} to{transform:rotate(4deg)}}
.or-still, .or-still *{animation:none!important; transition:none!important}
.or-fly{position:fixed; z-index:60; font-size:26px; pointer-events:none; color:var(--ink)}
`);

registerGame({id:ID, em:"👂", name:"L'oreille fine (apprendre à écouter)", multi:true, cat:"musique",
  title:{en:"Sharp ears", de:"Spitz die Ohren!", lb:"Lauschter gutt!", zh:"竖起小耳朵"},
  sub:{en:"Loud or quiet? High or low?", de:"Laut oder leise? Hoch oder tief?", lb:"Haart oder lues? Héich oder déif?", zh:"大声还是小声？高还是低？"}}, function () {
  const lang = LS.includes(langOf()) ? langOf() : "en", X = TX[lang];
  const lvl = levelOf(ID), little = S.kid === "p4", reading = lvl === 4 && !little;
  const gen = GEN, calm = () => fx.calm();
  const wait = ms => new Promise(r => loops.push(setTimeout(r, TEST ? Math.min(ms, 10) : Math.max(0, ms))));
  const numWord = n => lang === "en" ? numberWords(n) : typeof numberIn === "function" ? numberIn(n, lang) : String(n);
  const praiseOf = () => { const p = (PHRASES[lang] || PHRASES.en).praise; return p[rnd(p.length)]; };
  snd.unlock(); // still inside the tap that opened the game

  /* ---------- screen ---------- */
  const body = $("gameBody"); body.innerHTML = "";
  const prompt = el("p", "prompt"), tools = el("div", "row"), stage = el("div", "or-stage" + (TEST || calm() ? " or-still" : ""));
  tools.style.justifyContent = "center";
  body.append(prompt, tools, stage);
  const setPrompt = (em, txt, sub) => {
    prompt.textContent = `${em} ${txt}`;
    if (sub) { const s = el("small"); s.textContent = sub; prompt.append(s); }
  };
  // an instruction: written, and said (at level 4 the big one reads it: a short pause instead of the voice)
  const tell = async (em, txt, ms = 1200) => { setPrompt(em, txt); if (reading) await wait(ms); else await say(txt, lang); return alive(gen); };

  /* ---------- rounds ---------- */
  const KINDS = {1:["loud", "pitch"], 2:["long", "fast", "count"], 3:["shape", "odd", "memory"], 4:["same", "which", "memory"]}[lvl];
  const total = lvl === 1 ? 6 : 8, order = shuffle(KINDS);
  const plan = Array.from({length:total}, (_, k) => order[k % order.length]);
  // answers drawn from a shuffled bag: loud and quiet (or 1, 2, 3, 4 beats) come as often as each other
  const bags = {};
  const draw = (k, list) => { if (!bags[k] || !bags[k].length) bags[k] = shuffle(list); return bags[k].pop(); };
  const seen = new Set(), res = [];
  let i = 0, cur = null, tries = 0, phase = "listen", pos = 0;

  function singer(kind, opts = {}){
    const w = WORD(kind);
    const b = el(opts.button ? "button" : "div", "or-singer" + (opts.button ? " chunky" : "") + (opts.solo ? " or-solo" : ""),
      `<svg class="or-face" viewBox="0 0 120 120" aria-hidden="true">${DRAW[kind]()}</svg>`);
    if (opts.badge) b.append(el("span", "or-badge", opts.badge));
    const n = el("span", "or-name"); n.textContent = w ? w[lang] : ""; b.append(n);
    if (opts.button) { b.setAttribute("aria-label", w ? w[lang] : kind); b.onclick = () => (cur.seq ? tapSinger : choose)(s, b); }
    const s = {kind, w, el:b};
    return s;
  }
  function choice(html, cls){
    const b = el("button", "or-ch chunky" + (cls ? " " + cls : ""), html);
    b.onclick = () => choose(null, b);
    return b;
  }
  const flyNote = b => {
    if (calm() || !b.isConnected) return;
    const r = b.getBoundingClientRect(), n = el("div", "or-fly");
    n.textContent = ["♪", "♫", "🎵"][rnd(3)];
    n.style.left = (r.left + r.width * (.3 + Math.random() * .4)) + "px"; n.style.top = (r.top + r.height * .35) + "px";
    document.body.append(n);
    n.animate([{transform:"translate(-50%,-50%) scale(.6)", opacity:1}, {transform:`translate(calc(-50% + ${rnd(60) - 30}px), calc(-50% - 70px)) scale(1.2)`, opacity:0}],
      {duration:900, easing:"ease-out"}).onfinish = () => n.remove();
  };
  // an animal (or the cloud) sings notes [[midi, seconds, pause after]]: the sound is scheduled at once, the mouth follows it
  async function sing(s, notes, vol = .3, o = {}){
    let at = 0;
    const tune = notes.map(([m, d, p]) => { const n = {m, d, at}; at += d + (p || 0); return n; });
    tune.forEach(n => snd.note(n.m, n.d, n.at, vol));
    const t0 = performance.now(), until = t => wait(t0 + t * 1000 - performance.now());
    s.el.classList.add("or-on"); if (o.small) s.el.classList.add("or-soft");
    for (let j = 0; j < tune.length; j++) {
      await until(tune[j].at); if (!alive(gen)) return false;
      s.el.classList.add("or-open"); flyNote(s.el); if (o.onNote) o.onNote(j);
      await until(tune[j].at + tune[j].d);
      s.el.classList.remove("or-open"); if (o.onNote) o.onNote(-1);
      if (!alive(gen)) return false;
    }
    s.el.classList.remove("or-on", "or-soft");
    return alive(gen);
  }
  const row = (...els) => { const r = el("div", "or-row"); r.append(...els); return r; };
  const walk = n => {   // a tune of n notes in the scale, moving by one or two steps
    const a = [3 + rnd(6)];
    while (a.length < n) { const s = [-2, -1, 1, 2][rnd(4)]; let x = a[a.length - 1] + s; if (x < 1 || x > 13) x = a[a.length - 1] - s; a.push(x); }
    return a;
  };
  const moved = (a, k) => { const b = a.slice(); let d = rnd(2) ? 2 : -2; if (b[k] + d < 0 || b[k] + d >= SC.length) d = -d; b[k] += d; return b; };
  const shapeTune = k => {
    const st = () => 1 + rnd(2), a = [];
    if (k === "up") { a.push(2 + rnd(4)); for (let j = 0; j < 3; j++) a.push(a[j] + st()); }
    else if (k === "down") { a.push(8 + rnd(4)); for (let j = 0; j < 3; j++) a.push(a[j] - st()); }
    else if (k === "arch") { a.push(2 + rnd(3)); a.push(a[0] + st()); a.push(a[1] + st()); a.push(a[2] - st()); }
    else { a.push(9 + rnd(3)); a.push(a[0] - st()); a.push(a[1] - st()); a.push(a[2] + st()); }
    return a.map(x => SC[x]);
  };

  function make(kind){
    const r = {kind, key:"ear:" + kind, ask:"before"};
    const q = k => { r.qAll = all(L => TX[L][k]); r.text = X[k]; };
    if (kind === "loud" || kind === "pitch") {
      // level 1: the lion and the mouse (the bird and the bear) show their sound, a third animal sings: like which one?
      const loud = kind === "loud", yes = draw(kind, [true, false, true, false]), who = draw("solo", ["frog", "cat", "dog", "pig", "duck"]);
      const mA = loud ? LA(62) : LA(81), mB = loud ? LA(62) : LA(48), vA = loud ? .5 : .3, vB = loud ? .05 : .3;
      r.em = loud ? "📢 🤫" : "⬆️ ⬇️"; q(loud ? "loudQ" : "pitchQ"); r.ask = "after"; r.introOnMiss = true;
      r.build = () => {
        r.solo = singer(who, {solo:true});
        const A = singer(loud ? "lion" : "bird", {button:true, badge:loud ? "📢" : "⬆️"}), B = singer(loud ? "mouse" : "bear", {button:true, badge:loud ? "🤫" : "⬇️"});
        r.A = A; r.B = B; r.right = (yes ? A : B).el;
        stage.append(r.solo.el, row(A.el, B.el));
      };
      r.intro = async () => {
        if (!(await tell(`${r.A.w.e} ${loud ? "📢" : "⬆️"}`, X[loud ? "lion" : "bird"]))) return false;
        if (!(await sing(r.A, mA, vA))) return false;
        await wait(350); if (!alive(gen)) return false;
        if (!(await tell(`${r.B.w.e} ${loud ? "🤫" : "⬇️"}`, X[loud ? "mouse" : "bear"]))) return false;
        if (!(await sing(r.B, mB, vB, {small:loud}))) return false;
        await wait(450); return alive(gen);
      };
      r.play = async () => {
        if (!(await tell(`${r.solo.w.e} 👂`, X.hear(r.solo.w[lang])))) return false;
        return sing(r.solo, yes ? mA : mB, yes ? vA : vB);
      };
      const word = X[loud ? (yes ? "loud" : "quiet") : (yes ? "high" : "low")];
      r.done = () => `${loud ? (yes ? "📢" : "🤫") : (yes ? "⬆️" : "⬇️")} ${word}`;
      r.sayDone = () => word;
      r.after = () => yes ? sing(r.A, mA, vA) : sing(r.B, mB, vB, {small:loud});
    } else if (kind === "long" || kind === "fast") {
      // level 2: two animals, the same note; only the length (or the speed) differs
      const isLong = kind === "long", askIt = draw(kind + "q", [true, false, true, false]), firstIt = draw(kind + "p", [true, false]);
      const m = 62 + rnd(6);
      r.em = isLong ? (askIt ? "⏳" : "⚡") : (askIt ? "🐇" : "🐢");
      q(isLong ? (askIt ? "long" : "short") : (askIt ? "fast" : "slow"));
      const a = isLong ? [[m, 1.5]] : Array.from({length:7}, () => [m, .12, .08]);   // long, or fast: 7 notes in 1.4 s
      const b = isLong ? [[m, .3]] : Array.from({length:3}, () => [m, .3, .2]);     // short, or slow: 3 notes in 1.5 s
      r.build = () => {
        r.s = pick(COMP, 2).map(k => singer(k, {button:true}));
        r.right = r.s[askIt === firstIt ? 0 : 1].el;
        stage.append(row(r.s[0].el, r.s[1].el));
      };
      r.play = async () => {
        if (!(await sing(r.s[0], firstIt ? a : b))) return false;
        await wait(600); if (!alive(gen)) return false;
        return sing(r.s[1], firstIt ? b : a);
      };
    } else if (kind === "count") {
      const n = draw("count", [1, 2, 3, 4]);
      r.em = "🥁"; q("count");
      r.build = () => {
        r.drum = {el:el("div", "or-drum", DRUM)};
        const box = el("div", "or-choices or-4");
        [1, 2, 3, 4].forEach(k => { const b = choice(`<b>${k}</b><span class="or-dots">${"●".repeat(k)}</span>`); if (k === n) r.right = b; box.append(b); });
        stage.append(r.drum.el, box);
      };
      r.play = async () => {
        for (let k = 0; k < n; k++) snd.drum(k * .55);
        // it wobbles, always as long as for four beats: the beats are counted by ear, not by eye
        r.drum.el.classList.add("or-on");
        await wait(4 * 550 + 250);
        r.drum.el.classList.remove("or-on");
        return alive(gen);
      };
      r.done = () => `🥁 × ${n}`;
      // the answer to "how many times": once, twice / einmal, zweimal; Chinese counts beats with the classifier 下, and 两 before it: 两下
      r.sayDone = () => ({en:["Once", "Twice", "Three times", "Four times"], de:["Einmal", "Zweimal", "Dreimal", "Viermal"],
        zh:["一下", "两下", "三下", "四下"]}[lang] || [])[n - 1] || numWord(n);
    } else if (kind === "shape") {
      // level 3: one animal sings four notes; which of the four drawings is its tune?
      const k = draw("shape", ["up", "down", "arch", "valley"]), tune = shapeTune(k), who = pick(COMP, 1)[0];
      r.em = "📈"; q("shape");
      r.build = () => {
        r.solo = singer(who, {solo:true});
        const box = el("div", "or-choices");
        ["up", "down", "arch", "valley"].forEach(s => { const b = choice(`${shapeSVG(s)}<span></span>`); b.querySelector("span").textContent = X[s]; if (s === k) r.right = b; box.append(b); });
        stage.append(r.solo.el, box);
      };
      r.play = () => sing(r.solo, tune.map(m => [m, .42, .08]));
      r.done = () => X[k];
    } else if (kind === "odd") {
      // level 3: three animals; two sing the same note, one a note 3 to 5 semitones away
      const base = SC[4 + rnd(6)], d = (3 + rnd(3)) * (rnd(2) ? 1 : -1), odd = draw("odd", [0, 1, 2]);
      r.em = "🔍"; q("odd");
      r.build = () => {
        r.s = pick(COMP, 3).map(k => singer(k, {button:true}));
        r.right = r.s[odd].el;
        stage.append(row(...r.s.map(s => s.el)));
      };
      r.play = async () => {
        for (let j = 0; j < 3; j++) {
          if (!(await sing(r.s[j], [[j === odd ? base + d : base, .6]]))) return false;
          await wait(350); if (!alive(gen)) return false;
        }
        return true;
      };
    } else if (kind === "memory") {
      // three singers (low, middle, high) sing their note, then a tune of 3 (level 4: 4) of their notes comes from the cloud
      const n = lvl >= 4 ? 4 : 3, P = PITCH[lvl >= 4 ? 4 : 3];
      // a singer can come back, but at least two singers take part and none sings three times in a row
      let seq;
      do { seq = Array.from({length:n}, () => rnd(3)); }
      while (new Set(seq).size < 2 || seq.some((x, j) => j >= 2 && x === seq[j - 1] && x === seq[j - 2]));
      r.seq = seq; r.pitch = P; r.em = "🧠"; q("order"); r.ask = "after";
      r.build = () => {
        r.cloud = {el:el("div", "or-cloud", "☁️<span>🎶</span>")};
        r.singers = ["bear", "frog", "bird"].map((k, j) => { const s = singer(k, {button:true, badge:["⬇️", "➡️", "⬆️"][j]}); s.idx = j; return s; });
        r.slots = el("div", "or-slots");
        stage.append(r.cloud.el, row(...r.singers.map(s => s.el)), r.slots);
        r.reset();
      };
      r.reset = () => {
        pos = 0; r.slots.innerHTML = "";
        seq.forEach(() => r.slots.append(el("span", "or-slot", "❓")));
      };
      r.play = async () => {
        if (!(await tell("🎤", X.meet))) return false;
        for (let j = 0; j < 3; j++) {
          if (!(await sing(r.singers[j], [[P[j], .5]]))) return false;
          await wait(250); if (!alive(gen)) return false;
        }
        await wait(300); if (!alive(gen)) return false;
        if (!(await tell("☁️", X.hidden, 900))) return false;
        await wait(250); if (!alive(gen)) return false;
        return sing(r.cloud, seq.map(j => [P[j], .45, .25]));
      };
    } else if (kind === "same" || kind === "which") {
      // level 4: two animals sing a tune; the second one sings it the same, or with one note moved by a third
      const isSame = kind === "same", n = isSame ? 4 : 5, a = walk(n);
      const same = isSame ? draw("same", [true, false, true, false]) : false;
      const k = isSame ? rnd(4) : draw("which", [0, 1, 2, 3, 4]);
      const b = same ? a : moved(a, k);
      const A = a.map(x => [SC[x], .34, .06]), B = b.map(x => [SC[x], .34, .06]);
      r.em = isSame ? "🎶" : "🔎"; q(isSame ? "same" : "which");
      r.build = () => {
        r.s = pick(COMP, 2).map(x => singer(x));
        stage.append(row(r.s[0].el, r.s[1].el));
        if (isSame) {
          const box = el("div", "or-choices"), y = choice(`<b>=</b><span></span>`), no = choice(`<b>≠</b><span></span>`);
          y.querySelector("span").textContent = X.yes; no.querySelector("span").textContent = X.no;
          r.right = same ? y : no; box.append(y, no); stage.append(box);
        } else {
          r.bubs = el("div", "or-bubs");
          for (let j = 0; j < n; j++) { const bb = choice(String(j + 1), "or-bub"); bb.classList.remove("or-ch"); if (j === k) r.right = bb; r.bubs.append(bb); }
          stage.append(r.bubs);
        }
      };
      const light = j => { if (r.bubs) [...r.bubs.children].forEach((x, m) => x.classList.toggle("or-lit", m === j)); };
      r.play = async () => {
        if (!(await sing(r.s[0], A, .3, {onNote:light}))) return false;
        await wait(800); if (!alive(gen)) return false;
        return sing(r.s[1], B, .3, {onNote:light});
      };
      // an ordinal: the third note, der dritte Ton, 第三个音 (Luxembourgish has no voice beyond the lexicon: the number)
      if (!isSame) {
        r.done = () => `🔎 ${k + 1}`;
        r.sayDone = () => ({en:["The first note", "The second note", "The third note", "The fourth note", "The fifth note"],
          de:["Der erste Ton", "Der zweite Ton", "Der dritte Ton", "Der vierte Ton", "Der fünfte Ton"],
          zh:["第一个音", "第二个音", "第三个音", "第四个音", "第五个音"]}[lang] || [])[k] || numWord(k + 1);
      }
    }
    return r;
  }

  /* ---------- the right answer is marked for the recette only while an answer is expected ---------- */
  function mark(){
    stage.querySelectorAll("[data-ok]").forEach(x => delete x.dataset.ok);
    if (phase !== "answer" || !cur) return;
    markOk(cur.seq ? cur.singers[cur.seq[pos]].el : cur.right);
  }
  function drawTools(){
    tools.innerHTML = "";
    const again = el("button", "speak chunky", `👂 <span></span>`);
    again.querySelector("span").textContent = X.again;
    again.onclick = () => replay();
    tools.append(again);
    if (reading) { // level 4: the question is read; the voice only when asked (a hint)
      const h = el("button", "chip", "🔊"); h.setAttribute("aria-label", X.again);
      h.onclick = () => { if (!alive(gen)) return; G.hints++; say(cur.text, lang); };
      tools.append(h);
    }
    tools.append(bridgeBtn(cur.qAll));
  }
  async function listen(){
    phase = "listen"; mark();
    if (cur.reset) cur.reset();
    if (!(await cur.play())) return false;
    setPrompt(cur.em, cur.text);
    if (cur.ask === "after" && !reading) say(cur.text, lang);
    phase = "answer"; mark();
    return true;
  }
  async function round(){
    if (!alive(gen)) return;
    if (i >= total) return finish();
    cur = make(plan[i]); tries = 0; phase = "listen";
    renderDots(res, total, i);
    stage.innerHTML = ""; cur.build(); drawTools(); mark();
    setPrompt(cur.em, "👂");
    await wait(TEST ? 0 : 400); if (!alive(gen)) return;
    if (cur.intro && !seen.has(cur.kind)) { seen.add(cur.kind); if (!(await cur.intro())) return; }
    if (cur.ask === "before") { if (!(await tell(cur.em, cur.text, 1500))) return; await wait(300); if (!alive(gen)) return; }
    await listen();
  }
  async function replay(){
    if (!alive(gen) || phase !== "answer") return;
    G.replays++;
    await listen();
  }
  async function miss(b){
    tries++; phase = "listen"; mark();
    snd.boo(); fx.wrong();
    b.classList.remove("or-ko"); void b.offsetWidth; b.classList.add("or-ko");
    setPrompt("🙉", X.oops);
    await Promise.all([say(X.oops, lang), wait(700)]); if (!alive(gen)) return;
    b.classList.remove("or-ko");
    if (cur.introOnMiss && cur.intro && !(await cur.intro())) return;
    await wait(250); if (!alive(gen)) return;
    await listen();
  }
  function choose(s, b){
    if (!alive(gen)) return;
    G.taps++;
    if (phase !== "answer") return;   // the animals are singing: listen first
    if (b === cur.right) win(b); else miss(b);
  }
  function tapSinger(s, b){
    if (!alive(gen)) return;
    G.taps++;
    if (phase !== "answer") return;
    sing(s, [[cur.pitch[s.idx], .35]]);    // the singer answers with its own note
    const slot = cur.slots.children[pos];
    if (s.idx === cur.seq[pos]) {
      slot.textContent = s.w.e; slot.classList.add("or-done");
      pos++;
      if (pos >= cur.seq.length) return win(b);
      mark();
    } else {
      slot.textContent = "❌";
      miss(b);
    }
  }
  async function win(b){
    phase = "done"; mark();
    const first = tries === 0;
    if (first) addStar();
    logRound(cur.key, first, tries + 1, {lvl, lang});
    res.push(first ? 1 : 0); renderDots(res, total, -1);
    b.classList.add("or-ok"); fx.bounce(b);
    const praise = praiseOf();
    setPrompt("🎉", praise, cur.done ? cur.done() : "");
    snd.yay();
    await Promise.all([say(praise + (cur.sayDone ? " " + cur.sayDone() : ""), lang), wait(600)]); if (!alive(gen)) return;
    if (cur.after && !(await cur.after())) return;
    await wait(500); if (!alive(gen)) return;
    i++; round();
  }

  startSession(ID, null, total);
  round();
});
})();
