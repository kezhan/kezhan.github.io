/* Noël autour du monde : tous les dessins du jeu, en SVG écrit à la main (aucune image extérieure).
 * Chaque dessin tient dans un carré de 100 sur 100. */
window.DESSINS = (() => {
  'use strict';
  const svg = (corps, vb = '0 0 100 100') =>
    `<svg viewBox="${vb}" xmlns="http://www.w3.org/2000/svg" aria-hidden="true" focusable="false">${corps}</svg>`;
  const oeil = (x, y, r = 3.2) =>
    `<circle cx="${x}" cy="${y}" r="${r}" fill="#1d2340"/><circle cx="${x + r * 0.35}" cy="${y - r * 0.35}" r="${r * 0.35}" fill="#fff"/>`;
  const flamme = (x, y, s = 1) =>
    `<path d="M${x} ${y - 13 * s}c${5 * s} ${5 * s} ${5 * s} ${10 * s} 0 ${13 * s}c${-5 * s} ${-3 * s} ${-5 * s} ${-8 * s} 0 ${-13 * s}z" fill="#ffb02e"/>` +
    `<path d="M${x} ${y - 7 * s}c${2.4 * s} ${2.5 * s} ${2.4 * s} ${5 * s} 0 ${7 * s}c${-2.4 * s} ${-2 * s} ${-2.4 * s} ${-4.5 * s} 0 ${-7 * s}z" fill="#fff3b0"/>`;
  const etoile = (cx, cy, R, r, n, rot = -90) => {
    let d = '';
    for (let i = 0; i < n * 2; i++) {
      const a = (rot + i * 180 / n) * Math.PI / 180, q = i % 2 ? r : R;
      d += (i ? 'L' : 'M') + (cx + q * Math.cos(a)).toFixed(1) + ' ' + (cy + q * Math.sin(a)).toFixed(1);
    }
    return d + 'z';
  };

  const animaux = {
    renne: svg(`
      <g fill="none" stroke="#8a5a2b" stroke-width="5" stroke-linecap="round" stroke-linejoin="round">
        <path d="M36 38C30 28 26 20 28 8M30 24l-12-6M32 16l-8-8"/><path d="M64 38c6-10 10-18 8-30M70 24l12-6M68 16l8-8"/></g>
      <ellipse cx="22" cy="46" rx="11" ry="6" fill="#a8703a" transform="rotate(-20 22 46)"/>
      <ellipse cx="78" cy="46" rx="11" ry="6" fill="#a8703a" transform="rotate(20 78 46)"/>
      <path d="M50 32c17 0 25 12 25 26 0 18-11 34-25 34S25 76 25 58c0-14 8-26 25-26z" fill="#b97d43"/>
      <ellipse cx="50" cy="76" rx="15" ry="13" fill="#f1dcc0"/>
      <ellipse cx="50" cy="70" rx="7" ry="5" fill="#5a3418"/>
      ${oeil(38, 54, 4)}${oeil(62, 54, 4)}
      <path d="M44 82q6 5 12 0" fill="none" stroke="#5a3418" stroke-width="2.5" stroke-linecap="round"/>`),
    ours: svg(`
      <circle cx="24" cy="30" r="12" fill="#fff"/><circle cx="76" cy="30" r="12" fill="#fff"/>
      <circle cx="24" cy="30" r="6" fill="#cfd9ea"/><circle cx="76" cy="30" r="6" fill="#cfd9ea"/>
      <circle cx="50" cy="56" r="36" fill="#fff"/>
      <ellipse cx="50" cy="68" rx="17" ry="13" fill="#e8eef8"/>
      <ellipse cx="50" cy="62" rx="7" ry="5" fill="#1d2340"/>
      ${oeil(36, 50, 3.6)}${oeil(64, 50, 3.6)}
      <path d="M50 67v5m-7 3q7 5 14 0" fill="none" stroke="#1d2340" stroke-width="2.5" stroke-linecap="round"/>
      <circle cx="28" cy="64" r="5" fill="#ffd0d6" opacity=".7"/><circle cx="72" cy="64" r="5" fill="#ffd0d6" opacity=".7"/>`),
    panda: svg(`
      <circle cx="22" cy="28" r="14" fill="#1d2340"/><circle cx="78" cy="28" r="14" fill="#1d2340"/>
      <circle cx="50" cy="56" r="37" fill="#fff"/>
      <ellipse cx="34" cy="52" rx="10" ry="13" fill="#1d2340" transform="rotate(18 34 52)"/>
      <ellipse cx="66" cy="52" rx="10" ry="13" fill="#1d2340" transform="rotate(-18 66 52)"/>
      <circle cx="35" cy="51" r="4" fill="#fff"/><circle cx="65" cy="51" r="4" fill="#fff"/>
      <circle cx="35.5" cy="51.5" r="2" fill="#1d2340"/><circle cx="64.500" cy="51.5" r="2" fill="#1d2340"/>
      <ellipse cx="50" cy="68" rx="6" ry="4" fill="#1d2340"/>
      <path d="M43 76q7 6 14 0" fill="none" stroke="#1d2340" stroke-width="2.5" stroke-linecap="round"/>
      <path d="M78 96c2-10 0-20-4-26" stroke="#3f9b52" stroke-width="5" fill="none" stroke-linecap="round"/>
      <path d="M76 78c8-6 14-5 18-2-6 4-12 5-18 2z" fill="#58b368"/>`),
    elephant: svg(`
      <path d="M30 36C8 26 2 46 8 62c4 10 14 12 24 6z" fill="#9aa5bd"/><path d="M70 36c22-10 28 10 22 26-4 10-14 12-24 6z" fill="#9aa5bd"/>
      <path d="M28 42c-12-4-14 8-11 16 2 5 7 6 12 3z" fill="#f3b8c2"/><path d="M72 42c12-4 14 8 11 16-2 5-7 6-12 3z" fill="#f3b8c2"/>
      <path d="M50 16c18 0 26 14 26 30 0 12-6 20-14 24v10c0 10-6 16-14 16-6 0-10-3-10-8 0-4 4-6 7-4 1 2 3 3 5 2 2-2 2-6 2-10V70C34 68 24 60 24 46c0-16 8-30 26-30z" fill="#b4bed3"/>
      <path d="M44 74h14M44 81h13M46 88h8" stroke="#8792ac" stroke-width="2.4" stroke-linecap="round"/>
      <path d="M34 66c-4 6-4 12 0 16" fill="none" stroke="#fff8ec" stroke-width="5" stroke-linecap="round"/>
      <path d="M67 66c4 6 4 12 0 16" fill="none" stroke="#fff8ec" stroke-width="5" stroke-linecap="round"/>
      ${oeil(38, 46, 3.6)}${oeil(63, 46, 3.6)}`),
    kangourou: svg(`
      <path d="M20 92C6 90 2 80 6 70c10 10 22 10 34 2z" fill="#c9793b"/>
      <ellipse cx="46" cy="62" rx="20" ry="27" fill="#d98b4a" transform="rotate(14 46 62)"/>
      <path d="M34 80c-4 6-4 12 2 14h26c4 0 4-5 0-6l-14-2c4-6 4-12 0-16z" fill="#c9793b"/>
      <ellipse cx="54" cy="68" rx="11" ry="13" fill="#f6dcc0"/>
      <path d="M46 62q9 6 18 0v8H46z" fill="#d98b4a"/>
      <circle cx="56" cy="58" r="7" fill="#d98b4a"/><path d="M52 52l-2-9 6 6zM60 52l3-9 2 9z" fill="#d98b4a"/>
      <circle cx="54" cy="57" r="1.3" fill="#1d2340"/><circle cx="59" cy="57" r="1.3" fill="#1d2340"/>
      <path d="M58 30c2-8 14-12 22-6 8 6 6 16-2 18l-8 2c-8 2-14-6-12-14z" fill="#d98b4a"/>
      <path d="M62 24l-5-18 12 14zM72 22l6-17 4 18z" fill="#d98b4a"/><path d="M62 21l-3-10 7 8zM74 20l4-10 2 10z" fill="#f3b8a0"/>
      <ellipse cx="82" cy="36" rx="5" ry="4" fill="#5a3418"/>
      ${oeil(71, 30, 3)}
      <path d="M64 50c8 2 12 6 14 10" fill="none" stroke="#c9793b" stroke-width="5" stroke-linecap="round"/>`),
    manchot: svg(`
      <path d="M22 48c-8 8-12 20-10 28 6-4 10-10 12-18z" fill="#1d2340"/><path d="M78 48c8 8 12 20 10 28-6-4-10-10-12-18z" fill="#1d2340"/>
      <path d="M50 6c18 0 28 20 28 46 0 24-10 40-28 40S22 76 22 52C22 26 32 6 50 6z" fill="#1d2340"/>
      <path d="M50 30c13 0 20 12 20 28 0 18-7 30-20 30S30 76 30 58c0-16 7-28 20-28z" fill="#fff"/>
      <path d="M32 40c6-6 12-8 18-8s12 2 18 8c-4-2-10-3-18-3s-14 1-18 3z" fill="#ffc94a"/>
      <path d="M50 26l-8 5 8 6 8-6z" fill="#ff9d2e"/>
      ${oeil(40, 22, 3)}${oeil(60, 22, 3)}
      <ellipse cx="38" cy="92" rx="10" ry="4.5" fill="#ff9d2e"/><ellipse cx="62" cy="92" rx="10" ry="4.5" fill="#ff9d2e"/>`),
    girafe: svg(`
      <path d="M36 100l4-52h22l4 52z" fill="#f5c74c"/>
      <g fill="#b56a2a"><path d="M43 62l8-3 3 8-9 3z"/><path d="M52 76l9-2 1 9-8 2z"/><path d="M40 82l7 1-1 9-7-1z"/><path d="M56 52l5 2-1 8-5-3z"/><path d="M50 92l8 0 0 8-8 0z"/></g>
      <ellipse cx="18" cy="34" rx="11" ry="5.500" fill="#f5c74c" transform="rotate(-24 18 34)"/><ellipse cx="82" cy="34" rx="11" ry="5.5" fill="#f5c74c" transform="rotate(24 82 34)"/>
      <path d="M38 22V8M62 22V8" stroke="#f5c74c" stroke-width="5" stroke-linecap="round"/><circle cx="38" cy="7" r="5" fill="#8a4d1c"/><circle cx="62" cy="7" r="5" fill="#8a4d1c"/>
      <path d="M50 16c16 0 24 12 22 26-1 9-5 18-9 22-3 3-8 4-13 4s-10-1-13-4c-4-4-8-13-9-22-2-14 6-26 22-26z" fill="#f5c74c"/>
      <ellipse cx="50" cy="56" rx="15" ry="11" fill="#fbe6b0"/>
      <ellipse cx="44" cy="54" rx="2" ry="3" fill="#8a4d1c"/><ellipse cx="56" cy="54" rx="2" ry="3" fill="#8a4d1c"/>
      <path d="M44 61q6 4 12 0" fill="none" stroke="#8a4d1c" stroke-width="2.4" stroke-linecap="round"/>
      ${oeil(37, 36, 3.8)}${oeil(63, 36, 3.8)}
      <path d="M46 20l5-3 4 4-5 3z" fill="#b56a2a"/>`),
    ara: svg(`
      <path d="M40 66C30 80 26 90 28 100l10-14 2 14 8-18z" fill="#2f6fd0"/><path d="M44 70c-4 12-4 20-2 28l8-22z" fill="#ffd23f"/>
      <path d="M50 18c18 0 28 14 26 32-2 18-14 30-28 30S26 68 28 48c1-16 8-30 22-30z" fill="#e23b3b"/>
      <path d="M60 44c12 4 18 16 14 30-8-2-16-8-20-18z" fill="#ffd23f"/><path d="M64 54c8 4 11 12 9 20-6-2-11-7-13-14z" fill="#2f6fd0"/>
      <path d="M34 26c8-4 16-2 20 4 2 6 0 12-6 14-8 2-16-2-18-8-1-4 1-8 4-10z" fill="#fff"/>
      ${oeil(44, 32, 3.6)}
      <path d="M32 28c-10-2-18 4-18 14 0 6 4 10 8 12 0-6 4-10 10-10 4-4 4-12 0-16z" fill="#2b2b3a"/>
      <path d="M20 38c-2 6 0 12 4 16 0-5 2-8 6-9z" fill="#44445a"/>
      <path d="M38 84l-2 10M52 84l2 10" stroke="#5a5a6e" stroke-width="3.5" stroke-linecap="round"/>
      <path d="M22 94h60" stroke="#8a5a2b" stroke-width="6" stroke-linecap="round"/>`),
    maison: svg(`
      <path d="M14 50L50 16l36 34v40H14z" fill="#fff3dc"/><path d="M6 52L50 10l44 42-7 7-37-35-37 35z" fill="#d8443a"/>
      <path d="M6 52L50 10l44 42" fill="none" stroke="#fff" stroke-width="5" stroke-linecap="round" stroke-linejoin="round" opacity=".9"/>
      <rect x="42" y="60" width="18" height="30" rx="3" fill="#8a5a2b"/><circle cx="56" cy="76" r="1.8" fill="#f6c85f"/>
      <rect x="22" y="56" width="14" height="14" rx="2" fill="#ffd97a"/><rect x="66" y="56" width="14" height="14" rx="2" fill="#ffd97a"/>
      <circle cx="51" cy="46" r="7" fill="#2f9e6e"/><circle cx="51" cy="46" r="3" fill="#fff3dc"/><circle cx="51" cy="52.5" r="2" fill="#d8443a"/>
      <rect x="68" y="18" width="10" height="18" fill="#b5533b"/><rect x="66" y="14" width="14" height="6" rx="2" fill="#fff"/>`),
  };

  const objets = {
    grelot: svg(`
      <path d="M38 22c-10-12 6-20 12-8 6-12 22-4 12 8" fill="none" stroke="#d8443a" stroke-width="6" stroke-linecap="round"/>
      <circle cx="50" cy="58" r="30" fill="#f6c85f"/><path d="M26 44c6-10 16-16 26-16" fill="none" stroke="#fff" stroke-width="5" stroke-linecap="round" opacity=".7"/>
      <path d="M22 60h56" stroke="#c9952b" stroke-width="4"/><circle cx="50" cy="70" r="5" fill="#7a5410"/><path d="M50 70v18" stroke="#7a5410" stroke-width="4" stroke-linecap="round"/>
      <rect x="44" y="24" width="12" height="8" rx="3" fill="#c9952b"/>`),
    flocon: svg(`
      <g stroke="#bfe6ff" stroke-width="6" stroke-linecap="round" fill="none">
        <path d="M50 10v80M15.400 30l69.200 40M15.400 70l69.200-40"/>
        <path d="M40 18l10 10 10-10M40 82l10-10 10 10M18 44l14-4-4-14M82 56l-14 4 4 14M18 56l14 4-4 14M82 44l-14-4 4-14"/></g>
      <circle cx="50" cy="50" r="7" fill="#fff"/>`),
    lanterne: svg(`
      <path d="M50 4v12" stroke="#7a5410" stroke-width="3"/><rect x="36" y="14" width="28" height="8" rx="3" fill="#f6c85f"/>
      <ellipse cx="50" cy="48" rx="32" ry="27" fill="#e23b3b"/>
      <g fill="none" stroke="#b72222" stroke-width="2.5"><ellipse cx="50" cy="48" rx="20" ry="27"/><ellipse cx="50" cy="48" rx="8" ry="27"/></g>
      <path d="M26 36c4-8 10-12 18-14" fill="none" stroke="#fff" stroke-width="4" stroke-linecap="round" opacity=".5"/>
      <rect x="36" y="74" width="28" height="8" rx="3" fill="#f6c85f"/>
      <path d="M42 82v14M50 82v16M58 82v14" stroke="#f6c85f" stroke-width="3" stroke-linecap="round"/>`),
    diya: svg(`
      ${flamme(50, 46, 2.300)}
      <path d="M10 54c0 22 18 34 40 34s40-12 40-34c-12 6-26 8-40 8s-28-2-40-8z" fill="#c9652b"/>
      <ellipse cx="50" cy="55" rx="40" ry="9" fill="#f0a04b"/><ellipse cx="50" cy="55" rx="30" ry="5" fill="#ffd97a"/>
      <g fill="#ffd97a"><circle cx="30" cy="74" r="2.500"/><circle cx="42" cy="78" r="2.5"/><circle cx="58" cy="78" r="2.5"/><circle cx="70" cy="74" r="2.5"/></g>`),
    coquillage: svg(`
      <path d="M50 88C20 84 6 60 12 38 18 20 34 12 50 12s32 8 38 26c6 22-8 46-38 50z" fill="#ffc9a8"/>
      <g fill="none" stroke="#e8926a" stroke-width="3.500" stroke-linecap="round"><path d="M50 86V16M50 86L30 20M50 86L70 20M50 86L16 36M50 86L84 36"/></g>
      <path d="M36 84h28l6 10H30z" fill="#f2a67e"/>
      <path d="M24 30c6-8 14-11 22-12" fill="none" stroke="#fff" stroke-width="4" stroke-linecap="round" opacity=".6"/>`),
    iceberg: svg(`
      <path d="M0 66h100v34H0z" fill="#2a6fb0"/>
      <path d="M18 66l14-40 12 14 10-28 16 30 8-8 8 32z" fill="#e9f6ff"/>
      <path d="M54 12l-10 28 8 26h18z" fill="#bfe1f7"/>
      <path d="M22 66l8 24h34l16-24z" fill="#7fc0e8" opacity=".75"/>
      <path d="M0 66q8-5 16 0t16 0 16 0 16 0 16 0 16 0 4 0" fill="none" stroke="#fff" stroke-width="3" opacity=".8"/>`),
    acacia: svg(`
      <circle cx="74" cy="30" r="15" fill="#ffb347"/>
      <path d="M0 86h100v14H0z" fill="#e2b866"/>
      <path d="M48 88c2-18 0-30-6-40M50 60c4-8 12-12 20-14M46 56c-6-6-14-8-22-8" fill="none" stroke="#6b4423" stroke-width="5" stroke-linecap="round"/>
      <path d="M10 44c6-12 22-16 38-14 14-6 34-2 42 10 4 8-10 8-20 6-10 6-24 4-30 0-10 4-34 6-30-2z" fill="#3f9b52"/>
      <path d="M22 40c8-6 18-7 26-5" fill="none" stroke="#6fca7f" stroke-width="4" stroke-linecap="round"/>`),
    plume: svg(`
      <path d="M22 92C20 50 40 14 74 6c12 22 2 62-40 80z" fill="#e23b3b"/>
      <path d="M30 84C34 52 48 26 72 10c4 14 0 30-8 44z" fill="#ffd23f"/><path d="M34 82c8-22 18-38 34-52 0 12-4 24-12 34z" fill="#2f6fd0"/>
      <path d="M16 96C28 64 46 34 72 8" fill="none" stroke="#fff8ec" stroke-width="3.500" stroke-linecap="round"/>`),
    calendrier: svg(`
      <rect x="8" y="14" width="84" height="78" rx="8" fill="#2f9e6e"/><path d="M8 30h84" stroke="#fff" stroke-width="3" stroke-dasharray="2 6" stroke-linecap="round"/>
      <path d="${etoile(50, 21, 7, 3, 5)}" fill="#f6c85f"/>
      <g fill="#fff8ec"><rect x="16" y="38" width="20" height="20" rx="3"/><rect x="40" y="38" width="20" height="20" rx="3"/><rect x="64" y="38" width="20" height="20" rx="3"/>
        <rect x="16" y="64" width="20" height="20" rx="3"/><rect x="64" y="64" width="20" height="20" rx="3"/></g>
      <rect x="40" y="64" width="20" height="20" rx="3" fill="#7a2f1c"/><path d="M40 64l-9 4v20l9-4z" fill="#f6c85f"/>
      <path d="${etoile(50, 74, 7, 3, 5)}" fill="#ffd97a"/>
      <g font-family="Baloo 2,sans-serif" font-weight="800" font-size="13" fill="#d8443a" text-anchor="middle"><text x="26" y="53">1</text><text x="50" y="53">2</text><text x="74" y="53">3</text><text x="26" y="79">4</text><text x="74" y="79">6</text></g>`),
    couronne: svg(`
      ${[18, 34, 50, 66, 82].map((x, i) => `<rect x="${x - 4}" y="${[36, 28, 24, 28, 36][i]}" width="8" height="${[34, 40, 44, 40, 34][i]}" rx="2" fill="#fff8ec"/>${flamme(x, [35, 27, 23, 27, 35][i], 1.1)}`).join('')}
      <path d="M6 72c0-10 20-16 44-16s44 6 44 16-20 18-44 18S6 82 6 72z" fill="#2f9e6e"/>
      <g fill="#1f7a52"><ellipse cx="20" cy="70" rx="8" ry="4" transform="rotate(-30 20 70)"/><ellipse cx="38" cy="76" rx="8" ry="4" transform="rotate(20 38 76)"/><ellipse cx="60" cy="76" rx="8" ry="4" transform="rotate(-20 60 76)"/><ellipse cx="80" cy="70" rx="8" ry="4" transform="rotate(30 80 70)"/></g>
      <g fill="#d8443a"><circle cx="28" cy="80" r="3"/><circle cx="50" cy="84" r="3"/><circle cx="72" cy="80" r="3"/></g>`),
    fanous: svg(`
      <circle cx="50" cy="8" r="5" fill="none" stroke="#c9952b" stroke-width="3"/>
      <path d="M36 28l14-16 14 16z" fill="#c9952b"/><rect x="30" y="28" width="40" height="7" rx="2" fill="#f6c85f"/>
      <path d="M32 35h36l8 36H24z" fill="#f6c85f"/>
      <path d="M36 39h8l-3 28h-11z" fill="#e23b3b"/><path d="M46 39h8l2 28H44z" fill="#2f9e6e"/><path d="M56 39h8l6 28H59z" fill="#2f6fd0"/>
      <circle cx="50" cy="56" r="9" fill="#fff3b0" opacity=".85"/><circle cx="50" cy="56" r="4" fill="#fff"/>
      <rect x="22" y="71" width="56" height="8" rx="2" fill="#c9952b"/><path d="M30 79h40l-6 13H36z" fill="#f6c85f"/>`),
    crosse: svg(`
      <path d="M78 8L34 74c-4 6-12 8-18 4s-6-12 0-16" fill="none" stroke="#8a5a2b" stroke-width="9" stroke-linecap="round" stroke-linejoin="round"/>
      <path d="M76 12L40 66" stroke="#b97d43" stroke-width="3" stroke-linecap="round"/>
      <path d="M62 30l8 5M52 45l8 5" stroke="#f6c85f" stroke-width="4" stroke-linecap="round"/>
      <circle cx="68" cy="80" r="12" fill="#c9652b"/><path d="M60 74c4-3 8-4 12-2" fill="none" stroke="#f0a04b" stroke-width="3" stroke-linecap="round"/>
      <path d="M10 94h80" stroke="#3f9b52" stroke-width="5" stroke-linecap="round" opacity=".7"/>`),
    enveloppe: svg(`
      <rect x="20" y="6" width="60" height="88" rx="6" fill="#e23b3b"/><path d="M20 26q30 20 60 0V12a6 6 0 0 0-6-6H26a6 6 0 0 0-6 6z" fill="#c62828"/>
      <circle cx="50" cy="30" r="8" fill="#f6c85f"/><rect x="47" y="27" width="6" height="6" fill="#c62828"/>
      <path d="${etoile(50, 64, 15, 6.500, 5)}" fill="#f6c85f"/>
      <path d="M28 86h44" stroke="#f6c85f" stroke-width="3" stroke-linecap="round" stroke-dasharray="1 7"/>`),
    cloche: svg(`
      <path d="M8 12h84" stroke="#7a2f1c" stroke-width="8" stroke-linecap="round"/><path d="M44 12c0 6 12 6 12 0" fill="none" stroke="#f6c85f" stroke-width="4"/>
      <path d="M30 26c0-6 8-8 20-8s20 2 20 8l4 54H26z" fill="#4f8f7b"/><path d="M26 80h48v8H26z" fill="#3b7462"/>
      <path d="M30 40h40M28 62h44" stroke="#3b7462" stroke-width="3"/>
      <g fill="#8fc7b3"><circle cx="38" cy="32" r="2"/><circle cx="46" cy="32" r="2"/><circle cx="54" cy="32" r="2"/><circle cx="62" cy="32" r="2"/></g>
      <circle cx="50" cy="72" r="5" fill="#8fc7b3"/>
      <path d="M78 66h18" stroke="#8a5a2b" stroke-width="8" stroke-linecap="round"/><path d="M86 12v50" stroke="#c9952b" stroke-width="2"/>
      <path d="M36 28c-2 14-3 30-4 46" fill="none" stroke="#fff" stroke-width="3" stroke-linecap="round" opacity=".35"/>`),
    parol: svg(`
      <circle cx="50" cy="44" r="38" fill="none" stroke="#f6c85f" stroke-width="4"/>
      <path d="${etoile(50, 44, 38, 15, 5)}" fill="#e23b3b"/><path d="${etoile(50, 44, 24, 9.500, 5)}" fill="#ffd23f"/>
      <circle cx="50" cy="44" r="6" fill="#fff"/>
      <g stroke-width="3.500" stroke-linecap="round"><path d="M28 76l-3 20" stroke="#2f9e6e"/><path d="M22 77l-7 16" stroke="#f6c85f"/><path d="M72 76l3 20" stroke="#2f9e6e"/><path d="M78 77l7 16" stroke="#f6c85f"/></g>`),
    pinata: svg(`
      <path d="M50 0v10" stroke="#7a5410" stroke-width="3"/>
      ${[0, 1, 2, 3, 4, 5, 6].map(i => { const a = (-90 + i * 360 / 7) * Math.PI / 180, b = a + 0.42, c = a - 0.42, cx = 50, cy = 52;
        const p = (r, t) => (cx + r * Math.cos(t)).toFixed(1) + ' ' + (cy + r * Math.sin(t)).toFixed(1);
        return `<path d="M${p(22, c)}L${p(44, a)}L${p(22, b)}z" fill="${['#e23b3b', '#ffd23f', '#2f9e6e', '#2f6fd0', '#ff8f3f', '#b455c8', '#19b5b0'][i]}"/><circle cx="${p(46, a).split(' ')[0]}" cy="${p(46, a).split(' ')[1]}" r="3" fill="#fff8ec"/>`; }).join('')}
      <circle cx="50" cy="52" r="24" fill="#ff5fa2"/>
      <path d="M28 46q22 10 44 0M27 56q23 10 46 0" fill="none" stroke="#ffd23f" stroke-width="4" stroke-dasharray="3 3"/>
      <path d="M30 64q20 10 40 0" fill="none" stroke="#19b5b0" stroke-width="4" stroke-dasharray="3 3"/>`),
    feu: svg(`
      <rect width="100" height="100" rx="10" fill="#14245a"/>
      ${[[36, 38, 26, '#ffd23f'], [70, 56, 18, '#ff5fa2'], [28, 74, 12, '#7fe3ff']].map(([x, y, r, c]) =>
        `<g stroke="${c}" stroke-width="3" stroke-linecap="round">${Array.from({ length: 12 }, (_, i) => { const a = i * Math.PI / 6;
          return `<path d="M${(x + r * .35 * Math.cos(a)).toFixed(1)} ${(y + r * .35 * Math.sin(a)).toFixed(1)}L${(x + r * Math.cos(a)).toFixed(1)} ${(y + r * Math.sin(a)).toFixed(1)}"/>`; }).join('')}</g><circle cx="${x}" cy="${y}" r="3" fill="#fff"/>`).join('')}
      <path d="M0 92q25-8 50 0t50 0v8H0z" fill="#fbe6b0"/>`),
    lettre: svg(`
      <rect x="6" y="22" width="88" height="60" rx="6" fill="#fff8ec"/>
      <path d="M6 28l44 32 44-32" fill="none" stroke="#d9c9a8" stroke-width="3"/>
      <rect x="6" y="22" width="88" height="60" rx="6" fill="none" stroke="#d8443a" stroke-width="5" stroke-dasharray="9 9"/>
      <rect x="6" y="22" width="88" height="60" rx="6" fill="none" stroke="#2f6fd0" stroke-width="5" stroke-dasharray="9 9" stroke-dashoffset="9"/>
      <rect x="68" y="30" width="18" height="22" rx="2" fill="#2f9e6e"/><path d="${etoile(77, 41, 6, 2.6, 5)}" fill="#f6c85f"/>
      <path d="M50 74c-10-7-14-12-14-17a7 7 0 0 1 14-3 7 7 0 0 1 14 3c0 5-4 10-14 17z" fill="#d8443a"/>`),
    // le grand tour (grands.js)
    chaussure: svg(`
      <path d="M12 20h76v60H12z" fill="#7fb6ff"/><path d="M50 20v60M12 46h76" stroke="#fff" stroke-width="5"/><path d="M8 80h84v9H8z" fill="#8a5a2b"/>
      <path d="M34 42h22v18c4 6 22 5 22 14v7H34z" fill="#d8443a"/><path d="M32 38h26v9H32z" fill="#fff"/><path d="M34 76h44v6H34z" fill="#7a2a22"/>
      <rect x="38" y="24" width="13" height="16" rx="2" fill="#f6c85f"/><path d="M44.5 24v14M38 31h13" stroke="#2f9e6e" stroke-width="3"/>`),
    tajine: svg(`
      <path d="M50 16c6 0 7 7 3 10 4 14 14 26 29 34H18c15-8 25-20 29-34-4-3-3-10 3-10z" fill="#e2783b"/><path d="M27 54c8-5 14-10 18-17M73 54c-8-5-14-10-18-17" stroke="#ffe0b8" stroke-width="3" fill="none" stroke-linecap="round"/>
      <path d="M12 60h76c0 14-14 22-38 22S12 74 12 60z" fill="#c25a26"/><path d="M22 68l6 6 6-6 6 6 6-6 6 6 6-6 6 6 6-6 6 6" stroke="#ffe0b8" stroke-width="3" fill="none" stroke-linejoin="round"/>`),
    bol: svg(`
      <path d="M18 50c4-22 60-22 64 0z" fill="#e8582c"/><g fill="#ffd9a0"><circle cx="36" cy="42" r="3"/><circle cx="50" cy="37" r="3"/><circle cx="63" cy="43" r="3"/><circle cx="44" cy="46" r="3"/><circle cx="57" cy="47" r="3"/></g><path d="M47 33c-2-8 4-12 10-12 0 7-4 11-10 12z" fill="#2f9e6e"/>
      <path d="M12 50h76c0 20-15 34-38 34S12 70 12 50z" fill="#2f86d1"/><path d="M17 61h66" stroke="#fff" stroke-width="4" stroke-dasharray="7 6"/>`),
    litchi: svg(`
      <path d="M50 12c-4 10-14 18-18 30M50 12c4 10 14 18 18 30M50 12v40" stroke="#7a5410" stroke-width="4" fill="none"/><path d="M50 14c10-10 26-8 32 2-12 6-24 6-32-2z" fill="#2f9e6e"/>
      <circle cx="31" cy="54" r="17" fill="#d8443a"/><circle cx="69" cy="54" r="17" fill="#e2566a"/><circle cx="50" cy="72" r="17" fill="#c9304a"/>
      <g fill="#fff" opacity=".45"><circle cx="26" cy="48" r="2.5"/><circle cx="35" cy="47" r="2.5"/><circle cx="64" cy="48" r="2.5"/><circle cx="73" cy="47" r="2.5"/><circle cx="45" cy="66" r="2.5"/><circle cx="54" cy="66" r="2.5"/><circle cx="50" cy="75" r="2.5"/></g>`),
    fleurs: svg(`
      <path d="M20 20c0 40 12 62 30 62s30-22 30-62" stroke="#2f9e6e" stroke-width="4" fill="none"/>
      <g fill="#f6931f"><circle cx="20" cy="22" r="9"/><circle cx="23" cy="42" r="9"/><circle cx="31" cy="61" r="9"/><circle cx="69" cy="61" r="9"/><circle cx="77" cy="42" r="9"/><circle cx="80" cy="22" r="9"/></g><circle cx="50" cy="78" r="14" fill="#ffd23f"/><circle cx="50" cy="78" r="6" fill="#d8443a"/>
      <g fill="#ffd23f"><circle cx="20" cy="22" r="4"/><circle cx="23" cy="42" r="4"/><circle cx="31" cy="61" r="4"/><circle cx="69" cy="61" r="4"/><circle cx="77" cy="42" r="4"/><circle cx="80" cy="22" r="4"/></g>`),
    soupe: svg(`
      <path d="M36 28c-6-7 6-9 0-17M50 28c-6-7 6-9 0-17M64 28c-6-7 6-9 0-17" stroke="#b9bcc8" stroke-width="4" fill="none" stroke-linecap="round"/><ellipse cx="50" cy="46" rx="38" ry="12" fill="#ffe9b8"/>
      <g fill="#fff" stroke="#d9c9a0" stroke-width="2"><ellipse cx="36" cy="44" rx="8" ry="4"/><ellipse cx="54" cy="42" rx="8" ry="4"/><ellipse cx="64" cy="49" rx="8" ry="4"/><ellipse cx="46" cy="51" rx="8" ry="4"/></g>
      <path d="M12 46c0 26 16 38 38 38s38-12 38-38c-4 8-20 12-38 12s-34-4-38-12z" fill="#3a3f63"/><path d="M36 84h28v6H36z" fill="#2a2e4c"/>`),
    lune: svg(`
      <path d="M60 14a32 32 0 1 0 20 46 27 27 0 0 1-20-46z" fill="#ffe08a"/><path d="M10 88c8-14 20-14 28-4 8-16 30-16 36 0 6-6 14-4 18 4z" fill="#2f9e6e"/>
      <path d="${etoile(80, 24, 7, 3, 5)}" fill="#fff"/><path d="${etoile(20, 24, 5, 2.2, 5)}" fill="#fff"/><path d="${etoile(68, 42, 5, 2.2, 5)}" fill="#fff"/>`),
    fleur: svg(`
      <path d="M50 92V54M50 78c-12-2-20-8-24-18 12 0 20 6 24 18zM50 82c12-2 20-8 24-18-12 0-20 6-24 18z" fill="#2f9e6e" stroke="#2f7a50" stroke-width="3"/>
      <g stroke="#d8443a" stroke-width="4" stroke-linecap="round"><path d="M50 54V14M50 54L32 18M50 54L68 18M50 54L18 30M50 54L82 30M50 54L12 46M50 54L88 46"/></g>
      <g fill="#ffd23f"><circle cx="50" cy="13" r="4"/><circle cx="31" cy="17" r="4"/><circle cx="69" cy="17" r="4"/><circle cx="17" cy="29" r="4"/><circle cx="83" cy="29" r="4"/><circle cx="12" cy="46" r="4"/><circle cx="88" cy="46" r="4"/></g>`),
    bonhomme: svg(`
      <path d="M38 62l-6 28h14l4-20 4 20h14l-6-28z" fill="#2f86d1"/><path d="M34 40h32l4 28H30z" fill="#d8443a"/><path d="M34 42L14 58M66 42l20 16" stroke="#d8443a" stroke-width="9" stroke-linecap="round"/>
      <circle cx="50" cy="28" r="14" fill="#ffe0b8"/><path d="M30 20h40L62 6H38z" fill="#7a5410"/><circle cx="45" cy="27" r="2.5" fill="#1d2340"/><circle cx="55" cy="27" r="2.5" fill="#1d2340"/><path d="M44 34q6 5 12 0" stroke="#1d2340" stroke-width="2.5" fill="none" stroke-linecap="round"/><path d="M50 42v24" stroke="#ffd23f" stroke-width="4" stroke-dasharray="4 5"/>`),
    boule: svg(`
      <path d="M50 6v84" stroke="#b9bcc8" stroke-width="5" stroke-linecap="round"/><circle cx="50" cy="44" r="25" fill="#7fe3ff"/><path d="M27 36l23-14 23 14M27 52l23 14 23-14M26 44h48M50 20v48M36 24v40M64 24v40" stroke="#fff" stroke-width="2.5" fill="none"/>
      <path d="${etoile(16, 22, 7, 3, 5)}" fill="#ffd23f"/><path d="${etoile(84, 22, 7, 3, 5)}" fill="#ff8fd0"/><path d="${etoile(18, 70, 6, 2.6, 5)}" fill="#ff8fd0"/><path d="${etoile(82, 70, 6, 2.6, 5)}" fill="#ffd23f"/>`),
    etoile: svg(`
      <path d="M12 10h76v80H12z" fill="#33418a" stroke="#8a5a2b" stroke-width="6"/><circle cx="50" cy="50" r="30" fill="#ffb35c" opacity=".4"/><path d="${etoile(50, 50, 31, 13, 5)}" fill="#ff8a2a"/><path d="${etoile(50, 50, 17, 7, 5)}" fill="#ffd98a"/>`),
    sapin: svg(`
      <rect x="44" y="80" width="12" height="14" fill="#8a5a2b"/>
      <path d="M50 14l22 28H60l18 22H64l18 20H18l18-20H22l18-22H28z" fill="#2f9e6e"/>
      <path d="${etoile(50, 13, 10, 4.2, 5)}" fill="#f6c85f"/>
      <g><circle cx="44" cy="40" r="3.500" fill="#d8443a"/><circle cx="58" cy="52" r="3.5" fill="#f6c85f"/><circle cx="40" cy="62" r="3.5" fill="#7fe3ff"/><circle cx="62" cy="72" r="3.5" fill="#d8443a"/><circle cx="34" cy="76" r="3.5" fill="#f6c85f"/><circle cx="52" cy="70" r="3.5" fill="#fff"/></g>`),
  };

  const vehicules = {
    ballon: svg(`
      <path d="M50 4c24 0 38 16 38 36 0 18-14 32-28 44H40C26 72 12 58 12 40 12 20 26 4 50 4z" fill="#d8443a"/>
      <path d="M50 4c10 0 16 16 16 36 0 18-5 32-10 44h-12c-5-12-10-26-10-44C34 20 40 4 50 4z" fill="#fff8ec"/>
      <path d="M50 4c3 0 5 16 5 36 0 18-2 32-3 44h-4c-1-12-3-26-3-44 0-20 2-36 5-36z" fill="#2f9e6e"/>
      <path d="M13 34q37 12 74 0v8q-37 12-74 0z" fill="#f6c85f"/>
      <path d="M22 22c4-8 10-12 16-14" fill="none" stroke="#fff" stroke-width="4" stroke-linecap="round" opacity=".5"/>
      <path d="M40 84l2 14M60 84l-2 14" stroke="#7a5410" stroke-width="2.500"/>
      <rect x="38" y="96" width="24" height="18" rx="5" fill="#b97d43"/><path d="M38 102h24M38 108h24" stroke="#8a5a2b" stroke-width="2"/>
      <rect x="36" y="94" width="28" height="5" rx="2.500" fill="#8a5a2b"/>`, '0 0 100 118'),
    traineau: svg(`
      <path d="M40 30c0-12 10-20 22-20s20 8 18 22l-4 22H40z" fill="#8a5a2b"/><path d="M48 24c4-8 16-10 24-4" fill="none" stroke="#b97d43" stroke-width="4" stroke-linecap="round"/>
      <rect x="56" y="34" width="18" height="16" rx="3" fill="#2f6fd0"/><path d="M65 34v16M56 42h18" stroke="#f6c85f" stroke-width="3"/>
      <rect x="40" y="38" width="14" height="14" rx="3" fill="#2f9e6e"/><path d="M47 38v14M40 45h14" stroke="#fff8ec" stroke-width="3"/>
      <path d="M8 26c-6 10-2 24 8 28l6 2h70c8 0 12-10 8-18l-6 8H34c-10 0-18-8-20-20z" fill="#d8443a"/>
      <path d="M14 56h76" stroke="#f6c85f" stroke-width="4" stroke-linecap="round"/>
      <path d="M30 60v12M76 60v12" stroke="#c9952b" stroke-width="4"/>
      <path d="M10 74h84c8 0 10-10 4-14" fill="none" stroke="#f6c85f" stroke-width="6" stroke-linecap="round"/>
      <path d="M8 26c-2-6 2-10 6-8" fill="none" stroke="#f6c85f" stroke-width="4" stroke-linecap="round"/>`, '0 -6 110 92'),
  };

  const divers = {
    hautParleur: svg(`<path d="M18 38h16l22-18v60L34 62H18z" fill="currentColor"/><path d="M66 34c8 8 8 24 0 32M76 24c14 14 14 38 0 52" fill="none" stroke="currentColor" stroke-width="7" stroke-linecap="round"/>`),
    muet: svg(`<path d="M18 38h16l22-18v60L34 62H18z" fill="currentColor"/><path d="M68 38l20 24M88 38L68 62" fill="none" stroke="currentColor" stroke-width="7" stroke-linecap="round"/>`),
    album: svg(`<rect x="14" y="12" width="72" height="78" rx="8" fill="currentColor"/><rect x="26" y="26" width="48" height="34" rx="3" fill="#fff8ec"/><path d="${etoile(50, 43, 12, 5, 5)}" fill="#f6c85f"/><path d="M28 72h44M28 80h28" stroke="#fff8ec" stroke-width="5" stroke-linecap="round"/>`),
    fleche: svg(`<path d="M50 6l34 40H62v46H38V46H16z" fill="#f6c85f" stroke="#1d2340" stroke-width="5" stroke-linejoin="round"/>`),
    aide: svg(`<circle cx="50" cy="50" r="44" fill="currentColor"/><circle cx="50" cy="50" r="22" fill="none" stroke="#fff8ec" stroke-width="8"/><circle cx="50" cy="50" r="7" fill="#fff8ec"/><path d="M50 6v18M50 76v18M6 50h18M76 50h18" stroke="#fff8ec" stroke-width="7" stroke-linecap="round"/>`),
    boussole: `<svg viewBox="0 0 120 120" xmlns="http://www.w3.org/2000/svg" aria-hidden="true">
      <circle cx="60" cy="60" r="56" fill="#fff" stroke="#1d2340" stroke-width="4"/><circle cx="60" cy="60" r="46" fill="none" stroke="#f6c85f" stroke-width="3" stroke-dasharray="2 7"/>
      <g font-family="Baloo 2,sans-serif" font-weight="800" font-size="17" fill="#1d2340" text-anchor="middle"><text x="60" y="24">N</text><text x="60" y="108">S</text><text x="102" y="66">E</text><text x="18" y="66">O</text></g>
      <g class="aiguille"><path d="M60 22l11 38H49z" fill="#d8443a"/><path d="M60 98l11-38H49z" fill="#c9d2e8"/><circle cx="60" cy="60" r="6" fill="#1d2340"/></g></svg>`,
    globe: svg(`<circle cx="50" cy="50" r="42" fill="#2a6fb0"/><path d="M28 28c8-6 18-4 22 2s-2 12-8 14-4 10-10 10-12-8-10-16 2-8 6-10zM60 50c8-4 18 0 20 8s-6 18-12 18-12-8-12-14 0-10 4-12z" fill="#8fd08a"/><circle cx="50" cy="50" r="42" fill="none" stroke="#fff" stroke-width="4" opacity=".6"/>`),
    vague: svg(`<rect width="100" height="100" rx="50" fill="#2a6fb0"/><path d="M10 44q10-10 20 0t20 0 20 0 20 0M10 64q10-10 20 0t20 0 20 0 20 0" fill="none" stroke="#fff" stroke-width="6" stroke-linecap="round"/>`),
  };

  return { animaux, objets, vehicules, divers, etoile };
})();
