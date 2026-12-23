/* Les gardiens de la planète : tous les dessins (SVG écrits à la main, aucun fichier image).
 * G.d(nom) : un objet dans une case de 100 x 100. G.ville() : la ville. G.maison(), G.plage(), G.jardin() : les scènes. */
(function () {
  'use strict';

  var O = {};   // les objets, case 0 0 100 100

  /* ---------- Déchets ---------- */
  O.bouteilleVerre = '<path d="M43 10h14v18c0 6 9 10 9 22v38a5 5 0 0 1-5 5H39a5 5 0 0 1-5-5V50c0-12 9-16 9-22Z" fill="#4fa86b"/><rect x="41" y="6" width="18" height="8" rx="3" fill="#2f7d4b"/><rect x="34" y="56" width="32" height="18" fill="#f5ecd0"/><path d="M40 62h20M40 68h12" stroke="#c9b98c" stroke-width="2.5" stroke-linecap="round"/><path d="M40 36c-2 4-2 8-2 12" stroke="#c6f0d2" stroke-width="4" stroke-linecap="round" fill="none"/>';
  O.bocal = '<rect x="27" y="26" width="46" height="64" rx="11" fill="#bfe6ee"/><rect x="30" y="14" width="40" height="14" rx="4" fill="#9fd3de"/><path d="M30 19h40M30 24h40" stroke="#7fbccb" stroke-width="2"/><path d="M36 38v34" stroke="#fff" stroke-width="5" stroke-linecap="round" opacity=".8"/><path d="M27 70c14 6 32 6 46 0v9a11 11 0 0 1-11 11H38a11 11 0 0 1-11-11Z" fill="#9fd3de" opacity=".7"/>';
  O.journal = '<rect x="13" y="22" width="74" height="58" rx="4" fill="#f4f0e4" stroke="#bdb6a3" stroke-width="2.5"/><rect x="21" y="30" width="58" height="9" rx="1" fill="#4c4a44"/><rect x="21" y="45" width="24" height="27" fill="#9fb4c4"/><path d="M51 47h28M51 54h28M51 61h28M51 68h18" stroke="#8f8a7c" stroke-width="3" stroke-linecap="round"/>';
  O.carton = '<path d="M14 38 50 25l36 13v38L50 91 14 76Z" fill="#c9995c"/><path d="M50 51v40L14 76V38Z" fill="#b98748"/><path d="M14 38l36 13 36-13" fill="none" stroke="#9c7140" stroke-width="3" stroke-linejoin="round"/><path d="M32 31.5 68 44.5" stroke="#ecd8ae" stroke-width="7"/><path d="M62 70l12-4.5v9L62 79Z" fill="#ecd8ae"/>';
  O.bouteillePlastique = '<path d="M42 14h16v10c0 5 10 8 10 18v44a6 6 0 0 1-6 6H38a6 6 0 0 1-6-6V42c0-10 10-13 10-18Z" fill="#a9dcf2"/><rect x="40" y="6" width="20" height="10" rx="3" fill="#3f78c4"/><rect x="32" y="50" width="36" height="17" fill="#3f9ad4"/><circle cx="50" cy="58.5" r="5" fill="#fff"/><path d="M32 75h36M32 83h36" stroke="#7cc3e6" stroke-width="2.5"/><path d="M39 44c0-4 2-7 5-9" stroke="#fff" stroke-width="3.5" stroke-linecap="round" fill="none"/>';
  O.conserve = '<path d="M26 22h48v60c0 5-48 5-48 0Z" fill="#b8c0c8"/><rect x="26" y="36" width="48" height="32" fill="#e2574c"/><circle cx="50" cy="52" r="10" fill="#f6d55c"/><path d="M45 52c2-5 8-5 10 0" stroke="#5b9a48" stroke-width="3" fill="none" stroke-linecap="round"/><ellipse cx="50" cy="22" rx="24" ry="7" fill="#dfe5ea"/><ellipse cx="50" cy="22" rx="17" ry="4" fill="none" stroke="#aab3bc" stroke-width="2"/><path d="M26 74c0 5 48 5 48 0M26 30c0 5 48 5 48 0" fill="none" stroke="#98a2ac" stroke-width="2"/>';
  O.brique = '<path d="M30 32 50 14l20 18v54a4 4 0 0 1-4 4H34a4 4 0 0 1-4-4Z" fill="#f6f6f0"/><path d="M30 32h40M50 14v18" stroke="#cfcfc2" stroke-width="2.5"/><rect x="30" y="48" width="40" height="24" fill="#4fa3dc"/><path d="M50 53c4 5 6 7 6 10a6 6 0 0 1-12 0c0-3 2-5 6-10Z" fill="#fff"/><rect x="44" y="9" width="12" height="7" rx="2" fill="#e2574c"/>';
  O.canette = '<rect x="32" y="16" width="36" height="70" rx="9" fill="#e8743b"/><path d="M32 40c12 9 24-9 36 0v15c-12-9-24 9-36 0Z" fill="#fff" opacity=".9"/><ellipse cx="50" cy="17" rx="16" ry="5" fill="#d5dbe1"/><ellipse cx="51" cy="16.5" rx="5" ry="2" fill="#7b858e"/><path d="M38 66v12" stroke="#f6a77c" stroke-width="4" stroke-linecap="round"/>';
  O.banane = '<path d="M49 40C40 58 24 68 10 67c9 12 33 8 43-13Z" fill="#f4cf45"/><path d="M51 40c9 18 25 28 39 27-9 12-33 8-43-13Z" fill="#f4cf45"/><path d="M45 42c-4 20-5 34 4 47 9-13 8-27 5-47Z" fill="#ffe27a"/><path d="M44 43h12l-2-14h-8Z" fill="#8a6a2a"/><path d="M49 52v26" stroke="#e0b830" stroke-width="2.5" stroke-linecap="round"/>';
  O.trognon = '<path d="M33 26c10 7 24 7 34 0-7 11-7 35 0 47-10-7-24-7-34 0 7-12 7-36 0-47Z" fill="#fbf1cc"/><path d="M33 26c9-9 25-9 34 0-10 7-24 7-34 0ZM33 73c9 9 25 9 34 0-10-7-24-7-34 0Z" fill="#d9483a"/><path d="M50 20c0-7 3-11 8-13" stroke="#7a5540" stroke-width="3.5" fill="none" stroke-linecap="round"/><ellipse cx="46" cy="47" rx="2.2" ry="4.5" fill="#7a5540"/><ellipse cx="54" cy="51" rx="2.2" ry="4.5" fill="#7a5540"/>';
  O.brosse = '<g transform="rotate(-32 50 50)"><rect x="8" y="46" width="84" height="9" rx="4.5" fill="#4fb0dc"/><rect x="66" y="33" width="24" height="14" rx="2" fill="#fff" stroke="#c8d2da" stroke-width="2"/><path d="M72 33v14M78 33v14M84 33v14" stroke="#c8d2da" stroke-width="1.6"/><rect x="14" y="48" width="26" height="5" rx="2.5" fill="#8fd0ee"/></g>';
  O.eponge = '<rect x="16" y="32" width="68" height="28" rx="7" fill="#f6d55c"/><rect x="16" y="55" width="68" height="15" rx="6" fill="#4f9a52"/><g fill="#e0b830"><circle cx="30" cy="42" r="3"/><circle cx="46" cy="46" r="2.4"/><circle cx="60" cy="40" r="3.2"/><circle cx="72" cy="47" r="2.2"/><circle cx="39" cy="38" r="1.8"/></g>';
  O.assiette = '<path d="M46 14a36 36 0 1 0 37 50L56 52l12-30a36 36 0 0 0-22-8Z" fill="#f6f6f2" stroke="#c3ced8" stroke-width="3" stroke-linejoin="round"/><path d="M40 30a21 21 0 1 0 26 28" fill="none" stroke="#9fc4e8" stroke-width="3"/><path d="M76 20 64 48l25 11a36 36 0 0 0-13-39Z" fill="#f6f6f2" stroke="#c3ced8" stroke-width="3" stroke-linejoin="round" transform="translate(6 -5) rotate(9 76 40)"/>';
  O.pile = '<rect x="33" y="20" width="34" height="68" rx="7" fill="#3b4652"/><path d="M33 46V27a7 7 0 0 1 7-7h20a7 7 0 0 1 7 7v19Z" fill="#e8a13b"/><rect x="43" y="12" width="14" height="9" rx="2.5" fill="#b8c0c8"/><path d="M50 27v12M44 33h12" stroke="#fff" stroke-width="3.5" stroke-linecap="round"/><path d="M44 74h12" stroke="#98a2ac" stroke-width="3.5" stroke-linecap="round"/>';
  O.ampoule = '<path d="M50 12a26 26 0 0 0-16 46c4 4 6 8 6 13h20c0-5 2-9 6-13A26 26 0 0 0 50 12Z" fill="#fdf3b0" stroke="#e8c84a" stroke-width="2.5"/><rect x="40" y="71" width="20" height="14" rx="3" fill="#9aa5b0"/><path d="M40 76h20M40 81h20" stroke="#6d7782" stroke-width="2"/><path d="M43 54l7-11 7 11" fill="none" stroke="#e8a13b" stroke-width="3" stroke-linejoin="round"/><rect x="45" y="85" width="10" height="5" rx="2" fill="#6d7782"/>';
  O.medicaments = '<rect x="12" y="30" width="54" height="38" rx="5" fill="#fff" stroke="#c3ced8" stroke-width="3"/><path d="M31 49h16M39 41v16" stroke="#3fa66a" stroke-width="6" stroke-linecap="round"/><g transform="rotate(-35 72 68)"><rect x="54" y="60" width="36" height="17" rx="8.5" fill="#e2574c"/><path d="M72 60h9.5a8.5 8.5 0 0 1 0 17H72Z" fill="#f4f4f0"/></g>';
  O.tshirt = '<path d="M34 18 13 30l9 17 10-5v42h36V42l10 5 9-17-21-12c-3 9-29 9-32 0Z" fill="#e0607e"/><path d="M34 18c3 9 29 9 32 0" fill="none" stroke="#b8405f" stroke-width="3"/><path d="M42 54l8-8 8 8-8 8Z" fill="#ffd1dc"/>';
  O.chewing = '<path d="M22 62c-6-16 8-30 24-26 10-10 30-4 30 12 10 6 8 24-6 26-8 8-22 6-28 0-10 4-18-2-20-12Z" fill="#f08db4"/><path d="M35 49c4-6 10-7 15-6" stroke="#fff" stroke-width="4.5" fill="none" stroke-linecap="round" opacity=".75"/><path d="M48 64c6 3 14 2 19-3" stroke="#d96a97" stroke-width="3" fill="none" stroke-linecap="round"/>';
  O.sacPlastique = '<path d="M26 36h48l8 46a8 8 0 0 1-8 9H26a8 8 0 0 1-8-9Z" fill="#dfeef7" stroke="#a9c7dc" stroke-width="2.5"/><path d="M34 36c0-16 6-24 10-24s4 10 6 10 2-10 6-10 10 8 10 24" fill="none" stroke="#a9c7dc" stroke-width="5" stroke-linecap="round"/><path d="M34 52c6 8 4 20 10 28M60 48c-4 10 4 18-2 30" stroke="#bcd6e6" stroke-width="2.5" fill="none" stroke-linecap="round"/>';
  O.gobelet = '<path d="M28 26h44l-7 62H35Z" fill="#fff" stroke="#c3ced8" stroke-width="3" stroke-linejoin="round"/><path d="M30.5 46h39l-2.5 22h-34Z" fill="#e2574c"/><rect x="24" y="19" width="52" height="9" rx="4" fill="#dfe5ea"/><path d="M58 19 66 4" stroke="#3f9ad4" stroke-width="5" stroke-linecap="round"/>';
  O.fleurFanee = '<path d="M50 92c-2-24 2-38 14-52" fill="none" stroke="#8a9a4a" stroke-width="4.5" stroke-linecap="round"/><path d="M53 68c-10-2-16-8-17-14 9 0 15 5 17 14Z" fill="#a3ad5a"/><g transform="rotate(38 66 36)"><circle cx="66" cy="36" r="7" fill="#b98748"/><g fill="#d9a27a"><ellipse cx="66" cy="22" rx="6" ry="9"/><ellipse cx="78" cy="30" rx="6" ry="9" transform="rotate(60 78 30)"/><ellipse cx="78" cy="44" rx="6" ry="9" transform="rotate(120 78 44)"/><ellipse cx="54" cy="30" rx="6" ry="9" transform="rotate(-60 54 30)"/><ellipse cx="54" cy="44" rx="6" ry="9" transform="rotate(-120 54 44)"/></g><circle cx="66" cy="36" r="7" fill="#9c7140"/></g>';

  /* ---------- Les objets fabriqués avec la matière recyclée ---------- */
  var ETOILES = '<g fill="#ffcf4a"><path d="M82 14l3 8 8 3-8 3-3 8-3-8-8-3 8-3Z"/><path d="M18 30l2 5 5 2-5 2-2 5-2-5-5-2 5-2Z"/></g>';
  O.bouteilleNeuve = O.bouteilleVerre + ETOILES;
  O.pull = '<path d="M36 18 16 28 7 70l13 3 8-26v39h44V47l8 26 13-3-9-42-20-10c-4 9-24 9-28 0Z" fill="#4fb0dc"/><path d="M36 18c4 9 24 9 28 0" fill="none" stroke="#2f86b0" stroke-width="3.5"/><path d="M28 79h44" stroke="#2f86b0" stroke-width="5"/><path d="M50 27v52" stroke="#2f86b0" stroke-width="2" stroke-dasharray="3 4"/>';
  O.velo = '<circle cx="24" cy="64" r="17" fill="none" stroke="#33414d" stroke-width="5"/><circle cx="76" cy="64" r="17" fill="none" stroke="#33414d" stroke-width="5"/><path d="M24 64 40 38h28l8 26M40 38l14 26H24M68 38 54 64" fill="none" stroke="#e8743b" stroke-width="5" stroke-linecap="round" stroke-linejoin="round"/><path d="M34 33h12M65 30h9l-4 8" fill="none" stroke="#33414d" stroke-width="5" stroke-linecap="round" stroke-linejoin="round"/><circle cx="54" cy="64" r="4" fill="#33414d"/>';
  O.cahier = '<rect x="22" y="13" width="58" height="74" rx="5" fill="#5b9a48"/><rect x="30" y="13" width="50" height="74" rx="4" fill="#f8f1da"/><path d="M38 32h34M38 42h34M38 52h34M38 62h24" stroke="#b9c9d6" stroke-width="2.5" stroke-linecap="round"/><g fill="none" stroke="#33414d" stroke-width="2.5"><circle cx="26" cy="24" r="4"/><circle cx="26" cy="40" r="4"/><circle cx="26" cy="56" r="4"/><circle cx="26" cy="72" r="4"/></g>';
  O.terreau = '<path d="M8 86c8-24 24-34 42-34s34 10 42 34Z" fill="#6b4a33"/><g fill="#8a6547"><circle cx="30" cy="74" r="3"/><circle cx="62" cy="68" r="3.5"/><circle cx="74" cy="80" r="2.5"/><circle cx="46" cy="80" r="2.5"/></g><path d="M50 56V30" stroke="#4f9a52" stroke-width="4.5" stroke-linecap="round"/><path d="M50 40c-13-1-19-9-19-18 11 0 19 7 19 18ZM50 34c11-1 16-8 16-16-9 0-16 6-16 16Z" fill="#6fbb52"/>';
  O.cle = '<g transform="rotate(42 50 50)"><rect x="43" y="34" width="14" height="58" rx="6" fill="#9aa5b0"/><path d="M50 4a19 19 0 0 0-7 36.7h14A19 19 0 0 0 57 5.3V22H43V5.3A19 19 0 0 1 50 4Z" fill="#9aa5b0"/><circle cx="50" cy="82" r="3.5" fill="#6d7782"/><path d="M47 42v30" stroke="#c8d2da" stroke-width="3" stroke-linecap="round"/></g>';

  /* ---------- Énergies ---------- */
  var CIEL = '<circle cx="50" cy="50" r="48" fill="#d6effa"/>';
  O.soleil = '<circle cx="50" cy="50" r="48" fill="#cfeaf9"/><g stroke="#ffb52e" stroke-width="6" stroke-linecap="round"><path d="M50 10v10M50 80v10M10 50h10M80 50h10M22 22l7 7M71 71l7 7M78 22l-7 7M29 71l-7 7"/></g><circle cx="50" cy="50" r="21" fill="#ffd34d"/>';
  O.vent = CIEL + '<path d="M47.5 46h5l4 46h-13Z" fill="#dfe5ea"/><g fill="#fff" stroke="#b9c6d0" stroke-width="1.5"><path d="M50 46c-4-13-4-26 0-38 4 12 4 25 0 38Z"/><path d="M50 46c-4-13-4-26 0-38 4 12 4 25 0 38Z" transform="rotate(120 50 46)"/><path d="M50 46c-4-13-4-26 0-38 4 12 4 25 0 38Z" transform="rotate(240 50 46)"/></g><circle cx="50" cy="46" r="4.5" fill="#8f9aa5"/><path d="M8 30h16M12 40h10M76 66h16M80 76h10" stroke="#8fc3e0" stroke-width="3" stroke-linecap="round"/>';
  O.eau = CIEL + '<path d="M8 36c10-4 22 4 40 0v52H8Z" fill="#4fb0dc"/><path d="M46 26h14l12 62H46Z" fill="#b8c0c8"/><path d="M46 26h14l2 10H46Z" fill="#98a2ac"/><path d="M60 62c10 2 16 10 18 26h-12Z" fill="#fff"/><path d="M72 88c4-8 12-10 20-8v8Z" fill="#7cc3e6"/><path d="M14 50h14M22 62h16M12 74h12" stroke="#9fdcf5" stroke-width="3" stroke-linecap="round"/>';
  O.charbon = '<circle cx="50" cy="50" r="48" fill="#e6e1d8"/><path d="M18 74 26 50l20-8 12 14-4 20-22 6Z" fill="#2c3138"/><path d="M52 78l6-24 18-10 12 16-6 20-20 4Z" fill="#3b4149"/><path d="M36 44l10-20 18-2 8 16-14 12Z" fill="#23272d"/><path d="M28 54l14-6M62 58l12-8M44 30l12-2" stroke="#737b86" stroke-width="3" stroke-linecap="round"/>';
  O.gaz = '<circle cx="50" cy="50" r="48" fill="#e6e1d8"/><path d="M50 10c18 22 26 34 26 50a26 26 0 0 1-52 0c0-16 8-28 26-50Z" fill="#4f8fe0"/><path d="M50 42c9 11 13 17 13 25a13 13 0 0 1-26 0c0-8 4-14 13-25Z" fill="#bfe0ff"/>';
  O.uranium = CIEL + '<circle cx="34" cy="20" r="11" fill="#fff"/><circle cx="48" cy="15" r="9" fill="#fff"/><circle cx="24" cy="12" r="7" fill="#fff"/><path d="M14 88c8-18 8-36 3-52h34c-5 16-5 34 3 52Z" fill="#dfe5ea"/><path d="M17 36h34" stroke="#b9c6d0" stroke-width="3"/><path d="M60 88V66a14 14 0 0 1 28 0v22Z" fill="#b8c0c8"/><rect x="68" y="72" width="12" height="16" fill="#8f9aa5"/><path d="M22 60c8 3 16 3 24 0" stroke="#b9c6d0" stroke-width="2.5" fill="none"/>';
  O.eclair = '<path d="M58 6 22 56h22l-6 38 40-54H54Z" fill="#ffcf4a" stroke="#e8a13b" stroke-width="3" stroke-linejoin="round"/>';

  /* ---------- Le voyage de l'eau ---------- */
  O.riviere = '<circle cx="50" cy="50" r="48" fill="#bfe3a8"/><path d="M34 2c14 16-18 30 0 48s28 26 16 48h32C96 78 68 66 60 50S66 18 62 3Z" fill="#4fb0dc"/><path d="M48 22c2 6-2 12-4 18M62 62c6 6 10 14 10 22" stroke="#bfe9fb" stroke-width="3.5" fill="none" stroke-linecap="round"/><path d="M14 40l6-14 6 14ZM78 30l5-12 5 12Z" fill="#4f9a52"/>';
  O.usineEau = CIEL + '<rect x="12" y="44" width="76" height="44" rx="4" fill="#e8edf2"/><path d="M12 44 31 30v14l19-14v14l19-14v14h19" fill="#c8d2da"/><circle cx="34" cy="68" r="12" fill="#7cc3e6" stroke="#3f8fb8" stroke-width="3"/><circle cx="66" cy="68" r="12" fill="#bfe9fb" stroke="#3f8fb8" stroke-width="3"/><path d="M46 68h8" stroke="#3f8fb8" stroke-width="4"/><path d="M50 66l4 2-4 2" fill="#3f8fb8"/>';
  O.chateauEau = CIEL + '<path d="M22 18h56l-10 28H32Z" fill="#8fc3e0"/><rect x="20" y="12" width="60" height="9" rx="4" fill="#6fa9c8"/><path d="M40 46h20l4 44H36Z" fill="#dfe5ea"/><path d="M50 26c4 5 6 8 6 11a6 6 0 0 1-12 0c0-3 2-6 6-11Z" fill="#fff"/><rect x="45" y="72" width="10" height="18" rx="2" fill="#8f9aa5"/>';
  O.robinet = '<path d="M16 30h40a15 15 0 0 1 15 15v11H56v-9a2 2 0 0 0-2-2H16Z" fill="#9aa5b0"/><rect x="10" y="26" width="9" height="23" rx="2" fill="#6d7782"/><rect x="33" y="17" width="8" height="14" fill="#6d7782"/><rect x="23" y="11" width="28" height="8" rx="4" fill="#e2574c"/><path d="M63.5 62c5 9 8 13 8 17a8 8 0 0 1-16 0c0-4 3-8 8-17Z" fill="#4fb0dc"/><path d="M22 36h30" stroke="#c8d2da" stroke-width="3" stroke-linecap="round"/>';
  O.maison = CIEL + '<path d="M10 48 50 14l40 34Z" fill="#b5533c"/><rect x="18" y="46" width="64" height="42" fill="#f3e2c0"/><rect x="42" y="62" width="16" height="26" rx="2" fill="#8a6547"/><rect x="24" y="54" width="13" height="13" fill="#9fdcf5"/><rect x="63" y="54" width="13" height="13" fill="#9fdcf5"/><rect x="64" y="18" width="9" height="16" fill="#8a6547"/>';
  O.egouts = '<rect x="4" y="12" width="92" height="76" rx="12" fill="#8a6a4a"/><rect x="4" y="12" width="92" height="14" rx="7" fill="#8f9aa5"/><ellipse cx="50" cy="19" rx="16" ry="4" fill="#5f6973"/><rect x="4" y="42" width="92" height="30" fill="#b8c0c8"/><path d="M4 58c12-4 20 4 32 0s20-4 32 0 18 2 28 0v14H4Z" fill="#8a9a78"/><path d="M50 23v19" stroke="#5f6973" stroke-width="5"/><g fill="#6d5338"><circle cx="20" cy="34" r="3"/><circle cx="76" cy="80" r="3"/><circle cx="30" cy="81" r="2.5"/><circle cx="82" cy="33" r="2.5"/></g>';
  O.station = '<circle cx="50" cy="50" r="48" fill="#cfe3c0"/><circle cx="34" cy="46" r="24" fill="#b8c0c8"/><circle cx="34" cy="46" r="18" fill="#93a886"/><path d="M34 46 50 34" stroke="#6d7782" stroke-width="4" stroke-linecap="round"/><circle cx="34" cy="46" r="3.5" fill="#6d7782"/><circle cx="70" cy="66" r="19" fill="#b8c0c8"/><circle cx="70" cy="66" r="14" fill="#7cc3e6"/><path d="M70 66 58 58" stroke="#6d7782" stroke-width="4" stroke-linecap="round"/><circle cx="70" cy="66" r="3" fill="#6d7782"/><path d="M52 58l6 4" stroke="#8f9aa5" stroke-width="5"/>';

  /* ---------- La mare ---------- */
  var MARE = '<circle cx="50" cy="50" r="48" fill="#cfeef7"/>';
  O.algue = MARE + '<g fill="none" stroke-linecap="round" stroke-width="7"><path d="M34 90c-8-16 8-24 0-40s6-20 2-30" stroke="#4f9a52"/><path d="M52 90c8-14-8-22 0-36s-4-22 2-34" stroke="#6fbb52"/><path d="M70 90c-6-12 6-18 0-30s4-16 0-24" stroke="#3f8a45"/></g>';
  O.tetard = MARE + '<path d="M58 50c10-6 22-12 34-6-10 2-14 8-16 12s-10 6-18 2Z" fill="#4a4036"/><ellipse cx="40" cy="52" rx="24" ry="18" fill="#3a322a"/><circle cx="30" cy="46" r="5" fill="#fff"/><circle cx="29" cy="46" r="2.5" fill="#111"/><path d="M24 58c4 3 9 3 12 0" stroke="#7a6a58" stroke-width="2.5" fill="none" stroke-linecap="round"/>';
  O.perche = MARE + '<path d="M72 50 94 32c-3 12-3 24 0 36Z" fill="#e8743b"/><path d="M10 52c14-22 46-24 66-2-20 20-52 20-66 2Z" fill="#8fb04a"/><g stroke="#55702c" stroke-width="5" stroke-linecap="round"><path d="M36 38v24M48 36v28M60 40v20"/></g><path d="M38 36c6-12 20-12 26 2Z" fill="#55702c"/><path d="M40 66c2 8 10 10 16 2Z" fill="#e8743b"/><circle cx="23" cy="48" r="4.5" fill="#fff"/><circle cx="22.5" cy="48" r="2.2" fill="#111"/>';
  O.heron = MARE + '<path d="M50 78v16M60 76v18" stroke="#c9a33a" stroke-width="3.5" stroke-linecap="round"/><path d="M36 62c0-14 10-20 22-20s20 8 22 18c-8 12-34 16-44 2Z" fill="#aab6c4"/><path d="M56 50c10 0 20 6 24 14-10 6-20 4-24-14Z" fill="#7d8b9c"/><path d="M42 58c-8-10 8-20 2-32-2-5-6-8-12-8" fill="none" stroke="#c7d1dc" stroke-width="8" stroke-linecap="round"/><circle cx="32" cy="18" r="8" fill="#c7d1dc"/><path d="M26 16 6 22l20 4Z" fill="#e8a13b"/><circle cx="31" cy="16" r="2" fill="#111"/><path d="M36 12c6-2 10 0 14 4" stroke="#33414d" stroke-width="3" fill="none" stroke-linecap="round"/>';
  O.sacDechets = '<path d="M28 38c0-8 9-10 22-10s22 2 22 10l8 40a9 9 0 0 1-9 10H29a9 9 0 0 1-9-10Z" fill="#3f8a5a"/><path d="M40 28l10-16 10 16Z" fill="#3f8a5a"/><path d="M40 28h20" stroke="#2c6642" stroke-width="4" stroke-linecap="round"/><path d="M50 46a14 14 0 1 0 12 7" fill="none" stroke="#fff" stroke-width="4.5" stroke-linecap="round"/><path d="M56 43l7 9 5-10Z" fill="#fff"/>';
  O.roseaux = MARE + '<path d="M10 82c20-8 60-8 80 0v6H10Z" fill="#4fb0dc"/><g stroke="#4f9a52" stroke-width="4.5" stroke-linecap="round" fill="none"><path d="M34 86V26M52 86V14M70 86V34M42 86c-2-20-10-30-18-36M62 86c2-18 10-26 18-30"/></g><g fill="#7a5540"><rect x="29.5" y="24" width="9" height="24" rx="4.5"/><rect x="47.5" y="12" width="9" height="26" rx="4.5"/><rect x="65.5" y="32" width="9" height="22" rx="4.5"/></g>';
  O.bidon = '<path d="M24 34h30l6-12h14v12h4v50a6 6 0 0 1-6 6H30a6 6 0 0 1-6-6Z" fill="#e8743b"/><rect x="60" y="14" width="14" height="10" rx="2" fill="#33414d"/><rect x="30" y="40" width="20" height="10" rx="5" fill="#fdf6e3"/><path d="M50 56c6 8 9 12 9 17a9 9 0 0 1-18 0c0-5 3-9 9-17Z" fill="#33414d"/>';
  O.poissonRouge = MARE + '<path d="M66 50 92 30c-4 14-4 26 0 40Z" fill="#f08a3c"/><path d="M12 50c12-22 42-24 58 0-16 24-46 22-58 0Z" fill="#f26a2a"/><path d="M36 34c8-10 18-8 24 2Z" fill="#f08a3c"/><circle cx="26" cy="46" r="5" fill="#fff"/><circle cx="25.5" cy="46" r="2.5" fill="#111"/><path d="M44 44c4 4 4 10 0 14" stroke="#f6a25c" stroke-width="3" fill="none" stroke-linecap="round"/>';
  O.pain = '<path d="M14 46c0-18 16-26 36-26s36 8 36 26c0 6-4 8-6 10v26a4 4 0 0 1-4 4H24a4 4 0 0 1-4-4V56c-2-2-6-4-6-10Z" fill="#d9a35c"/><path d="M24 48c0-12 12-18 26-18s26 6 26 18c0 4-3 5-4 7v21H28V55c-1-2-4-3-4-7Z" fill="#fbeccb"/>';
  O.cisaille = '<path d="M30 86 58 34M70 86 42 34" stroke="#8f9aa5" stroke-width="7" stroke-linecap="round"/><path d="M58 34 68 8l-18 22ZM42 34 32 8l18 22Z" fill="#c8d2da" stroke="#8f9aa5" stroke-width="2"/><circle cx="50" cy="48" r="4" fill="#33414d"/><path d="M30 86l-4 8M70 86l4 8" stroke="#e2574c" stroke-width="9" stroke-linecap="round"/>';

  /* ---------- Se déplacer ---------- */
  O.pied = '<path d="M12 70c0-10 4-14 10-16l10-22c2-6 14-4 14 2v10l28 12c10 4 16 8 16 14v6H12Z" fill="#3fa66a"/><path d="M12 76h78v4a6 6 0 0 1-6 6H18a6 6 0 0 1-6-6Z" fill="#fff" stroke="#c3ced8" stroke-width="2"/><path d="M48 50l-6 8M57 54l-6 8M66 58l-6 8" stroke="#fff" stroke-width="3.5" stroke-linecap="round"/><path d="M32 32c2-6 14-4 14 2v6c-6 2-12 0-14-8Z" fill="#2c7d4e"/>';
  O.bus = '<rect x="8" y="24" width="84" height="50" rx="10" fill="#3f8fd4"/><rect x="8" y="56" width="84" height="18" rx="6" fill="#2f6fae"/><g fill="#dff3fc"><rect x="15" y="32" width="14" height="18" rx="3"/><rect x="33" y="32" width="14" height="18" rx="3"/><rect x="51" y="32" width="14" height="18" rx="3"/><rect x="69" y="32" width="17" height="18" rx="3"/></g><circle cx="28" cy="76" r="9" fill="#33414d"/><circle cx="72" cy="76" r="9" fill="#33414d"/><circle cx="28" cy="76" r="3.5" fill="#c8d2da"/><circle cx="72" cy="76" r="3.5" fill="#c8d2da"/><rect x="86" y="58" width="6" height="6" rx="2" fill="#ffcf4a"/>';
  O.voiture = '<path d="M8 62c0-10 6-14 16-14l10-16h30l14 16c10 0 14 6 14 14v10H8Z" fill="#e2574c"/><path d="M38 37h12v11H31ZM54 37h8l10 11H54Z" fill="#dff3fc"/><circle cx="28" cy="72" r="10" fill="#33414d"/><circle cx="72" cy="72" r="10" fill="#33414d"/><circle cx="28" cy="72" r="4" fill="#c8d2da"/><circle cx="72" cy="72" r="4" fill="#c8d2da"/><rect x="86" y="58" width="6" height="6" rx="2" fill="#ffcf4a"/>';

  /* ---------- Jardin et plage ---------- */
  O.pelle = '<path d="M50 12v44" stroke="#a9794a" stroke-width="8" stroke-linecap="round"/><path d="M38 12h24" stroke="#a9794a" stroke-width="8" stroke-linecap="round"/><path d="M32 54h36v16c0 12-8 20-18 24-10-4-18-12-18-24Z" fill="#8f9aa5"/><path d="M40 60v14" stroke="#c8d2da" stroke-width="4" stroke-linecap="round"/>';
  O.pousse = '<path d="M30 66h40l-5 26H35Z" fill="#c9774a"/><rect x="26" y="60" width="48" height="9" rx="4" fill="#a85b33"/><path d="M50 62V34" stroke="#4f9a52" stroke-width="5" stroke-linecap="round"/><path d="M50 46c-15-1-22-10-22-20 13 0 22 8 22 20ZM50 38c13-1 19-9 19-18-11 0-19 7-19 18Z" fill="#6fbb52"/>';
  O.arrosoir = '<path d="M28 40h40v38a8 8 0 0 1-8 8H36a8 8 0 0 1-8-8Z" fill="#3f8fd4"/><path d="M68 52 90 34" stroke="#3f8fd4" stroke-width="8" stroke-linecap="round"/><path d="M84 26l12 14" stroke="#2f6fae" stroke-width="7" stroke-linecap="round"/><path d="M28 48C8 44 8 76 28 72" fill="none" stroke="#2f6fae" stroke-width="6"/><path d="M36 40c0-12 24-12 24 0" fill="none" stroke="#2f6fae" stroke-width="5"/><path d="M36 52v18" stroke="#8fc3e9" stroke-width="4" stroke-linecap="round"/>';
  O.crabe = '<path d="M20 44C8 40 6 26 16 20c-2 8 2 12 10 14ZM80 44c12-4 14-18 4-24 2 8-2 12-10 14Z" fill="#e2574c"/><g stroke="#c2412f" stroke-width="5" stroke-linecap="round"><path d="M26 66 12 76M30 72 20 86M74 66l14 10M70 72l10 14"/></g><ellipse cx="50" cy="58" rx="30" ry="21" fill="#f0705a"/><path d="M40 40v-10M60 40v-10" stroke="#c2412f" stroke-width="4"/><circle cx="40" cy="28" r="6" fill="#fff"/><circle cx="60" cy="28" r="6" fill="#fff"/><circle cx="40" cy="28" r="2.8" fill="#111"/><circle cx="60" cy="28" r="2.8" fill="#111"/><path d="M40 62c6 6 14 6 20 0" stroke="#8f2d1f" stroke-width="3" fill="none" stroke-linecap="round"/>';
  O.etoile = '<path d="M50 8l11 27 29 3-22 19 7 29-25-15-25 15 7-29L10 38l29-3Z" fill="#f6a03c" stroke="#e07f1c" stroke-width="3" stroke-linejoin="round"/><g fill="#ffd9a0"><circle cx="50" cy="30" r="3"/><circle cx="50" cy="50" r="4"/><circle cx="34" cy="46" r="3"/><circle cx="66" cy="46" r="3"/><circle cx="40" cy="66" r="3"/><circle cx="60" cy="66" r="3"/></g>';
  O.coquillage = '<path d="M50 14c24 0 40 20 40 42 0 8-4 14-10 18H20c-6-4-10-10-10-18 0-22 16-42 40-42Z" fill="#f7c9b6"/><path d="M50 74V16M36 74 26 24M64 74l10-50M24 74 12 44M76 74l12-30" stroke="#e39a80" stroke-width="3.5" stroke-linecap="round"/><path d="M20 72h60l-6 14H26Z" fill="#eeb39c"/>';
  O.poubelle = '<path d="M20 30h60l-7 60H27Z" fill="#3fa66a"/><rect x="14" y="20" width="72" height="12" rx="5" fill="#2c7d4e"/><rect x="40" y="13" width="20" height="8" rx="3" fill="#2c7d4e"/><path d="M38 44l3 34M50 44v34M62 44l-3 34" stroke="#2c7d4e" stroke-width="4" stroke-linecap="round"/>';
  O.boucle = '<g fill="none" stroke="#3fa66a" stroke-width="9" stroke-linecap="round" stroke-linejoin="round"><path d="M34 30 50 8l14 20"/><path d="M78 52l10 22H60"/><path d="M38 74H12l12-22"/></g><g fill="#3fa66a"><path d="M58 18l12 16-18 2Z"/><path d="M66 86 50 74l16-10Z"/><path d="M14 44l18-2-8 18Z"/></g>';
  O.sablier = '<path d="M24 10h52M24 90h52" stroke="#a9794a" stroke-width="8" stroke-linecap="round"/><path d="M30 12h40c0 20-14 28-14 38s14 18 14 38H30c0-20 14-28 14-38S30 32 30 12Z" fill="#dff3fc" stroke="#8fc3e0" stroke-width="3"/><path d="M38 24h24c-2 10-8 16-12 20-4-4-10-10-12-20ZM36 86c2-10 8-14 14-14s12 4 14 14Z" fill="#f2c14e"/><path d="M50 46v24" stroke="#f2c14e" stroke-width="3" stroke-dasharray="3 4"/>';
  O.ampouleEteinte = O.ampoule;
  O.cadenas = '<rect x="24" y="44" width="52" height="42" rx="8" fill="#8f9aa5"/><path d="M34 44V32a16 16 0 0 1 32 0v12" fill="none" stroke="#6d7782" stroke-width="8"/><circle cx="50" cy="62" r="6" fill="#33414d"/><rect x="47" y="62" width="6" height="12" rx="3" fill="#33414d"/>';

  /* ---------- Les bacs ---------- */
  function bac(c, c2, picto) {
    return '<path d="M20 34h60l-7 54a5 5 0 0 1-5 4H32a5 5 0 0 1-5-4Z" fill="' + c + '"/><rect x="13" y="23" width="74" height="13" rx="6" fill="' + c2 + '"/><rect x="41" y="15" width="18" height="9" rx="3.5" fill="' + c2 + '"/><circle cx="50" cy="63" r="19" fill="#fff" opacity=".94"/><g transform="translate(35.5 48.5) scale(.29)">' + picto + '</g>';
  }
  O.bacVerre = bac('#3f9a5f', '#2f7d4b', O.bouteilleVerre);
  O.bacJaune = bac('#f2c230', '#d9a514', O.carton);
  O.bacCompost = bac('#9a6b43', '#7a5233', O.trognon);
  O.bacReste = bac('#7d8792', '#5f6973', '<path d="M28 40c0-8 9-10 22-10s22 2 22 10l8 40a9 9 0 0 1-9 10H29a9 9 0 0 1-9-10Z" fill="#3b4652"/><path d="M40 30l10-16 10 16Z" fill="#3b4652"/>');
  O.bacCollecte = '<rect x="16" y="22" width="68" height="70" rx="9" fill="#3f78c4"/><rect x="16" y="22" width="68" height="16" rx="8" fill="#2c5a9a"/><rect x="30" y="44" width="40" height="9" rx="4.5" fill="#1f3f73"/><circle cx="50" cy="72" r="14" fill="#fff" opacity=".94"/><g transform="translate(39 61) scale(.22)">' + O.pile + '</g><path d="M8 92h84" stroke="#2c5a9a" stroke-width="5" stroke-linecap="round"/>';
  O.aide = '<circle cx="50" cy="50" r="46" fill="#ffcf4a"/><path d="M50 22a19 19 0 0 0-11 34c3 3 4 6 4 9h14c0-3 1-6 4-9a19 19 0 0 0-11-34Z" fill="#fff"/><rect x="43" y="68" width="14" height="9" rx="3" fill="#1f3b3a"/>';
  O.bien = '<circle cx="50" cy="50" r="46" fill="#3fa66a"/><path d="M28 52l15 15 30-32" fill="none" stroke="#fff" stroke-width="11" stroke-linecap="round" stroke-linejoin="round"/>';
  O.mal = '<circle cx="50" cy="50" r="46" fill="#f0705a"/><path d="M32 32l36 36M68 32 32 68" fill="none" stroke="#fff" stroke-width="11" stroke-linecap="round"/>';
  O.etoileOr = '<path d="M50 6l13 28 31 4-23 21 6 31-27-15-27 15 6-31L6 38l31-4Z" fill="#ffcf4a" stroke="#e8a13b" stroke-width="4" stroke-linejoin="round"/>';

  function d(nom, cls) { return '<svg class="dessin' + (cls ? ' ' + cls : '') + '" viewBox="0 0 100 100" aria-hidden="true">' + (O[nom] || '') + '</svg>'; }
  function pose(nom, x, y, t) { return '<g transform="translate(' + (x - 50 * t) + ' ' + (y - 50 * t) + ') scale(' + t + ')">' + O[nom] + '</g>'; }

  /* ================= La ville ================= */
  // Chaque couleur a deux visages : gris (ville sale) et vif (ville vivante). jeu.js mélange selon l'avancée.
  var PALETTE = {
    c1: ['#a7abad', '#a5dcb9'], c2: ['#93989a', '#7cc795'], sol: ['#8b8f88', '#86cf70'], sol2: ['#7b8078', '#62b451'],
    route: ['#5e6266', '#8b95a3'], trottoir: ['#9c9e9d', '#eee3c8'], ligne: ['#8d9092', '#ffffff'],
    b1: ['#8d9093', '#f6bd6f'], b2: ['#7f8386', '#ee8a6c'], b3: ['#9a9c9f', '#f8dc8c'], b4: ['#85888c', '#8fcbee'], b5: ['#74787c', '#cfa8e6'], b6: ['#909396', '#f6a0b6'],
    toit: ['#5f6266', '#b5533c'], toit2: ['#6a6d70', '#4f8f8a'], vitre: ['#5c6268', '#d9f3ff'], porte: ['#55595d', '#7a5540'],
    eau: ['#7d8272', '#4fb0dc'], eau2: ['#8e9384', '#a5e0f7'], usine: ['#6c6f73', '#dfe3ea'], usine2: ['#595c60', '#aeb8c6'],
    nuage: ['#9b9ea1', '#ffffff'], soleil: ['#bdbbae', '#ffd94d'], herbe: ['#6f746c', '#4fa544']
  };

  function arbre(x, y, t, i) {
    return '<g class="si-arbres" style="--d:' + (i * .14).toFixed(2) + 's"><g transform="translate(' + x + ' ' + y + ') scale(' + t + ')"><rect x="-5" y="-34" width="10" height="36" rx="3" fill="#8a6547"/><circle cx="0" cy="-58" r="30" fill="#4fa544"/><circle cx="-20" cy="-40" r="20" fill="#5fb651"/><circle cx="20" cy="-42" r="21" fill="#3f9440"/><circle cx="-8" cy="-66" r="9" fill="#7ccb62" opacity=".8"/></g></g>';
  }
  function immeuble(x, w, h, c, toit, col, lig) {
    var y = 600 - h, s = '<g>', i, j, px, py, vit = '', gx = (w - col * 14) / (col + 1), gy = 26;
    if (toit) s += '<path d="M' + (x - 6) + ' ' + y + 'L' + (x + w / 2) + ' ' + (y - 46) + 'L' + (x + w + 6) + ' ' + y + 'Z" style="fill:var(--toit)"/>';
    else s += '<rect x="' + (x - 3) + '" y="' + (y - 8) + '" width="' + (w + 6) + '" height="10" rx="3" style="fill:var(--toit2)"/>';
    s += '<rect x="' + x + '" y="' + y + '" width="' + w + '" height="' + h + '" style="fill:var(--' + c + ')"/>';
    s += '<rect x="' + (x + w - 12) + '" y="' + y + '" width="12" height="' + h + '" fill="#000" opacity=".08"/>';
    for (j = 0; j < lig; j++) for (i = 0; i < col; i++) { px = x + gx + i * (14 + gx); py = y + 16 + j * (18 + gy - 6); if (py + 18 < 566) vit += 'M' + px.toFixed(1) + ' ' + py + 'h14v18h-14Z'; }
    s += '<path d="' + vit + '" style="fill:var(--vitre)"/>';
    s += '<rect x="' + (x + w / 2 - 9) + '" y="572" width="18" height="28" rx="3" style="fill:var(--porte)"/>';
    return s + '</g>';
  }
  function auto(x, c, sens) {
    return '<g transform="translate(' + x + ' 652)' + (sens ? ' scale(-1 1)' : '') + '"><circle class="pot" cx="-8" cy="20" r="9" fill="#55595d"/><circle class="pot p2" cx="-8" cy="20" r="9" fill="#55595d"/><path d="M0 22c0-10 4-14 14-14l9-13h34l12 13c12 0 16 6 16 14v6H0Z" fill="' + c + '"/><path d="M27 0h12v9H21ZM43 0h10l8 9H43Z" fill="#aeb6bd"/><circle cx="20" cy="29" r="9" fill="#2c3138"/><circle cx="65" cy="29" r="9" fill="#2c3138"/></g>';
  }
  function tas(x, y) {
    return '<g transform="translate(' + x + ' ' + y + ')"><path d="M-30 0c0-14 8-22 18-20 4-10 20-10 22 0 12-2 18 8 18 20Z" fill="#3b4046"/><path d="M-14-18l4-9 5 8ZM8-21l5-8 4 9Z" fill="#3b4046"/><rect x="24" y="-9" width="12" height="9" rx="2" fill="#a0553c" transform="rotate(-18 30 -4)"/><rect x="-42" y="-6" width="10" height="6" rx="2" fill="#7d8b56"/><circle cx="40" cy="-2" r="3" fill="#b7b9a8"/></g>';
  }
  function petitBac(x, c, c2) { return '<g transform="translate(' + x + ' 618)"><path d="M-11-26h22l-3 26h-16Z" fill="' + c + '"/><rect x="-13" y="-31" width="26" height="6" rx="3" fill="' + c2 + '"/></g>'; }
  function eolienne(x, y, t, v) {
    return '<g class="si-energie" style="--d:' + v + 's"><g transform="translate(' + x + ' ' + y + ') scale(' + t + ')"><path d="M-4 0h8l5 150h-18Z" fill="#eef2f5"/><g class="pales" style="animation-duration:' + (5 + v * 4) + 's"><g fill="#fff" stroke="#c3ced8" stroke-width="2"><path d="M0 0c-8-30-8-60 0-88 8 28 8 58 0 88Z"/><path d="M0 0c-8-30-8-60 0-88 8 28 8 58 0 88Z" transform="rotate(120)"/><path d="M0 0c-8-30-8-60 0-88 8 28 8 58 0 88Z" transform="rotate(240)"/></g></g><circle r="7" fill="#8f9aa5"/></g></g>';
  }
  function oiseau(x, y, t, i) { return '<g class="oiseau" style="--d:' + (i * -3.1) + 's"><path transform="translate(' + x + ' ' + y + ') scale(' + t + ')" d="M-16 0q8-12 16 0q8-12 16 0" fill="none" stroke="#33414d" stroke-width="4" stroke-linecap="round" stroke-linejoin="round"/></g>'; }
  function fleur(x, y, c) { return '<g transform="translate(' + x + ' ' + y + ')"><path d="M0 0v-12" stroke="#3f8a45" stroke-width="2.5"/><circle cy="-15" r="5.5" fill="' + c + '"/><circle cy="-15" r="2" fill="#fff6c8"/></g>'; }

  function ville() {
    var s = '', i;
    s += '<defs><radialGradient id="v-halo"><stop offset="0" stop-color="#fff6c0" stop-opacity=".9"/><stop offset="1" stop-color="#fff6c0" stop-opacity="0"/></radialGradient><radialGradient id="v-smog"><stop offset="0" stop-color="#6f7275" stop-opacity=".9"/><stop offset="1" stop-color="#6f7275" stop-opacity="0"/></radialGradient></defs>';
    s += '<g class="astre"><circle class="halo" cx="985" cy="150" r="170" fill="url(#v-halo)"/><circle cx="985" cy="150" r="54" style="fill:var(--soleil)"/></g>';
    // l'arc-en-ciel se lève derrière les collines
    s += '<g class="si-vie arc" fill="none" stroke-width="13">';
    ['#f0705a', '#f6a03c', '#ffd94d', '#6fbb52', '#4fb0dc', '#9a7fd6'].forEach(function (c, k) { s += '<path d="M' + (150 + k * 13) + ' 560A' + (340 - k * 13) + ' ' + (340 - k * 13) + ' 0 0 1 ' + (830 - k * 13) + ' 560" stroke="' + c + '"/>'; });
    s += '</g>';
    s += '<g class="nuages"><g class="nuage n1"><ellipse cx="230" cy="150" rx="92" ry="26"/><ellipse cx="190" cy="132" rx="46" ry="27"/><ellipse cx="262" cy="124" rx="56" ry="33"/></g><g class="nuage n2"><ellipse cx="650" cy="96" rx="72" ry="21"/><ellipse cx="618" cy="83" rx="36" ry="21"/><ellipse cx="676" cy="77" rx="43" ry="25"/></g><g class="nuage n3"><ellipse cx="1090" cy="262" rx="70" ry="19"/><ellipse cx="1064" cy="250" rx="34" ry="19"/><ellipse cx="1114" cy="246" rx="40" ry="22"/></g></g>';
    s += '<path d="M-1600 900V446C-900 400-300 474 0 432S300 362 480 412 760 332 940 402 1140 382 1200 412 2000 380 2800 432V900Z" style="fill:var(--c1)"/>';
    s += eolienne(118, 300, .9, 0) + eolienne(742, 262, .62, .5) + eolienne(1128, 286, .8, .25);
    s += '<path d="M-1600 900V524C-700 482-200 542 0 502S340 472 560 502 900 462 1200 492 2100 470 2800 502V900Z" style="fill:var(--c2)"/>';
    s += arbre(968, 508, .8, 5) + arbre(1168, 512, .9, 6) + arbre(-60, 520, 1, 7) + arbre(1290, 520, 1, 4);
    s += '<rect x="-1600" y="556" width="4400" height="400" style="fill:var(--sol)"/>';
    // la rivière : elle descend des collines, passe sous le pont, traverse le pré
    s += '<path d="M1066 492C1030 520 1092 552 1052 606H1150C1170 552 1096 524 1080 492Z" style="fill:var(--eau)"/>';
    s += '<g class="si-riviere"><path d="M1074 528q10 8 4 18M1098 566q8 8 2 18" stroke="#fff" stroke-width="4" fill="none" stroke-linecap="round" opacity=".7"/></g>';
    // l'usine
    s += '<g><rect x="186" y="352" width="26" height="130" style="fill:var(--usine2)"/><rect x="222" y="386" width="22" height="96" style="fill:var(--usine2)"/><rect x="182" y="346" width="34" height="10" rx="3" fill="#a0553c"/><rect x="218" y="380" width="30" height="9" rx="3" fill="#a0553c"/>';
    s += '<g class="sans-energie fumee"><circle cx="199" cy="330" r="20"/><circle class="f2" cx="199" cy="330" r="20"/><circle class="f3" cx="199" cy="330" r="20"/><circle class="f4" cx="233" cy="366" r="16"/><circle class="f5" cx="233" cy="366" r="16"/></g>';
    s += '<path d="M36 600V478l44-34v34l44-34v34l44-34v34h88v122Z" style="fill:var(--usine)"/><path d="M36 478l44-34v34ZM80 478l44-34v34ZM124 478l44-34v34Z" fill="#000" opacity=".12"/>';
    s += '<path d="M54 508h34v26H54ZM104 508h34v26h-34ZM154 508h34v26h-34ZM204 508h34v26h-34Z" style="fill:var(--vitre)"/><rect x="118" y="552" width="46" height="48" rx="4" style="fill:var(--porte)"/>';
    s += '<g class="si-energie" style="--d:.3s"><path d="M42 474 78 446v24ZM86 474l36-28v24ZM130 474l36-28v24Z" fill="#2f5f9e"/><path d="M60 460v12M104 460v12M148 460v12" stroke="#9fc4f0" stroke-width="2"/><path d="M190 352h18M226 386h14" stroke="#6fbb52" stroke-width="8" stroke-linecap="round"/><circle cx="199" cy="342" r="11" fill="#5fb651"/><circle cx="233" cy="377" r="9" fill="#5fb651"/></g></g>';
    // les immeubles
    s += immeuble(286, 88, 172, 'b1', 0, 3, 5) + immeuble(380, 70, 232, 'b2', 0, 2, 7) + immeuble(456, 108, 132, 'b3', 1, 4, 3) + immeuble(570, 80, 262, 'b4', 0, 3, 8) + immeuble(656, 100, 182, 'b5', 0, 4, 5) + immeuble(762, 86, 122, 'b6', 1, 3, 3) + immeuble(854, 72, 202, 'b1', 0, 2, 6);
    s += '<g class="sans-facades" fill="#2c3138" opacity=".22"><rect x="300" y="428" width="10" height="70"/><rect x="420" y="368" width="8" height="110"/><rect x="600" y="338" width="12" height="90"/><rect x="700" y="418" width="9" height="60"/><rect x="880" y="398" width="10" height="80"/><rect x="500" y="468" width="8" height="40"/></g>';
    s += '<g class="si-facades">';
    [[286, 88, '#f0705a'], [456, 108, '#3fa66a'], [656, 100, '#3f8fd4'], [762, 86, '#f6a03c']].forEach(function (a) {
      var x = a[0], w = a[1], k, p = '';
      for (k = 0; k < w / 12 - 1; k += 2) p += 'M' + (x + k * 12) + ' 556h12l-3 14h-12Z';
      s += '<path d="M' + (x - 4) + ' 556h' + (w + 8) + 'l-4 14h-' + w + 'Z" fill="#fff"/><path d="' + p + '" fill="' + a[2] + '"/>';
    });
    [[300, 462], [334, 462], [392, 432], [470, 502], [524, 502], [586, 388], [620, 388], [586, 458], [672, 468], [720, 468], [866, 452], [900, 452], [776, 512]].forEach(function (a, k) {
      s += '<g transform="translate(' + a[0] + ' ' + a[1] + ')"><rect x="-2" y="0" width="20" height="5" rx="2" fill="#a0553c"/><circle cx="3" cy="-2" r="4" fill="#4fa544"/><circle cx="13" cy="-2" r="4" fill="#4fa544"/><circle cx="8" cy="-4" r="3.5" fill="' + ['#f0705a', '#ffd94d', '#f6a0b6'][k % 3] + '"/></g>';
    });
    s += '<path d="M380 362q12-14 24 0 12-14 24 0 12-14 22 0v6h-70Z M570 332q14-14 26 0 14-14 26 0 14-14 28 0v6h-80Z M854 392q12-12 24 0 12-12 24 0 12-12 24 0v6h-72Z" fill="#5fb651"/>';
    s += '</g>';
    // trottoir, route, pont
    s += '<rect x="-1600" y="600" width="4400" height="24" style="fill:var(--trottoir)"/><rect x="-1600" y="622" width="4400" height="80" style="fill:var(--route)"/>';
    s += '<path d="M-1600 661h4400" style="stroke:var(--ligne)" stroke-width="4" stroke-dasharray="34 30" fill="none"/>';
    s += '<g class="si-transport"><rect x="-1600" y="686" width="4400" height="16" fill="#5fb651"/><path d="M-1600 686h4400" stroke="#fff" stroke-width="3" stroke-dasharray="14 12"/><g transform="translate(934 600)"><rect x="-2" y="-58" width="4" height="58" fill="#8f9aa5"/><rect x="-16" y="-80" width="32" height="26" rx="5" fill="#3f8fd4"/><rect x="-9" y="-73" width="18" height="9" rx="2" fill="#fff"/></g></g>';
    s += '<g fill="#a0553c"><rect x="1030" y="598" width="140" height="7" rx="3"/><rect x="1034" y="584" width="6" height="18"/><rect x="1066" y="584" width="6" height="18"/><rect x="1098" y="584" width="6" height="18"/><rect x="1130" y="584" width="6" height="18"/><rect x="1160" y="584" width="6" height="18"/><rect x="1030" y="582" width="140" height="6" rx="3"/></g>';
    // devant : le pré
    s += '<rect x="-1600" y="702" width="4400" height="300" style="fill:var(--sol2)"/>';
    s += '<path d="M1046 700C1040 760 1000 800 984 1000H1250C1226 800 1166 760 1156 700Z" style="fill:var(--eau)"/><g fill="#a0553c"><rect x="1022" y="694" width="158" height="8" rx="3"/><rect x="1026" y="678" width="7" height="22"/><rect x="1062" y="678" width="7" height="22"/><rect x="1098" y="678" width="7" height="22"/><rect x="1134" y="678" width="7" height="22"/><rect x="1170" y="678" width="7" height="22"/><rect x="1022" y="676" width="158" height="7" rx="3"/></g>';
    s += '<g class="sans-riviere"><ellipse cx="1080" cy="742" rx="22" ry="9" fill="#3b4046"/><ellipse cx="1080" cy="740" rx="11" ry="4" fill="#7d8272"/><rect x="1120" y="770" width="26" height="14" rx="3" fill="#a0553c" transform="rotate(-14 1133 777)"/><path d="M1040 786c6-8 16-8 22 0Z" fill="#b7b9a8"/><ellipse cx="1150" cy="726" rx="14" ry="5" fill="#55595d"/><path d="M1066 548c5-6 12-6 16 0Z" fill="#3b4046"/></g>';
    s += '<g class="si-riviere" style="--d:.2s"><path d="M1040 730q14-9 28 0M1110 760q14-9 28 0M1060 790q14-9 28 0" stroke="#fff" stroke-width="4" fill="none" stroke-linecap="round" opacity=".75"/><g class="poisson"><path d="M1100 738c8-10 24-10 32 0-8 10-24 10-32 0Z" fill="#f6a03c"/><path d="M1132 738l12-8v16Z" fill="#f6a03c"/><circle cx="1108" cy="736" r="2" fill="#111"/></g><g class="canard"><ellipse cx="1060" cy="766" rx="18" ry="10" fill="#fff"/><circle cx="1044" cy="754" r="8" fill="#fff"/><path d="M1037 754l-10 3 10 3Z" fill="#f6a03c"/><circle cx="1042" cy="752" r="1.6" fill="#111"/><path d="M1056 764q8-6 16 0" stroke="#d9dfe5" stroke-width="2.5" fill="none"/></g></g>';
    // le parc
    s += '<g class="sans-parc"><ellipse cx="330" cy="760" rx="96" ry="20" fill="#5e5f55" opacity=".6"/><circle cx="250" cy="752" r="14" fill="none" stroke="#3b4046" stroke-width="7"/><path d="M400 760l6-26M412 760l-2-20M394 760l-8-18" stroke="#55595d" stroke-width="3" stroke-linecap="round"/></g>';
    s += '<g class="si-parc"><ellipse cx="330" cy="762" rx="128" ry="27" fill="#4f9a52"/><ellipse cx="330" cy="762" rx="112" ry="20" fill="#4fb0dc"/><path d="M270 758q16-8 32 0M344 768q16-8 32 0" stroke="#fff" stroke-width="3.5" fill="none" stroke-linecap="round" opacity=".7"/><ellipse cx="392" cy="756" rx="15" ry="5" fill="#3f8a45"/><circle cx="392" cy="753" r="4" fill="#f6a0b6"/><g stroke="#3f8a45" stroke-width="4" stroke-linecap="round"><path d="M222 762v-34M234 764v-26M444 764v-30"/></g><g fill="#7a5540"><rect x="218" y="722" width="8" height="18" rx="4"/><rect x="230" y="732" width="8" height="16" rx="4"/><rect x="440" y="728" width="8" height="18" rx="4"/></g>';
    s += '<g transform="translate(540 760)"><rect x="-34" y="-22" width="68" height="7" rx="3" fill="#a9794a"/><rect x="-34" y="-36" width="68" height="7" rx="3" fill="#a9794a"/><path d="M-26-36v36M26-36v36" stroke="#7a5540" stroke-width="5"/></g>';
    s += fleur(170, 770, '#f0705a') + fleur(196, 782, '#ffd94d') + fleur(486, 786, '#f6a0b6') + fleur(620, 778, '#ffd94d') + fleur(700, 770, '#f0705a') + fleur(770, 788, '#fff') + fleur(90, 786, '#fff') + fleur(880, 772, '#f6a0b6') + '</g>';
    // les arbres de la rue et du pré
    s += arbre(268, 612, .62, 0) + arbre(452, 612, .58, 1) + arbre(652, 612, .6, 2) + arbre(846, 612, .6, 3) + arbre(64, 790, 1.15, 2) + arbre(676, 806, 1.05, 5) + arbre(930, 790, .95, 7);
    // les rues : tas de déchets, puis bacs de tri
    s += '<g class="sans-rues">' + tas(334, 620) + tas(540, 622) + tas(748, 620) + tas(950, 622) + '<g transform="translate(190 620) rotate(-78)"><path d="M-11-26h22l-3 26h-16Z" fill="#55595d"/></g><rect x="150" y="610" width="16" height="9" rx="2" fill="#7d8b56"/></g>';
    s += '<g class="si-rues">' + petitBac(516, '#3f9a5f', '#2f7d4b') + petitBac(546, '#f2c230', '#d9a514') + petitBac(576, '#9a6b43', '#7a5233') + petitBac(606, '#7d8792', '#5f6973') + '</g>';
    // la circulation
    s += '<g class="sans-transport">' + auto(120, '#7b7f84', 0) + auto(300, '#8d7a72', 0) + auto(560, '#6f7a80', 0) + auto(760, '#84807a', 0) + auto(1060, '#77797f', 1) + '</g>';
    s += '<g class="si-transport"><g class="bus-ville"><g transform="translate(0 600)"><rect x="0" y="0" width="168" height="62" rx="12" fill="#3fa66a"/><rect x="0" y="40" width="168" height="22" rx="8" fill="#2c7d4e"/><path d="M12 10h26v22H12ZM46 10h26v22H46ZM80 10h26v22H80ZM114 10h42v22h-42Z" fill="#dff3fc"/><circle cx="38" cy="64" r="12" fill="#2c3138"/><circle cx="128" cy="64" r="12" fill="#2c3138"/><circle cx="38" cy="64" r="4.5" fill="#c8d2da"/><circle cx="128" cy="64" r="4.5" fill="#c8d2da"/></g></g>';
    s += '<g class="cycliste"><g transform="translate(0 664)"><circle cx="0" cy="22" r="12" fill="none" stroke="#2c3138" stroke-width="3.5"/><circle cx="40" cy="22" r="12" fill="none" stroke="#2c3138" stroke-width="3.5"/><path d="M0 22l12-18h18l10 18M12 4l10 18H0" fill="none" stroke="#f0705a" stroke-width="3.5" stroke-linejoin="round"/><path d="M16 2 24-18l10 10" fill="none" stroke="#3f78c4" stroke-width="7" stroke-linecap="round" stroke-linejoin="round"/><circle cx="26" cy="-28" r="8" fill="#f3c9a0"/><path d="M18-31a8 8 0 0 1 16 0Z" fill="#ffcf4a"/></g></g></g>';
    // la vie
    s += '<g class="si-vie" style="--d:.4s">' + oiseau(0, 250, 1, 0) + oiseau(0, 300, .8, 1) + oiseau(0, 210, .7, 2) + oiseau(0, 340, .6, 3);
    s += '<g transform="translate(470 730)"><g class="papillon"><path d="M0 0c-10-14-22-8-16 4 4 8 12 4 16-4ZM0 0c10-14 22-8 16 4-4 8-12 4-16-4Z" fill="#f6a03c"/><path d="M0-4v10" stroke="#33414d" stroke-width="2"/></g></g><g transform="translate(820 740)"><g class="papillon p2"><path d="M0 0c-10-14-22-8-16 4 4 8 12 4 16-4ZM0 0c10-14 22-8 16 4-4 8-12 4-16-4Z" fill="#9a7fd6"/><path d="M0-4v10" stroke="#33414d" stroke-width="2"/></g></g></g>';
    s += '<g class="smog" fill="url(#v-smog)"><ellipse cx="300" cy="330" rx="520" ry="80"/><ellipse cx="900" cy="290" rx="460" ry="70"/><ellipse cx="620" cy="420" rx="700" ry="60"/></g>';
    return s;
  }

  /* ================= La maison (lumières et robinets) ================= */
  function lampe(id, x, y, allume, garde) {
    return '<g class="cible lampe' + (allume ? ' marche' : '') + '" data-id="' + id + '" data-type="' + (garde ? 'garde' : 'lampe') + '" tabindex="0" role="button" aria-label="Lampe">' +
      '<path class="cone" d="M' + (x - 16) + ' ' + (y + 6) + 'L' + (x - 66) + ' ' + (y + 132) + 'h132L' + (x + 16) + ' ' + (y + 6) + 'Z" fill="#ffe78a"/>' +
      '<path d="M' + x + ' ' + (y - 44) + 'v26" stroke="#33414d" stroke-width="3"/><path d="M' + (x - 12) + ' ' + (y - 20) + 'h24l12 26h-48Z" fill="#e2574c"/><circle class="bulbe" cx="' + x + '" cy="' + (y + 9) + '" r="9"/>' +
      '<circle class="zone" cx="' + x + '" cy="' + (y + 4) + '" r="56"/></g>';
  }
  function robinetMaison(id, x, y, coule) {
    return '<g class="cible robinet' + (coule ? ' marche' : '') + '" data-id="' + id + '" data-type="robinet" tabindex="0" role="button" aria-label="Robinet">' +
      '<rect x="' + (x - 44) + '" y="' + (y + 30) + '" width="88" height="14" rx="6" fill="#fff" stroke="#c3ced8" stroke-width="3"/><rect x="' + (x - 8) + '" y="' + (y + 44) + '" width="16" height="34" fill="#dfe5ea"/>' +
      '<path class="filet" d="M' + x + ' ' + (y - 4) + 'v34" stroke="#4fb0dc" stroke-width="8" stroke-linecap="round" stroke-dasharray="10 7"/>' +
      '<path d="M' + (x - 26) + ' ' + (y - 22) + 'h20a8 8 0 0 1 8 8v8h-8v-6h-20Z" fill="#8f9aa5"/><rect x="' + (x - 24) + '" y="' + (y - 34) + '" width="16" height="7" rx="3" fill="#e2574c"/><rect x="' + (x - 19) + '" y="' + (y - 28) + '" width="6" height="8" fill="#6d7782"/>' +
      '<g class="gouttes" fill="#4fb0dc"><circle cx="' + (x - 14) + '" cy="' + (y + 26) + '" r="3.5"/><circle cx="' + (x + 15) + '" cy="' + (y + 24) + '" r="3"/></g>' +
      '<circle class="zone" cx="' + x + '" cy="' + (y + 6) + '" r="56"/></g>';
  }
  function tele(id, x, y, marche) {
    return '<g class="cible tele' + (marche ? ' marche' : '') + '" data-id="' + id + '" data-type="tele" tabindex="0" role="button" aria-label="Télévision">' +
      '<rect x="' + (x - 46) + '" y="' + (y - 32) + '" width="92" height="60" rx="6" fill="#2c3138"/><rect class="ecran-tv" x="' + (x - 40) + '" y="' + (y - 26) + '" width="80" height="48" rx="3"/>' +
      '<g class="image-tv"><circle cx="' + (x - 16) + '" cy="' + (y - 6) + '" r="10" fill="#ffd94d"/><path d="M' + (x - 40) + ' ' + (y + 22) + 'l22-22 16 12 18-20 24 30Z" fill="#5fb651"/></g>' +
      '<rect x="' + (x - 30) + '" y="' + (y + 28) + '" width="60" height="7" rx="3" fill="#6d7782"/><circle class="zone" cx="' + x + '" cy="' + y + '" r="56"/></g>';
  }
  function maison(soir) {
    var cx = [231, 505, 773], ys = [180, 375], s = '', i, j, x, y;
    s += '<rect x="-1000" y="-1200" width="3000" height="2400" fill="' + (soir ? '#2b3a67' : '#bfe6f7') + '"/>';
    if (soir) s += '<circle cx="900" cy="70" r="30" fill="#fdf3c8"/><circle cx="888" cy="62" r="26" fill="#2b3a67"/><g fill="#fff" opacity=".8"><circle cx="80" cy="60" r="3"/><circle cx="180" cy="110" r="2"/><circle cx="820" cy="150" r="2.5"/><circle cx="60" cy="200" r="2"/><circle cx="950" cy="230" r="2"/></g>';
    else s += '<circle cx="900" cy="76" r="40" fill="#ffd94d"/><g fill="#fff"><ellipse cx="130" cy="80" rx="60" ry="18"/><ellipse cx="110" cy="68" rx="30" ry="18"/><ellipse cx="156" cy="62" rx="34" ry="20"/></g>';
    s += '<rect x="-1000" y="556" width="3000" height="1000" fill="' + (soir ? '#3d6b4a' : '#7cc66a') + '"/>';
    s += '<rect x="700" y="60" width="50" height="90" fill="#8a6547"/><path d="M50 176 500 34l450 142Z" fill="#b5533c"/><path d="M50 176 500 34l450 142" fill="none" stroke="#8f3f2c" stroke-width="8" stroke-linejoin="round"/>';
    s += '<rect x="88" y="170" width="824" height="392" fill="#8a6547"/>';
    var murs = [['#f6e3c2', '#d8ecf6', '#fbe0e6'], ['#fdf0c4', '#e3efd6', '#efe4f6']];
    for (j = 0; j < 2; j++) for (i = 0; i < 3; i++) {
      x = cx[i] - 131; y = ys[j];
      s += '<rect x="' + x + '" y="' + y + '" width="262" height="185" fill="' + murs[j][i] + '"/><rect x="' + x + '" y="' + (y + 160) + '" width="262" height="25" fill="#c9995c"/>';
      s += '<rect x="' + (x + 14) + '" y="' + (y + 22) + '" width="58" height="62" rx="4" fill="' + (soir ? '#3b4f8a' : '#9fdcf5') + '" stroke="#fff" stroke-width="6"/><path d="M' + (x + 43) + ' ' + (y + 22) + 'v62M' + (x + 14) + ' ' + (y + 53) + 'h58" stroke="#fff" stroke-width="4"/>';
    }
    // chambre des parents
    s += '<rect x="150" y="296" width="150" height="30" rx="8" fill="#4f8fd4"/><rect x="150" y="280" width="50" height="24" rx="10" fill="#fff"/><rect x="144" y="320" width="162" height="12" rx="4" fill="#7a5540"/><rect x="290" y="268" width="14" height="64" rx="4" fill="#7a5540"/>';
    // salle de bain
    s += '<path d="M540 300h86v26a14 14 0 0 1-14 14h-58a14 14 0 0 1-14-14Z" fill="#fff" stroke="#c3ced8" stroke-width="3"/><rect x="534" y="294" width="98" height="10" rx="5" fill="#fff" stroke="#c3ced8" stroke-width="3"/><rect x="560" y="200" width="46" height="56" rx="8" fill="#cfeef7" stroke="#fff" stroke-width="5"/>';
    // chambre d'enfant
    s += '<rect x="800" y="300" width="86" height="26" rx="8" fill="#f0705a"/><rect x="842" y="286" width="42" height="20" rx="9" fill="#fff"/><rect x="796" y="322" width="94" height="10" rx="4" fill="#7a5540"/><circle cx="700" cy="318" r="14" fill="#ffd94d"/><path d="M688 312a14 14 0 0 1 24 0" fill="none" stroke="#f0705a" stroke-width="5"/>';
    if (soir) s += '<g><rect x="806" y="278" width="38" height="26" rx="10" fill="#3fa66a"/><circle cx="824" cy="262" r="15" fill="#f3c9a0"/><path d="M809 258a15 15 0 0 1 30-2c-8-6-20-6-30 2Z" fill="#7a5540"/><path d="M800 300l24-9 24 9v-22l-24-9-24 9Z" fill="#fff" stroke="#3f78c4" stroke-width="3" stroke-linejoin="round"/><path d="M824 269v22" stroke="#3f78c4" stroke-width="3"/><circle cx="819" cy="262" r="2" fill="#111"/><circle cx="830" cy="262" r="2" fill="#111"/></g>';
    // cuisine
    s += '<rect x="286" y="408" width="62" height="127" rx="6" fill="#eef2f5" stroke="#c3ced8" stroke-width="3"/><path d="M286 456h62" stroke="#c3ced8" stroke-width="3"/><rect x="336" y="424" width="5" height="20" rx="2" fill="#8f9aa5"/><rect x="336" y="468" width="5" height="26" rx="2" fill="#8f9aa5"/><rect x="110" y="497" width="166" height="38" fill="#c9995c"/><rect x="104" y="489" width="178" height="10" rx="3" fill="#7a5540"/>';
    // salon
    s += '<path d="M520 500h112v-22a10 10 0 0 0-10-10h-92a10 10 0 0 0-10 10Z" fill="#4f9a8a"/><rect x="508" y="484" width="20" height="50" rx="8" fill="#3f7f72"/><rect x="624" y="484" width="20" height="50" rx="8" fill="#3f7f72"/><rect x="520" y="500" width="112" height="34" rx="6" fill="#5fb6a2"/><rect x="394" y="505" width="100" height="30" fill="#7a5540"/>';
    // entrée
    s += '<rect x="812" y="436" width="70" height="124" rx="4" fill="#a0553c"/><circle cx="826" cy="500" r="5" fill="#ffd94d"/><rect x="668" y="510" width="34" height="26" rx="4" fill="#c9774a"/><path d="M685 510c-16-10-20-28-14-40 10 6 16 20 14 40ZM685 510c16-10 20-28 14-40-10 6-16 20-14 40ZM685 512v-52" fill="#4fa544" stroke="#4fa544" stroke-width="3"/>';
    // les cibles
    if (!soir) {
      s += lampe('l1', 281, 228, 1) + lampe('l2', 555, 228, 1) + lampe('l3', 760, 228, 1) + lampe('l4', 230, 423, 1) + lampe('l5', 560, 423, 1) + lampe('l6', 740, 423, 1);
    } else {
      s += lampe('l1', 281, 228, 1) + lampe('l2', 500, 228, 1) + lampe('l3', 760, 228, 1, 1) + lampe('l4', 281, 423, 1) + lampe('l5', 580, 423, 0) + lampe('l6', 740, 423, 1);
      s += robinetMaison('r1', 583, 286, 1) + robinetMaison('r2', 178, 462, 1) + tele('tv', 444, 472, 1);
    }
    return '<svg class="tableau maison-svg' + (soir ? ' soir' : '') + '" viewBox="0 0 1000 600" preserveAspectRatio="xMidYMid meet">' + s + '</svg>';
  }

  /* ================= La plage ================= */
  function plage(objets) {
    var s = '<rect x="-1000" y="-1200" width="3000" height="1400" fill="#bfe6f7"/><circle cx="120" cy="80" r="44" fill="#ffd94d"/><g fill="#fff"><ellipse cx="640" cy="70" rx="70" ry="20"/><ellipse cx="612" cy="58" rx="36" ry="20"/><ellipse cx="668" cy="52" rx="42" ry="24"/></g>';
    s += '<rect class="mer" x="-1000" y="150" width="3000" height="160"/><path class="vague" d="M-960 190q30-14 60 0t60 0 60 0 60 0 60 0 60 0 60 0 60 0 60 0 60 0 60 0 60 0 60 0 60 0 60 0 60 0 60 0q30-14 60 0t60 0 60 0 60 0 60 0 60 0 60 0 60 0 60 0 60 0 60 0 60 0 60 0 60 0 60 0 60 0t60 0 60 0 60 0 60 0 60 0 60 0 60 0 60 0 60 0 60 0 60 0 60 0 60 0 60 0 60 0 60 0"/><path class="vague v2" d="M-990 226q30-14 60 0t60 0 60 0 60 0 60 0 60 0 60 0 60 0 60 0 60 0 60 0 60 0 60 0 60 0 60 0 60 0 60 0q30-14 60 0t60 0 60 0 60 0 60 0 60 0 60 0 60 0 60 0 60 0 60 0 60 0 60 0 60 0 60 0 60 0 60 0t60 0 60 0 60 0 60 0 60 0 60 0 60 0 60 0 60 0 60 0 60 0 60 0 60 0 60 0 60 0 60 0"/>';
    s += '<rect x="-1000" y="270" width="3000" height="1300" fill="#f6e3ae"/><rect x="-1000" y="262" width="1001" height="20" fill="#f6e3ae"/><rect x="999" y="254" width="1001" height="20" fill="#f6e3ae"/><path d="M0 262q80-22 170-6t190-4 200 6 190-8 250 4V600H0Z" fill="#f6e3ae"/><path d="M-1000 262H0q80-22 170-6t190-4 200 6 190-8 250 4h1000" fill="none" stroke="#fff" stroke-width="10" opacity=".8"/>';
    s += '<g fill="#eacf8c"><ellipse cx="200" cy="440" rx="40" ry="6"/><ellipse cx="520" cy="560" rx="60" ry="7"/><ellipse cx="760" cy="330" rx="34" ry="5"/><ellipse cx="60" cy="330" rx="30" ry="5"/></g>';
    s += '<g transform="translate(850 470)"><ellipse cx="0" cy="96" rx="80" ry="12" fill="#eacf8c"/><g transform="translate(-78 -70) scale(1.6)">' + O.poubelle + '</g></g>';
    objets.forEach(function (o, i) {
      s += '<g class="cible ' + (o.animal ? 'animal' : 'dechet') + '" data-id="p' + i + '" data-type="' + (o.animal ? 'animal' : 'dechet') + '" data-nom="' + o.d + '" tabindex="0" role="button" aria-label="' + o.nom + '" style="--x:' + (850 - o.x) + 'px;--y:' + (470 - o.y) + 'px">' +
        '<g class="corps"><ellipse cx="' + o.x + '" cy="' + (o.y + 40) + '" rx="34" ry="6" fill="#d9bd74" opacity=".7"/><g class="lui">' + pose(o.d, o.x, o.y, .86).replace('scale(.86)', 'scale(.86) rotate(' + (o.r || 0) + ' 50 50)') + '</g></g><circle class="zone" cx="' + o.x + '" cy="' + o.y + '" r="56"/></g>';
    });
    return '<svg class="tableau plage-svg" viewBox="0 0 1000 600" preserveAspectRatio="xMidYMid meet">' + s + '</svg>';
  }

  /* ================= Le jardin (planter) ================= */
  function jardin(xs) {
    var s = '<rect x="-1000" y="-1200" width="3000" height="1800" class="ciel-jardin"/><circle cx="870" cy="90" r="46" fill="#ffd94d"/><g fill="#fff"><ellipse cx="220" cy="90" rx="74" ry="20"/><ellipse cx="192" cy="76" rx="38" ry="21"/><ellipse cx="250" cy="70" rx="44" ry="25"/></g>';
    s += '<path d="M-1000 1500V330H0c160-50 330-30 500-6s340-30 500 0h1000v1170Z" fill="#b9dba0"/><path class="pre" d="M-1000 1500V420H0c200-34 380-20 560-4s300-20 440-6h1000v1090Z"/>';
    s += '<g class="oiseaux-jardin" fill="none" stroke="#33414d" stroke-width="5" stroke-linecap="round"><path d="M380 150q12-16 24 0q12-16 24 0"/><path d="M500 110q10-13 20 0q10-13 20 0"/><path d="M610 170q10-13 20 0q10-13 20 0"/></g>';
    xs.forEach(function (x, i) {
      var y = 470;
      s += '<g class="cible coin" data-id="a' + i + '" data-etat="0" tabindex="0" role="button" aria-label="Coin de terre ' + (i + 1) + '">' +
        '<ellipse cx="' + x + '" cy="' + (y + 6) + '" rx="70" ry="20" fill="#000" opacity=".1"/>' +
        '<g class="e0"><path d="M' + (x - 58) + ' ' + (y + 8) + 'c8-36 36-44 58-44s50 8 58 44Z" fill="#8a6547"/><path d="M' + (x - 30) + ' ' + (y - 8) + 'q10-8 20 0M' + (x + 8) + ' ' + (y - 16) + 'q10-8 20 0" stroke="#6b4a33" stroke-width="4" fill="none" stroke-linecap="round"/></g>' +
        '<g class="e1"><ellipse cx="' + x + '" cy="' + y + '" rx="54" ry="17" fill="#4a3324"/><path d="M' + (x + 36) + ' ' + (y + 6) + 'c4-20 18-26 30-26s22 8 24 26Z" fill="#8a6547"/></g>' +
        '<g class="e2"><path d="M' + x + ' ' + (y + 2) + 'v-46" stroke="#4f9a52" stroke-width="7" stroke-linecap="round"/><path d="M' + x + ' ' + (y - 24) + 'c-22-2-32-14-32-28 18 0 32 10 32 28ZM' + x + ' ' + (y - 36) + 'c18-2 26-12 26-24-15 0-26 9-26 24Z" fill="#6fbb52"/><path d="M' + (x - 44) + ' ' + (y + 8) + 'c6-12 22-16 44-16s38 4 44 16Z" fill="#6b4a33"/></g>' +
        '<g class="e3"><rect x="' + (x - 11) + '" y="' + (y - 110) + '" width="22" height="118" rx="7" fill="#8a6547"/><circle cx="' + x + '" cy="' + (y - 176) + '" r="66" fill="' + ['#4fa544', '#5fb651', '#3f9440'][i % 3] + '"/><circle cx="' + (x - 46) + '" cy="' + (y - 130) + '" r="44" fill="' + ['#5fb651', '#3f9440', '#4fa544'][i % 3] + '"/><circle cx="' + (x + 46) + '" cy="' + (y - 134) + '" r="46" fill="' + ['#3f9440', '#4fa544', '#5fb651'][i % 3] + '"/>' +
        (i % 2 ? '<g fill="#f0705a"><circle cx="' + (x - 30) + '" cy="' + (y - 150) + '" r="8"/><circle cx="' + (x + 24) + '" cy="' + (y - 190) + '" r="8"/><circle cx="' + (x + 40) + '" cy="' + (y - 120) + '" r="8"/></g>' : '<g fill="#fff6c8"><circle cx="' + (x - 26) + '" cy="' + (y - 186) + '" r="7"/><circle cx="' + (x + 30) + '" cy="' + (y - 160) + '" r="7"/><circle cx="' + (x - 44) + '" cy="' + (y - 124) + '" r="7"/></g>') +
        '<path d="M' + (x - 50) + ' ' + (y + 10) + 'c6-10 26-14 50-14s44 4 50 14Z" fill="#5fae4d"/></g>' +
        '<g class="arrose" fill="#4fb0dc"><circle cx="' + (x - 18) + '" cy="' + (y - 70) + '" r="6"/><circle cx="' + (x + 6) + '" cy="' + (y - 84) + '" r="6"/><circle cx="' + (x + 24) + '" cy="' + (y - 64) + '" r="6"/><circle cx="' + (x - 4) + '" cy="' + (y - 54) + '" r="5"/></g>' +
        '<circle class="zone" cx="' + x + '" cy="' + (y - 20) + '" r="84"/></g>';
    });
    return '<svg class="tableau jardin-svg" viewBox="0 0 1000 600" preserveAspectRatio="xMidYMid meet">' + s + '</svg>';
  }

  /* ================= La petite ville du courant (mission 7 ans) ================= */
  function quartier() {
    var s = '<rect class="q-ciel" x="-600" y="-600" width="1600" height="900"/><circle class="q-soleil" cx="330" cy="54" r="26" fill="#ffd94d"/><g class="q-lune"><circle cx="330" cy="54" r="22" fill="#fdf3c8"/><circle cx="319" cy="46" r="19" class="q-ciel"/></g>';
    s += '<g class="q-vent" stroke="#fff" stroke-width="4" fill="none" stroke-linecap="round"><path d="M30 60h60q14 0 14-12t-12-10"/><path d="M50 84h80q12 0 12 10t-10 10"/><path d="M20 108h40"/></g>';
    s += '<g class="q-fumee" fill="#55595d"><circle cx="52" cy="112" r="14"/><circle cx="66" cy="90" r="17"/><circle cx="86" cy="66" r="20"/></g>';
    s += '<rect x="40" y="124" width="22" height="80" fill="#6d7782"/><rect x="20" y="170" width="70" height="50" fill="#8f9aa5"/>';
    s += '<rect x="-600" y="216" width="1600" height="700" fill="#5fae4d"/>';
    var b = [[110, 60, 96, '#ee8a6c'], [176, 50, 130, '#8fcbee'], [232, 64, 80, '#f8dc8c'], [302, 54, 110, '#cfa8e6']], k, i, j, f = '';
    for (k = 0; k < 4; k++) {
      s += '<rect x="' + b[k][0] + '" y="' + (220 - b[k][2]) + '" width="' + b[k][1] + '" height="' + b[k][2] + '" fill="' + b[k][3] + '"/>';
      for (j = 0; j < Math.floor(b[k][2] / 28); j++) for (i = 0; i < Math.floor(b[k][1] / 22); i++) f += 'M' + (b[k][0] + 8 + i * 22) + ' ' + (228 - b[k][2] + j * 28) + 'h12v16h-12Z';
    }
    s += '<rect class="q-nuit" x="-600" y="-600" width="1600" height="1600"/><path class="q-fenetres" d="' + f + '"/>';
    return '<svg class="quartier" viewBox="0 0 400 260" preserveAspectRatio="xMidYMax meet" aria-hidden="true">' + s + '</svg>';
  }

  /* La mare du 7 ans : un bandeau qui change d'état (abimee, reparee) */
  function mare() {
    var s = '<rect x="-1000" y="-500" width="3000" height="1200" fill="#cfeed0"/><rect class="m-eau" x="60" y="30" width="880" height="84" rx="42"/>';
    s += '<g class="m-plantes"><g stroke="#4f9a52" stroke-width="5" stroke-linecap="round" fill="none"><path d="M112 104V34M130 108V52M872 104V30M892 108V54M150 106c-2-18-8-26-16-32"/></g><g fill="#7a5540"><rect x="107" y="22" width="10" height="26" rx="5"/><rect x="867" y="18" width="10" height="26" rx="5"/><rect x="887" y="42" width="10" height="22" rx="5"/></g><ellipse cx="800" cy="92" rx="22" ry="8" fill="#3f8a45"/><circle cx="800" cy="88" r="5" fill="#f6a0b6"/><ellipse cx="196" cy="84" rx="18" ry="7" fill="#3f8a45"/></g>';
    s += '<g class="m-plantes"><g transform="translate(232 36) scale(.72)">' + O.algue.replace(MARE, '') + '</g></g>';
    s += '<g class="m-vie"><g transform="translate(372 40) scale(.6)">' + O.tetard.replace(MARE, '') + '</g><g transform="translate(500 34) scale(.72)">' + O.perche.replace(MARE, '') + '</g><g transform="translate(660 2) scale(1.08)">' + O.heron.replace(MARE, '') + '</g></g>';
    s += '<g class="m-dechets"><g transform="translate(318 58) scale(.4) rotate(60 50 50)">' + O.canette + '</g><g transform="translate(452 66) scale(.42) rotate(-70 50 50)">' + O.bouteillePlastique + '</g><g transform="translate(610 62) scale(.4)">' + O.sacPlastique + '</g><ellipse cx="760" cy="60" rx="46" ry="12" fill="#5a4a3a" opacity=".55"/></g>';
    return '<svg class="mare-svg" viewBox="0 0 1000 120" preserveAspectRatio="xMidYMid slice" aria-hidden="true">' + s + '</svg>';
  }

  window.G = { d: d, O: O, PALETTE: PALETTE, ville: ville, maison: maison, plage: plage, jardin: jardin, quartier: quartier, mare: mare };
})();
