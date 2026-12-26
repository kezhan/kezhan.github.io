#!/usr/bin/env node
// node jeu-3d-cubes/verifier.js : contrôle les trente défis sans navigateur (tout est dans outils/verifier_defis.mjs). Code de sortie 1 au moindre échec.
import('./outils/verifier_defis.mjs').catch(function (e) { console.error(e); process.exit(1); });
