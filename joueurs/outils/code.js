#!/usr/bin/env node
// CODE='le nouveau code, en minuscules' node joueurs/outils/code.js : donne l'empreinte à mettre dans parents.js (EMPREINTE). Ne jamais écrire le code lui-même dans le dépôt.
'use strict';
if (!process.env.CODE) { console.error('Il manque CODE.'); process.exit(1); }
console.log(require('crypto').pbkdf2Sync(process.env.CODE.trim().toLowerCase(), 'jeux:espace-des-parents', 300000, 32, 'sha256').toString('hex'));
