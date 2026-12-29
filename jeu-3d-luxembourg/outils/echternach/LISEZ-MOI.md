# Echternach: how it is made

- **Files**: `donnees/echternach.json`, `outils/echternach/` (`releve.py` measures the photo and the laser survey, `plan.py` holds the hand-drawn zones, `ville.py` builds the model and bakes the light, about 3 minutes with Blender's Python module), `echternach3d.js`, `objets-echternach.js`, `monde-echternach.js`, `secrets-echternach.js`, `echternach.js`.
- **Walking**: `Chemin.large` (in `chemin.js`) finds ways one cell away from the walls. Without it the walker stopped against corners.
- **To rebuild**: `python3 outils/echternach/ville.py --spp=48`, then `node verifier.js` (ways, hiding places, width of the river, weight).
- **Not done, left open**: the web sources were read through search extracts, not opened (this session's network refuses those sites): someone should open them once and compare with `sources.md`; the Denzelt carries six statues and we draw two; the inside of the crypt is not built (the page says to go and see its fountain).
