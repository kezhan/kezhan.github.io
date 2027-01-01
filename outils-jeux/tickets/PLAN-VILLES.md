# The plan for the open cities and the island (1 January 2027)

Asked by the user: many cities to choose from, free roaming on foot and by car, really interesting, **and the goal is to learn**. The great open-city games are a reference for the style of play only: no name, image, sound or character of theirs, nothing violent.

## What every piece must answer, before any code
1. What does the child learn here, and at which of the game's levels?
2. Can the child succeed without it? If yes, redo the mission: the notion must be the key, not a quiz added at the end.
3. What does the child do with their hands or feet (find, count, compare, build, carry, listen)?
4. What can a parent be told in one sentence?

## One city, one thing it teaches best
Every city also has the common base: find your way on the map, count money, obey the road, say hello in the language. The ideas below are to be checked in sources before use (`outils-jeux/sources.md`).

| City | Its own subject | The mission that needs it |
|---|---|---|
| Paris (there) | History in layers, the river | Put the monuments back in the order they were built |
| Luxembourg (there) | Heights and valleys, several languages | Choose the way down that is not too steep; help somebody in their language |
| La Défense | Height, floors, symmetry | Find a tower's height from one floor and the number of floors |
| Rome | Roman numerals, the arch | Read a date carved in stone; rebuild an arch |
| London | Driving on the left, the clock | Cross after looking the right way; be on time |
| Berlin | A city divided, then joined again | Two friends, one on each side: tell what changed |
| Seville | Heat and shade, tiles and patterns | Cross at noon by staying in the shade; finish a tiling |
| Oslo | Long and short days, the sea and the snow | Compare the same hour in two seasons |
| Beijing | North and south, symmetry, first characters | Follow the axis with a compass |
| Shanghai | The river, old and new, large numbers | Compare heights on both banks |
| Tokyo | The railway, earthquakes | Read a line map; see why a tower may sway |
| Wenzhou | The river and its bridges, trade | Load a boat without sinking it |

## The order, and what must be true to go on
In every city, no car ever goes through another one: robot parts `trafic` (Paris) and `trafic2` (Luxembourg) of `jeu-ville/outils/jouer.js`; add one line for each new city.

Each step ends with pictures looked at on a tablet and a phone, the robots, and a walk through the eyes of the character.

1. **The base**: a city is data, and a map to choose it. Gate: Paris and Luxembourg unchanged. Session GR69, pushed, still to be rechecked when merged.
2. **Two pilots, one on each side**: La Défense (GR69) and Beijing (GR43), complete: monuments, streets, own subject, one mission from the table, French and English. Gate: a child of 6 knows what to do in the first minute; about 3 MB; nothing floats. **No third new city before both pilots are merged and looked at.**
3. **Missions and surprises** (GR40, then GR45), written so that they work in any city. Gate: each mission has its notion and level in GR40.md.
4. **The next four**: Rome and London (GR69), Shanghai and Tokyo (GR43), one at a time each.
5. **The last four**: Berlin, Seville, Oslo (GR69), Wenzhou (GR43). The Jardin d'Acclimatation, as a place of Paris, comes with step 4.
6. **The island** goes at its own pace (D14): first the village, then the next places along the road. It uses the same gestures as the city: walk, drive, change view.

In the background, by the coordinating session: the rooms (GR67, twelve kinds left), the steep slopes of Luxembourg (GR70), merging and rechecking.

## Who touches which files
- GR69: `villes/liste.js`, `choix.js`, the build tools. GR43: its own city files. GR40 and GR45: missions, weather, daily things. Coordinator: `interieurs.js`, `boutiques.js`, `varie.js`, and slopes in `sol.js`.
- `jeu.js` and `index.html` belong to everybody: small edits, pushed often, never a rewrite.

## What could go wrong
- **Too heavy for a tablet**: measure draws and triangles at each step; fewer things rather than slower. A real tablet has not been tried.
- **Many cities, all alike**: a city without its own subject and mission does not count as done.
- **Wrong facts**: no source read, no sentence.
- **The usage limit**: seven sessions at most; each pushes at every step, so that nothing is lost.
