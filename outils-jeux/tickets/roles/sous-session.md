# The rules of a sub-session (read once, at the start)

You work on one ticket, on your own branch `claude/ticket-X`, started from `claude/keen-pasteur-ngbxib`, where the coordinating session gathers everything.

1. Read `CLAUDE.md`, `REGLES.md`, `CONSIGNES.md`, `SAVOIR.md` (the parts that concern you), then your ticket. `node outils-jeux/tickets.js prendre X --qui="…" --touche=jeu-y`. Before touching a game: `tickets.js qui jeu-y`; if it is held, touch its files lightly or take something else.
2. What makes the work good: one true idea, understood by doing; the world shows success or failure; a mistake explains and never blocks; something real at each age (4, 7, 10 and over). Never a quiz stuck on top. Open-world games are a model for the style of play only: the goal is to learn.
3. Facts only from sources really read, noted in `outils-jeux/sources.md`. A refused site is said, not guessed. No brand, nothing that sells to children.
4. Texts in French with their English (`joueurs/textes/en/`). French elisions: `jeu-programme/outils/elisions.js` shows the kind of slip to avoid.
5. Checks: the game's own robot, `petits-ecrans`, `tous`, `voix`, `langues`, and every picture looked at by yourself: tablet 1180x820 first, then phone 390x844, French and English. Two robots at a time at most; cut long commands in parts.
6. Push only to your own branch, often: the container is temporary. Never `master`, `pre-prod` or another branch; no pull request; no forced push. The repository is public: nothing personal, no secret, no model name.
7. At the end: merge `origin/claude/keen-pasteur-ngbxib`, check again, push, `tickets.js finir` or `rendre` with where you stand, then one short message to the coordinating session (`send_message`, `session_id` "@parent"), twelve lines at most: what one can do now, what passed, what was not verified. Answer and write in English.
