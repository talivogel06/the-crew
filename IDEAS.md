# Ideas for later

## Look and layout

The play screen is done: a table on an explorer's map, your hand at the bottom,
and drawn cards. Still to do:

- **The lobby, setup and results** have the new colors, but the old layout and
  some emoji.
- **Choose cards from your real hand.** Communicating, Scooter, Helicopter, Jeep
  and Paragliding still show a second copy of it.
- **"Your turn" in the browser tab's title**, since everyone is in a different
  place.
- **The map as the main screen between rounds**, with the stage's path and both
  markers drawn on it. This needs the map to exist first. For now the red line
  on the background is only decoration; it could become the real path.

## Four and five players

The real game is for 3 to 5 players, plus 2 with Ghost. This version stops at 3
because the original web version did, and the code has exactly three seats.

- Hands of 10 (four players) or 8 (five), and a round of that many tricks.
- Most tasks are worth a different number of spaces. Tasks 23, 56, 57 and 84,
  and the machetes, also use different numbers.
- Task 96 leaves one player a card short for the last trick.
- Special stages remove no cards with four players, and have their own
  reshuffle after trick 3 with five.
- `Seat` becomes a number out of however many are playing. Three players should
  still work exactly as now, so the existing tests are the safety net.
