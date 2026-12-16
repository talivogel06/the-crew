# Ideas for later

## Look and layout

Agreed, but waiting until the game itself works better. Start with a mockup of
the play screen, for desktop and phone, before changing the app.

### Layout first

The screen is a stack of similar boxes, and on a phone you have to scroll past
most of them to reach your hand.

- **A table.** The trick in the middle, the other two players on either side,
  and your hand pinned to the bottom.
- **Communicated cards in front of their owner**, with the token on them,
  instead of in a separate box.
- **Choose cards from your real hand.** Scooter, Helicopter, Jeep and
  Paragliding show a second copy of it.
- **One slim bar** for the space, task, tokens and trick number. Tap for the
  full rule.

### Then the style

- **An explorer's journal** instead of dark blue: parchment, wood, ink and torn
  paper. Inspired by the logbook, but with original art.
- **Cleaner cards:** bigger numbers, no cramped "YELLOW3" labels, and drawn
  symbols instead of emoji, which look different on every device.
- **Movement:** cards slide to the table, and the winner collects the trick.
- **A clear "your turn" cue**, including in the browser tab's title, since
  everyone is in a different place.
- **The map as the main screen between rounds**, with the path and both markers
  drawn on it. This needs the map to exist first.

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
