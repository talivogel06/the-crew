// =========================================================================
// FIREBASE FIRESTORE REST CONFIG (Project: the-crew-9404a)
// =========================================================================
const FIREBASE_PROJECT_ID = "the-crew-9404a";
const FIRESTORE_BASE_URL = `https://firestore.googleapis.com/v1/projects/${FIREBASE_PROJECT_ID}/databases/(default)/documents/crew_rooms`;

// =========================================================================
// OFFICIAL DECK & SUITS (The Crew: Journey to the Ends of the Earth)
// =========================================================================
const SUITS = {
  pink: { label: "Pink", symbol: "■", order: 1 },
  blue: { label: "Blue", symbol: "●", order: 2 },
  green: { label: "Green", symbol: "▼", order: 3 },
  yellow: { label: "Yellow", symbol: "✖", order: 4 },
  helicopter: { label: "Heli", symbol: "🚁", order: 5 }
};

function buildOfficialDeck() {
  const deck = [];
  ["pink", "blue", "green", "yellow"].forEach(suit => {
    for (let val = 1; val <= 9; val++) {
      let icon = "";
      // Exact stage-space card symbols:
      // Scooter: Blue 1 | Skis: Blue 7
      // Bicycles: Yellow 1, 3, 6 | Green 5, 9 | Blue 4
      // Machetes: Yellow 5, 8 | Blue 3 | Green 4, 6 | Pink 2, 7
      if (suit === "blue" && val === 1) icon = "🛴";
      else if (suit === "blue" && val === 7) icon = "🎿";
      else if (
        (suit === "yellow" && [1, 3, 6].includes(val)) ||
        (suit === "green" && [5, 9].includes(val)) ||
        (suit === "blue" && val === 4)
      ) icon = "🚲";
      else if (
        (suit === "yellow" && [5, 8].includes(val)) ||
        (suit === "blue" && val === 3) ||
        (suit === "green" && [4, 6].includes(val)) ||
        (suit === "pink" && [2, 7].includes(val))
      ) icon = "🗡️";

      deck.push({ id: `${suit}-${val}`, suit, value: val, icon });
    }
  });
  for (let val = 1; val <= 4; val++) {
    deck.push({ id: `helicopter-${val}`, suit: "helicopter", value: val, icon: "🚁" });
  }
  return deck;
}

function sortCards(cards) {
  return [...cards].sort((a, b) => {
    if (SUITS[a.suit].order !== SUITS[b.suit].order) {
      return SUITS[a.suit].order - SUITS[b.suit].order;
    }
    return a.value - b.value;
  });
}

function shuffle(arr) {
  const a = [...arr];
  for (let i = a.length - 1; i > 0; i--) {
    const j = Math.floor(Math.random() * (i + 1));
    [a[i], a[j]] = [a[j], a[i]];
  }
  return a;
}

// =========================================================================
// CLIENT & ROOM STATE
// =========================================================================
let localMode = false;
let roomCode = null;
let myPlayerId = localStorage.getItem("crew_pid") || ("p_" + Math.random().toString(36).slice(2, 9));
localStorage.setItem("crew_pid", myPlayerId);

let roomState = null;
let pollTimer = null;
let selectedTransferCardId = null;

// =========================================================================
// FIRESTORE REST SYNC
// =========================================================================
function toFirestoreValue(val) {
  if (val === null || val === undefined) return { nullValue: null };
  if (typeof val === "boolean") return { booleanValue: val };
  if (typeof val === "number") return Number.isInteger(val) ? { integerValue: String(val) } : { doubleValue: val };
  if (typeof val === "string") return { stringValue: val };
  if (Array.isArray(val)) return { arrayValue: { values: val.map(toFirestoreValue) } };
  if (typeof val === "object") {
    const fields = {};
    for (const [k, v] of Object.entries(val)) {
      fields[k] = toFirestoreValue(v);
    }
    return { mapValue: { fields } };
  }
  return { stringValue: String(val) };
}

function fromFirestoreValue(obj) {
  if (!obj) return null;
  if ("nullValue" in obj) return null;
  if ("booleanValue" in obj) return obj.booleanValue;
  if ("integerValue" in obj) return Number(obj.integerValue);
  if ("doubleValue" in obj) return Number(obj.doubleValue);
  if ("stringValue" in obj) return obj.stringValue;
  if ("arrayValue" in obj) return (obj.arrayValue.values || []).map(fromFirestoreValue);
  if ("mapValue" in obj) {
    const out = {};
    const fields = obj.mapValue.fields || {};
    for (const [k, v] of Object.entries(fields)) {
      out[k] = fromFirestoreValue(v);
    }
    return out;
  }
  return null;
}

async function saveRoomState(newState) {
  newState.updatedAt = Date.now();
  roomState = newState;
  render();

  if (localMode) {
    localStorage.setItem(`crew_local_${roomCode}`, JSON.stringify(newState));
    return;
  }

  try {
    const body = JSON.stringify({ fields: toFirestoreValue(newState).mapValue.fields });
    const res = await fetch(`${FIRESTORE_BASE_URL}/${roomCode}`, {
      method: "PATCH",
      headers: { "Content-Type": "application/json" },
      body
    });
    if (!res.ok) throw new Error(`HTTP ${res.status}`);
    clearError();
  } catch (err) {
    showError("Sync warning: Could not reach Firestore. Open this on your live GitHub Pages URL and verify Firestore Test Mode is enabled.");
  }
}

async function fetchRoomState(code) {
  if (localMode) {
    const raw = localStorage.getItem(`crew_local_${code}`);
    return raw ? JSON.parse(raw) : null;
  }
  const res = await fetch(`${FIRESTORE_BASE_URL}/${code}`);
  if (res.status === 404) return null;
  if (!res.ok) throw new Error(`HTTP ${res.status}`);
  const doc = await res.json();
  return fromFirestoreValue({ mapValue: { fields: doc.fields || {} } });
}

function startPolling() {
  if (pollTimer) clearInterval(pollTimer);
  if (localMode) return;
  pollTimer = setInterval(async () => {
    if (!roomCode) return;
    try {
      const latest = await fetchRoomState(roomCode);
      if (latest && (!roomState || latest.updatedAt > roomState.updatedAt)) {
        roomState = latest;
        render();
      }
    } catch (_) {}
  }, 1300);
}

// =========================================================================
// LOBBY ACTIONS
// =========================================================================
function getPlayerName() {
  const n = document.getElementById("playerNameInput").value.trim();
  return n || "Crew " + Math.floor(10 + Math.random() * 89);
}

async function createOnlineRoom() {
  clearError();
  localMode = false;
  const name = getPlayerName();
  const chars = "ABCDEFGHJKLMNPQRSTUVWXYZ23456789";
  roomCode = Array.from({ length: 5 }, () => chars[Math.floor(Math.random() * chars.length)]).join("");

  const initial = {
    code: roomCode,
    phase: "setup",
    players: [{ id: myPlayerId, name, seat: 0, hand: [], tricksWon: 0, reserveCard: null, jeepSubmitted: [] }],
    settings: {
      mode: "standard",
      fogX: 6,
      taskNote: "",
      allowTransfers: true,
      strictComm: true
    },
    game: null,
    updatedAt: Date.now()
  };

  await saveRoomState(initial);
  startPolling();
}

async function joinOnlineRoom() {
  clearError();
  localMode = false;
  const code = document.getElementById("roomCodeInput").value.trim().toUpperCase();
  if (!code) return showError("Please enter a 5-character room code.");
  const name = getPlayerName();

  try {
    const existing = await fetchRoomState(code);
    if (!existing) return showError(`Room "${code}" not found.`);
    roomCode = code;

    const already = existing.players.find(p => p.id === myPlayerId);
    if (!already) {
      if (existing.players.length >= 3) {
        return showError("This room already has 3 crew members.");
      }
      existing.players.push({
        id: myPlayerId,
        name,
        seat: existing.players.length,
        hand: [],
        tricksWon: 0,
        reserveCard: null,
        jeepSubmitted: []
      });
      await saveRoomState(existing);
    } else {
      roomState = existing;
      render();
    }
    startPolling();
  } catch (err) {
    showError("Could not connect to Firestore to join room.");
  }
}

function startLocalPassAndPlay() {
  clearError();
  localMode = true;
  roomCode = "LOCAL";
  const p1Name = getPlayerName();
  myPlayerId = "seat_0";

  const initial = {
    code: "LOCAL",
    phase: "setup",
    players: [
      { id: "seat_0", name: p1Name, seat: 0, hand: [], tricksWon: 0, reserveCard: null, jeepSubmitted: [] },
      { id: "seat_1", name: "Crewmate 2", seat: 1, hand: [], tricksWon: 0, reserveCard: null, jeepSubmitted: [] },
      { id: "seat_2", name: "Crewmate 3", seat: 2, hand: [], tricksWon: 0, reserveCard: null, jeepSubmitted: [] }
    ],
    settings: {
      mode: "standard",
      fogX: 6,
      taskNote: "",
      allowTransfers: true,
      strictComm: true
    },
    game: null,
    updatedAt: Date.now()
  };
  saveRoomState(initial);
}

async function addTestSeat() {
  if (!roomState || roomState.players.length >= 3) return;
  const idx = roomState.players.length;
  roomState.players.push({
    id: `sim_${idx}_${Date.now()}`,
    name: `Crewmate ${idx + 1}`,
    seat: idx,
    hand: [],
    tricksWon: 0,
    reserveCard: null,
    jeepSubmitted: []
  });
  await saveRoomState(roomState);
}

function leaveRoom() {
  if (pollTimer) clearInterval(pollTimer);
  roomCode = null;
  roomState = null;
  render();
}

function onRoundModeChange() {
  const mode = document.getElementById("roundModeSelect").value;
  document.getElementById("fogOptionsRow").classList.toggle("hidden", mode !== "fog_draw");
}

// =========================================================================
// DEALING & OFFICIAL SPECIAL ROUND MODIFIERS
// =========================================================================
async function dealNewRound() {
  if (!roomState || roomState.players.length !== 3) {
    return showError("Exactly 3 crew members are required before dealing.");
  }
  clearError();

  const mode = document.getElementById("roundModeSelect").value;
  const fogX = Math.max(3, Math.min(12, parseInt(document.getElementById("fogHandSizeInput").value, 10) || 6));
  const taskNote = document.getElementById("taskNoteInput").value.trim();
  const allowTransfers = document.getElementById("chkAllowTransfers").checked;
  const strictComm = document.getElementById("chkStrictComm").checked;

  roomState.settings = { mode, fogX, taskNote, allowTransfers, strictComm };

  let deck = shuffle(buildOfficialDeck());
  let removedCards = [];
  let drawPile = [];

  if (mode === "special_33") {
    const nonHeli4 = deck.filter(c => c.id !== "helicopter-4");
    removedCards = nonHeli4.slice(0, 7);
    const removedIds = new Set(removedCards.map(c => c.id));
    deck = shuffle(deck.filter(c => !removedIds.has(c.id)));
  }

  const hands = [[], [], []];

  if (mode === "fog_draw") {
    const heli4Idx = deck.findIndex(c => c.id === "helicopter-4");
    const heli4 = deck.splice(heli4Idx, 1)[0];
    const guideSeat = Math.floor(Math.random() * 3);
    hands[guideSeat].push(heli4);

    for (let s = 0; s < 3; s++) {
      while (hands[s].length < fogX) {
        hands[s].push(deck.pop());
      }
    }
    if (deck.length > 0) {
      hands[guideSeat].push(deck.pop());
    }
    drawPile = deck;
  } else {
    const startSeat = Math.floor(Math.random() * 3);
    deck.forEach((card, i) => {
      hands[(startSeat + i) % 3].push(card);
    });
  }

  let guideSeat = 0;
  hands.forEach((h, idx) => {
    if (h.some(c => c.id === "helicopter-4")) guideSeat = idx;
  });

  roomState.players.forEach((p, idx) => {
    p.seat = idx;
    p.hand = sortCards(hands[idx]);
    p.tricksWon = 0;
    p.reserveCard = null;
    p.jeepSubmitted = [];
  });

  const totalTricks = mode === "special_33" ? 11 : 13;

  roomState.phase = "playing";
  roomState.game = {
    guideSeat,
    turnSeat: guideSeat,
    trickNumber: 1,
    totalTricks,
    currentTrick: [],
    lastTrick: [],
    removedCards: sortCards(removedCards),
    drawPile,
    commTokens: [
      { index: 0, used: false, bySeat: null },
      { index: 1, used: false, bySeat: null },
      { index: 2, used: false, bySeat: null }
    ],
    communicatedCards: [],
    secretTileDraw: null,
    pendingSpecialAction: null,
    trickPause: false
  };

  if (mode === "scooter_swap") {
    const scooterHolder = roomState.players.find(p => p.hand.some(c => c.id === "blue-1"));
    if (scooterHolder) {
      roomState.game.pendingSpecialAction = {
        type: "scooter",
        actorSeat: scooterHolder.seat,
        description: `${scooterHolder.name} holds the Scooter (Blue 1) and must secretly swap 1 card with a crewmate before Trick 1 (Helicopter 4 cannot be exchanged).`
      };
    }
  } else if (mode === "paragliding") {
    roomState.game.pendingSpecialAction = {
      type: "paragliding_init",
      description: "Paragliding Space: Each crew member must place 1 card face down in front of them before Trick 1 (played on the final trick)."
    };
  }

  await saveRoomState(roomState);
}

async function returnToSetup() {
  if (!roomState) return;
  roomState.phase = "setup";
  roomState.game = null;
  await saveRoomState(roomState);
}

// =========================================================================
// SECRET 2-PLAYER TILE DRAW (Custom Range, Private to Those 2 Players)
// =========================================================================
function openTileDrawModal() {
  if (!roomState || !roomState.game) return;
  const me = getMyPlayer();
  const selA = document.getElementById("tilePlayerASelect");
  const selB = document.getElementById("tilePlayerBSelect");
  selA.innerHTML = "";
  selB.innerHTML = "";

  roomState.players.forEach(p => {
    const optA = document.createElement("option");
    optA.value = p.seat;
    optA.textContent = p.name;
    selA.appendChild(optA);

    const optB = document.createElement("option");
    optB.value = p.seat;
    optB.textContent = p.name;
    selB.appendChild(optB);
  });

  // Default Player 1 to current viewer, Player 2 to next player
  selA.value = me ? me.seat : 0;
  selB.value = ((me ? me.seat : 0) + 1) % roomState.players.length;

  document.getElementById("tileDrawModal").classList.remove("hidden");
}

async function executeSecretTileDraw() {
  const seatA = parseInt(document.getElementById("tilePlayerASelect").value, 10);
  const seatB = parseInt(document.getElementById("tilePlayerBSelect").value, 10);
  const minVal = parseInt(document.getElementById("tileMinInput").value, 10);
  const maxVal = parseInt(document.getElementById("tileMaxInput").value, 10);

  if (seatA === seatB) {
    return showError("Please choose two different crew members to draw tiles.");
  }
  if (isNaN(minVal) || isNaN(maxVal) || maxVal - minVal < 1) {
    return showError("Tile range must include at least 2 numbers (e.g., 1 to 5, or 2 to 4).");
  }
  clearError();

  const pool = [];
  for (let n = minVal; n <= maxVal; n++) {
    pool.push(n);
  }
  const shuffledPool = shuffle(pool);

  roomState.game.secretTileDraw = {
    min: minVal,
    max: maxVal,
    assignments: [
      { seat: seatA, name: roomState.players[seatA].name, tile: shuffledPool[0] },
      { seat: seatB, name: roomState.players[seatB].name, tile: shuffledPool[1] }
    ]
  };

  closeModal("tileDrawModal");
  await saveRoomState(roomState);
}

async function clearTileDraw() {
  if (!roomState || !roomState.game) return;
  roomState.game.secretTileDraw = null;
  await saveRoomState(roomState);
}

// =========================================================================
// TRICK-TAKING & CARD PLAY VALIDATION
// =========================================================================
function getMyPlayer() {
  if (!roomState) return null;
  return roomState.players.find(p => p.id === myPlayerId) || roomState.players[0];
}

function isCardLegalToPlay(player, card) {
  const g = roomState.game;
  if (!g || g.trickPause || g.pendingSpecialAction) return false;
  if (g.turnSeat !== player.seat) return false;

  if (roomState.settings.mode === "paragliding" && g.trickNumber === g.totalTricks) {
    return player.reserveCard && card.id === player.reserveCard.id;
  }

  if (g.currentTrick.length > 0) {
    const leadSuit = g.currentTrick[0].card.suit;
    const hasLeadSuit = player.hand.some(c => c.suit === leadSuit);
    if (hasLeadSuit && card.suit !== leadSuit) return false;
  }
  return true;
}

function determineTrickWinner(trick) {
  const helis = trick.filter(t => t.card.suit === "helicopter");
  if (helis.length > 0) {
    return helis.reduce((best, cur) => (cur.card.value > best.card.value ? cur : best));
  }
  const leadSuit = trick[0].card.suit;
  const followers = trick.filter(t => t.card.suit === leadSuit);
  return followers.reduce((best, cur) => (cur.card.value > best.card.value ? cur : best));
}

async function playCard(cardId) {
  const me = getMyPlayer();
  const g = roomState.game;
  if (!me || !g) return;

  let cardObj = me.hand.find(c => c.id === cardId);
  let fromReserve = false;

  if (!cardObj && roomState.settings.mode === "paragliding" && g.trickNumber === g.totalTricks && me.reserveCard?.id === cardId) {
    cardObj = me.reserveCard;
    fromReserve = true;
  }

  if (!cardObj || !isCardLegalToPlay(me, cardObj)) {
    return showError("Illegal play: You must follow the opening suit if you have one.");
  }
  clearError();

  if (fromReserve) {
    me.reserveCard = null;
  } else {
    me.hand = me.hand.filter(c => c.id !== cardId);
  }

  const commEntry = g.communicatedCards.find(c => c.seat === me.seat && c.card.id === cardId && !c.played);
  if (commEntry) commEntry.played = true;

  g.currentTrick.push({
    seat: me.seat,
    playerId: me.id,
    playerName: me.name,
    card: cardObj
  });

  if (g.currentTrick.length < 3) {
    g.turnSeat = (me.seat + 1) % 3;
    await saveRoomState(roomState);
    return;
  }

  g.trickPause = true;
  await saveRoomState(roomState);

  setTimeout(async () => {
    if (!roomState || !roomState.game) return;
    const game = roomState.game;
    const winnerPlay = determineTrickWinner(game.currentTrick);
    const winnerPlayer = roomState.players.find(p => p.seat === winnerPlay.seat);
    if (winnerPlayer) winnerPlayer.tricksWon += 1;

    const completedTrick = [...game.currentTrick];
    game.lastTrick = completedTrick;
    game.currentTrick = [];
    game.trickPause = false;
    game.turnSeat = winnerPlay.seat;

    const mode = roomState.settings.mode;

    if (mode === "fog_draw" && game.drawPile.length > 0) {
      for (let offset = 0; offset < 3; offset++) {
        const s = (winnerPlay.seat + offset) % 3;
        if (game.drawPile.length > 0) {
          const drawn = game.drawPile.pop();
          roomState.players[s].hand = sortCards([...roomState.players[s].hand, drawn]);
        }
      }
    }

    if (mode === "skis_pass" && completedTrick.some(t => t.card.id === "blue-7")) {
      const oldHands = roomState.players.map(p => [...p.hand]);
      roomState.players.forEach((p, idx) => {
        const fromSeat = (idx + 2) % 3;
        p.hand = sortCards(oldHands[fromSeat]);
      });
      game.communicatedCards.forEach(cc => {
        if (!cc.played) cc.seat = (cc.seat + 1) % 3;
      });
      showAlert("🎿 Skis (Blue 7) played! All crew members passed their entire hands to the left.");
    }

    if (mode === "helicopter_pass" && completedTrick.some(t => t.card.suit === "helicopter") && roomState.players[0].hand.length > 0) {
      const chosenToPass = roomState.players.map(p => {
        const commIds = new Set(game.communicatedCards.filter(c => c.seat === p.seat && !c.played).map(c => c.card.id));
        const nonComm = p.hand.filter(c => !commIds.has(c.id));
        const pool = nonComm.length > 0 ? nonComm : p.hand;
        return pool[Math.floor(Math.random() * pool.length)];
      });
      roomState.players.forEach((p, idx) => {
        p.hand = p.hand.filter(c => c.id !== chosenToPass[idx].id);
      });
      roomState.players.forEach((p, idx) => {
        const receiveFrom = (idx + 2) % 3;
        p.hand = sortCards([...p.hand, chosenToPass[receiveFrom]]);
      });
      showAlert("🚁 Helicopter played! Each crew member passed 1 card to the left.");
    }

    if (mode === "jeep_shuffle" && game.trickNumber === 3) {
      game.pendingSpecialAction = {
        type: "jeep",
        description: "🚙 Jeep Space (After Trick 3): Each crew member must submit 2 non-communicated cards to be shuffled and dealt back."
      };
    }

    if (game.trickNumber < game.totalTricks) {
      game.trickNumber += 1;
    } else {
      showAlert(`🏁 Round Complete! All ${game.totalTricks} tricks played. Click "New Round" to start the next round.`);
    }

    await saveRoomState(roomState);
  }, 1600);
}

// =========================================================================
// COMMUNICATION RULES
// =========================================================================
function getValidCommPositions(hand, card) {
  if (card.suit === "helicopter") return [];
  const sameSuit = hand.filter(c => c.suit === card.suit).sort((a, b) => a.value - b.value);
  if (sameSuit.length === 1) return ["middle"];
  const positions = [];
  if (sameSuit[sameSuit.length - 1].id === card.id) positions.push("top");
  if (sameSuit[0].id === card.id) positions.push("bottom");
  return positions;
}

function openCommModal() {
  const me = getMyPlayer();
  const g = roomState.game;
  if (!me || !g) return;

  if (roomState.settings.strictComm) {
    if (g.currentTrick.length > 0) {
      return showError("Rulebook: Communication is only allowed BEFORE a trick begins, never during a trick.");
    }
    if (!g.commTokens.find(t => !t.used)) {
      return showError("All 3 shared communication tokens have already been used this round.");
    }
  }

  document.getElementById("commPositionChoice").classList.add("hidden");
  const container = document.getElementById("commEligibleCards");
  container.innerHTML = "";

  me.hand.forEach(card => {
    const validPos = getValidCommPositions(me.hand, card);
    const alreadyComm = g.communicatedCards.some(c => c.card.id === card.id);
    const canComm = validPos.length > 0 && !alreadyComm;

    const el = createCardElement(card, canComm);
    if (!canComm) el.classList.add("unplayable");
    if (canComm) {
      el.onclick = () => selectCardForComm(card, validPos);
    }
    container.appendChild(el);
  });

  document.getElementById("commModal").classList.remove("hidden");
}

function selectCardForComm(card, validPos) {
  const posBox = document.getElementById("commPositionChoice");
  const btnBox = document.getElementById("commPositionButtons");
  posBox.classList.remove("hidden");
  btnBox.innerHTML = "";

  const labels = {
    top: "▲ Top (Highest)",
    middle: "◆ Middle (Only)",
    bottom: "▼ Bottom (Lowest)"
  };

  validPos.forEach(pos => {
    const b = document.createElement("button");
    b.className = "btn-emerald btn-sm";
    b.textContent = labels[pos];
    b.onclick = () => confirmCommunication(card, pos);
    btnBox.appendChild(b);
  });
}

async function confirmCommunication(card, position) {
  const me = getMyPlayer();
  const g = roomState.game;
  const token = g.commTokens.find(t => !t.used);
  if (!token) return;

  token.used = true;
  token.bySeat = me.seat;

  g.communicatedCards.push({
    seat: me.seat,
    playerName: me.name,
    card,
    position,
    played: false
  });

  closeModal("commModal");
  await saveRoomState(roomState);
}

// =========================================================================
// CARD TRANSFERS & SPECIAL SPACE ACTIONS
// =========================================================================
function openTransferModal() {
  const me = getMyPlayer();
  const g = roomState.game;
  if (!me || !g) return;
  if (!roomState.settings.allowTransfers) return showError("Card transfers are disabled for this round.");
  if (g.currentTrick.length > 0) return showError("Card transfers can only be performed before a trick begins.");

  selectedTransferCardId = null;
  const targetSel = document.getElementById("transferTargetSelect");
  targetSel.innerHTML = "";
  roomState.players.forEach(p => {
    if (p.seat !== me.seat) {
      const opt = document.createElement("option");
      opt.value = p.seat;
      opt.textContent = `${p.name} (${p.hand.length} cards)`;
      targetSel.appendChild(opt);
    }
  });

  const handBox = document.getElementById("transferHandList");
  handBox.innerHTML = "";
  me.hand.forEach(card => {
    const el = createCardElement(card, true);
    el.onclick = () => {
      selectedTransferCardId = card.id;
      [...handBox.children].forEach(c => c.classList.remove("selected"));
      el.classList.add("selected");
    };
    handBox.appendChild(el);
  });

  document.getElementById("transferModal").classList.remove("hidden");
}

async function executeCardTransfer() {
  const me = getMyPlayer();
  if (!selectedTransferCardId) return showError("Select a card from your hand first.");
  const targetSeat = parseInt(document.getElementById("transferTargetSelect").value, 10);
  const mode = document.getElementById("transferModeSelect").value;
  const targetPlayer = roomState.players.find(p => p.seat === targetSeat);
  if (!targetPlayer) return;

  const cardIdx = me.hand.findIndex(c => c.id === selectedTransferCardId);
  if (cardIdx === -1) return;
  const givenCard = me.hand.splice(cardIdx, 1)[0];

  if (mode === "swap_random" && targetPlayer.hand.length > 0) {
    const randIdx = Math.floor(Math.random() * targetPlayer.hand.length);
    const receivedCard = targetPlayer.hand.splice(randIdx, 1)[0];
    me.hand = sortCards([...me.hand, receivedCard]);
    targetPlayer.hand = sortCards([...targetPlayer.hand, givenCard]);
    showAlert(`⇄ ${me.name} and ${targetPlayer.name} swapped 1 card.`);
  } else {
    targetPlayer.hand = sortCards([...targetPlayer.hand, givenCard]);
    showAlert(`➔ ${me.name} transferred 1 card to ${targetPlayer.name}.`);
  }

  closeModal("transferModal");
  await saveRoomState(roomState);
}

async function executeScooterSwap(targetSeat, cardId) {
  const me = getMyPlayer();
  const target = roomState.players.find(p => p.seat === targetSeat);
  if (!me || !target || cardId === "helicopter-4") return;

  const myIdx = me.hand.findIndex(c => c.id === cardId);
  const validTargetCards = target.hand.filter(c => c.id !== "helicopter-4");
  if (myIdx === -1 || validTargetCards.length === 0) return;

  const myCard = me.hand.splice(myIdx, 1)[0];
  const theirCard = validTargetCards[Math.floor(Math.random() * validTargetCards.length)];
  target.hand = target.hand.filter(c => c.id !== theirCard.id);

  me.hand = sortCards([...me.hand, theirCard]);
  target.hand = sortCards([...target.hand, myCard]);

  roomState.game.pendingSpecialAction = null;
  showAlert(`🛴 Scooter Swap complete between ${me.name} and ${target.name}!`);
  await saveRoomState(roomState);
}

async function submitJeepCards(playerSeat) {
  const p = roomState.players[playerSeat];
  const g = roomState.game;
  const commIds = new Set(g.communicatedCards.filter(c => c.seat === p.seat && !c.played).map(c => c.card.id));
  const eligible = p.hand.filter(c => !commIds.has(c.id));
  const picked = eligible.slice(0, 2);
  if (picked.length < 2) return;

  p.jeepSubmitted = picked;
  p.hand = p.hand.filter(c => !picked.some(x => x.id === c.id));

  if (roomState.players.every(pl => pl.jeepSubmitted.length === 2)) {
    const pool = shuffle(roomState.players.flatMap(pl => pl.jeepSubmitted));
    roomState.players.forEach((pl, idx) => {
      pl.hand = sortCards([...pl.hand, pool[idx * 2], pool[idx * 2 + 1]]);
      pl.jeepSubmitted = [];
    });
    g.pendingSpecialAction = null;
    showAlert("🚙 Jeep Shuffle complete! Each crew member received 2 shuffled cards back.");
  }
  await saveRoomState(roomState);
}

async function setParaglidingReserve(playerSeat, cardId) {
  const p = roomState.players[playerSeat];
  const idx = p.hand.findIndex(c => c.id === cardId);
  if (idx === -1) return;
  const chosen = p.hand.splice(idx, 1)[0];
  if (p.reserveCard) p.hand = sortCards([...p.hand, p.reserveCard]);
  p.reserveCard = chosen;

  if (roomState.players.every(pl => pl.reserveCard !== null)) {
    roomState.game.pendingSpecialAction = null;
  }
  await saveRoomState(roomState);
}

function openLastTrickModal() {
  const box = document.getElementById("lastTrickCards");
  box.innerHTML = "";
  const lt = roomState?.game?.lastTrick || [];
  if (lt.length === 0) {
    box.innerHTML = `<span class="subtitle">No trick has been completed yet.</span>`;
  } else {
    lt.forEach(play => {
      const slot = document.createElement("div");
      slot.className = "trick-slot";
      slot.appendChild(createCardElement(play.card, false));
      const lbl = document.createElement("div");
      lbl.className = "trick-slot-name";
      lbl.textContent = play.playerName;
      slot.appendChild(lbl);
      box.appendChild(slot);
    });
  }
  document.getElementById("lastTrickModal").classList.remove("hidden");
}

function closeModal(id) {
  document.getElementById(id).classList.add("hidden");
}

// =========================================================================
// UI RENDERING
// =========================================================================
function createCardElement(card, playable = false, extraTag = null, commPos = null) {
  const div = document.createElement("div");
  div.className = `playing-card ${card.suit} ${playable ? "playable" : ""}`;

  if (extraTag) {
    const tag = document.createElement("span");
    tag.className = "card-reminder-pill";
    tag.textContent = extraTag;
    div.appendChild(tag);
  }

  if (commPos) {
    const badge = document.createElement("span");
    badge.className = `sonar-marker ${commPos}`;
    badge.textContent = commPos === "top" ? "▲ HIGH" : commPos === "bottom" ? "▼ LOW" : "◆ ONLY";
    div.appendChild(badge);
  }

  const suitInfo = SUITS[card.suit];
  div.innerHTML += `
    <div class="card-corner-top">
      <span>${card.value}</span>
      <span>${suitInfo.symbol}</span>
    </div>
    <div class="card-watermark">${card.icon || suitInfo.symbol}</div>
    <div class="card-corner-bottom">
      <span>${suitInfo.label}</span>
      <span>${card.value}</span>
    </div>
  `;
  return div;
}

function showAlert(msg) {
  const el = document.getElementById("globalAlert");
  el.textContent = msg;
  el.classList.remove("hidden");
}

function showError(msg) {
  const el = document.getElementById("globalError");
  el.textContent = msg;
  el.classList.remove("hidden");
}

function clearError() {
  document.getElementById("globalError").classList.add("hidden");
}

function renderSeatSwitcher(containerId) {
  const box = document.getElementById(containerId);
  box.innerHTML = "";
  if (!roomState || (!localMode && roomState.players.length < 2)) return;
  const hasSim = roomState.players.some(p => p.id.startsWith("sim_"));
  if (!localMode && !hasSim) return;

  roomState.players.forEach(p => {
    const btn = document.createElement("button");
    btn.className = `btn-sm ${p.id === myPlayerId ? "btn-amber" : "btn-ghost"}`;
    btn.textContent = `View: ${p.name}`;
    btn.onclick = () => {
      myPlayerId = p.id;
      render();
    };
    box.appendChild(btn);
  });
}

function render() {
  const lobby = document.getElementById("lobbyView");
  const setup = document.getElementById("setupView");
  const game = document.getElementById("gameView");
  const btnLeave = document.getElementById("btnLeaveRoom");

  if (!roomState) {
    lobby.classList.remove("hidden");
    setup.classList.add("hidden");
    game.classList.add("hidden");
    btnLeave.classList.add("hidden");
    return;
  }

  btnLeave.classList.remove("hidden");
  lobby.classList.add("hidden");

  if (roomState.phase === "setup") {
    setup.classList.remove("hidden");
    game.classList.add("hidden");
    renderSetupView();
  } else {
    setup.classList.add("hidden");
    game.classList.remove("hidden");
    renderGameView();
  }
}

function renderSetupView() {
  document.getElementById("displayRoomCode").textContent = roomState.code;
  document.getElementById("playerCountText").textContent = `${roomState.players.length} / 3 Crew Members Ready`;
  renderSeatSwitcher("localSeatSwitcherLobby");

  const roster = document.getElementById("rosterList");
  roster.innerHTML = "";
  for (let i = 0; i < 3; i++) {
    const p = roomState.players[i];
    const card = document.createElement("div");
    card.className = "seat-card";
    if (p) {
      card.innerHTML = `
        <div style="font-weight:800;color:#fff;">Seat ${i + 1}: ${p.name} ${p.id === myPlayerId ? "(You)" : ""}</div>
        <div class="subtitle">Connected & Ready</div>
      `;
    } else {
      card.innerHTML = `
        <div style="font-weight:700;color:#64748b;">Seat ${i + 1}: Empty</div>
        <div class="subtitle">Share code <strong>${roomState.code}</strong> with a friend</div>
      `;
    }
    roster.appendChild(card);
  }

  document.getElementById("btnDealRound").disabled = roomState.players.length !== 3;
  document.getElementById("btnAddBot").classList.toggle("hidden", roomState.players.length >= 3);
}

function renderGameView() {
  const g = roomState.game;
  const me = getMyPlayer();
  renderSeatSwitcher("localSeatSwitcherGame");

  const modeNames = {
    standard: "Standard Round (40 Cards)",
    special_33: "Special Stage (33 Cards • 7 Removed)",
    fog_draw: `In the Fog (Draw Pile: ${g.drawPile.length})`,
    scooter_swap: "Scooter Space (Blue 1 Swap)",
    helicopter_pass: "Helicopter Space (Pass 1 Left on Heli)",
    skis_pass: "Skis Space (Blue 7 Pass Hand Left)",
    jeep_shuffle: "Jeep Space (2-Card Pool After Trick 3)",
    paragliding: "Paragliding Space (Face-Down Reserve)"
  };
  document.getElementById("activeModeBadge").textContent = modeNames[roomState.settings.mode] || "Standard Round";
  document.getElementById("trickCounterBadge").textContent = `Trick ${g.trickNumber} / ${g.totalTricks}`;

  const drawBadge = document.getElementById("drawPileBadge");
  if (roomState.settings.mode === "fog_draw") {
    drawBadge.classList.remove("hidden");
    drawBadge.textContent = `Draw Pile: ${g.drawPile.length} cards`;
  } else {
    drawBadge.classList.add("hidden");
  }

  document.getElementById("activeTaskDisplay").textContent = roomState.settings.taskNote
    ? `🎯 Objective: ${roomState.settings.taskNote}`
    : `🧭 Guide: ${roomState.players[g.guideSeat].name} (Holds Helicopter 4)`;

  // Secret 2-Player Tile Draw Panel (strictly visible only to the 2 selected players)
  const tilePanel = document.getElementById("secretTilePanel");
  const tileContent = document.getElementById("secretTileContent");
  tileContent.innerHTML = "";
  if (g.secretTileDraw) {
    tilePanel.classList.remove("hidden");
    const { min, max, assignments } = g.secretTileDraw;
    const isParticipant = assignments.some(a => a.seat === me.seat);

    if (isParticipant) {
      document.getElementById("secretTileTitle").textContent = `🎲 Secret Tiles Drawn (Range ${min}–${max}) • Private to You Two`;
      document.getElementById("secretTileSubtitle").textContent = "Only the two selected crewmates can see these numbers:";
      assignments.forEach(a => {
        const badge = document.createElement("div");
        badge.className = "number-tile";
        badge.innerHTML = `
          <span>${a.name}${a.seat === me.seat ? " (You)" : ""}</span>
          <span class="number-tile-val">${a.tile}</span>
        `;
        tileContent.appendChild(badge);
      });
    } else {
      document.getElementById("secretTileTitle").textContent = `🎲 Secret Tile Draw Active (Range ${min}–${max})`;
      document.getElementById("secretTileSubtitle").textContent = `${assignments[0].name} and ${assignments[1].name} each drew a secret tile (hidden from you).`;
    }
  } else {
    tilePanel.classList.add("hidden");
  }

  const remPanel = document.getElementById("removedCardsPanel");
  if (g.removedCards && g.removedCards.length > 0) {
    remPanel.classList.remove("hidden");
    const remList = document.getElementById("removedCardsList");
    remList.innerHTML = "";
    g.removedCards.forEach(c => remList.appendChild(createCardElement(c, false)));
  } else {
    remPanel.classList.add("hidden");
  }

  const tokenBox = document.getElementById("sharedTokensDisplay");
  tokenBox.innerHTML = "";
  g.commTokens.forEach((t, idx) => {
    const pill = document.createElement("span");
    pill.className = `token-dot ${t.used ? "red" : "green"}`;
    pill.textContent = t.used ? `Token ${idx + 1}: Used` : `Token ${idx + 1}: Green`;
    tokenBox.appendChild(pill);
  });

  const commArea = document.getElementById("publicCommArea");
  commArea.innerHTML = "";
  if (g.communicatedCards.length === 0) {
    commArea.innerHTML = `<div class="subtitle">No cards communicated yet this round.</div>`;
  } else {
    g.communicatedCards.forEach(cc => {
      const box = document.createElement("div");
      box.className = "seat-card flex-row";
      const ownerName = roomState.players[cc.seat]?.name || cc.playerName;
      if (cc.played) {
        box.innerHTML = `<div><strong>${ownerName}</strong>: ${SUITS[cc.card.suit].label} ${cc.card.value} <em>(Played)</em></div>`;
      } else {
        box.appendChild(createCardElement(cc.card, false, "REMINDER", cc.position));
        const info = document.createElement("div");
        const meaning = cc.position === "top" ? "Highest of suit" : cc.position === "bottom" ? "Lowest of suit" : "Only card of suit";
        info.innerHTML = `<strong>${ownerName}</strong><div class="subtitle">${meaning}</div>`;
        box.appendChild(info);
      }
      commArea.appendChild(box);
    });
  }

  const spPanel = document.getElementById("specialActionPanel");
  const spControls = document.getElementById("specialActionControls");
  spControls.innerHTML = "";
  if (g.pendingSpecialAction) {
    spPanel.classList.remove("hidden");
    document.getElementById("specialActionDesc").textContent = g.pendingSpecialAction.description;

    if (g.pendingSpecialAction.type === "scooter" && me.seat === g.pendingSpecialAction.actorSeat) {
      roomState.players.forEach(target => {
        if (target.seat !== me.seat) {
          const eligible = me.hand.filter(c => c.id !== "helicopter-4");
          if (eligible.length > 0) {
            const btn = document.createElement("button");
            btn.className = "btn-amber btn-sm";
            btn.textContent = `Swap ${SUITS[eligible[0].suit].label} ${eligible[0].value} with ${target.name}`;
            btn.onclick = () => executeScooterSwap(target.seat, eligible[0].id);
            spControls.appendChild(btn);
          }
        }
      });
    } else if (g.pendingSpecialAction.type === "jeep" && me.jeepSubmitted.length === 0) {
      const btn = document.createElement("button");
      btn.className = "btn-amber btn-sm";
      btn.textContent = "Submit 2 Non-Communicated Cards to Jeep Pool";
      btn.onclick = () => submitJeepCards(me.seat);
      spControls.appendChild(btn);
    } else if (g.pendingSpecialAction.type === "paragliding_init" && !me.reserveCard) {
      const btn = document.createElement("button");
      btn.className = "btn-amber btn-sm";
      btn.textContent = `Place First Card (${SUITS[me.hand[0].suit].label} ${me.hand[0].value}) Face-Down as Reserve`;
      btn.onclick = () => setParaglidingReserve(me.seat, me.hand[0].id);
      spControls.appendChild(btn);
    }
  } else {
    spPanel.classList.add("hidden");
  }

  const oppArea = document.getElementById("opponentsArea");
  oppArea.innerHTML = "";
  roomState.players.forEach(p => {
    if (p.seat === me.seat) return;
    const isTurn = g.turnSeat === p.seat && !g.trickPause;
    const box = document.createElement("div");
    box.className = `seat-card ${isTurn ? "active-turn" : ""}`;
    box.innerHTML = `
      <div class="space-between">
        <div>
          <strong>${p.name}</strong> ${p.seat === g.guideSeat ? "🧭 (Guide)" : ""}
          ${isTurn ? `<span class="badge amber" style="margin-left:6px;">Turn</span>` : ""}
        </div>
        <div class="subtitle">Cards: <strong>${p.hand.length}</strong> • Tricks Won: <strong>${p.tricksWon}</strong></div>
      </div>
    `;
    oppArea.appendChild(box);
  });

  const turnPlayer = roomState.players[g.turnSeat];
  document.getElementById("turnPromptTitle").textContent = g.trickPause
    ? "Resolving Trick..."
    : `Turn: ${turnPlayer ? turnPlayer.name : ""} ${turnPlayer?.seat === me.seat ? "(YOUR TURN)" : ""}`;

  const leadBadge = document.getElementById("leadSuitBadge");
  if (g.currentTrick.length > 0) {
    const ls = SUITS[g.currentTrick[0].card.suit];
    leadBadge.textContent = `Must Follow: ${ls.symbol} ${ls.label}`;
  } else {
    leadBadge.textContent = "Any Suit May Lead";
  }

  const table = document.getElementById("trickTable");
  table.innerHTML = "";
  if (g.currentTrick.length === 0) {
    table.innerHTML = `<div class="subtitle">Waiting for ${turnPlayer?.name || "Guide"} to lead a card...</div>`;
  } else {
    g.currentTrick.forEach(play => {
      const slot = document.createElement("div");
      slot.className = "trick-slot";
      slot.appendChild(createCardElement(play.card, false));
      const lbl = document.createElement("div");
      lbl.className = "trick-slot-name";
      lbl.textContent = play.playerName;
      slot.appendChild(lbl);
      table.appendChild(slot);
    });
  }

  const myTurn = g.turnSeat === me.seat && !g.trickPause;
  document.getElementById("myHandPanel").classList.toggle("active-turn", myTurn);
  document.getElementById("mySeatHeader").textContent = `${me.name}'s Hand ${me.seat === g.guideSeat ? "🧭 (Guide)" : ""} • Tricks Won: ${me.tricksWon}`;

  const resArea = document.getElementById("myReserveArea");
  if (roomState.settings.mode === "paragliding" && me.reserveCard) {
    resArea.classList.remove("hidden");
    resArea.innerHTML = `<div class="subtitle" style="margin-bottom:6px;">🪂 Paragliding Reserve (Played on Final Trick):</div>`;
    const isLastTrick = g.trickNumber === g.totalTricks;
    const rCard = createCardElement(me.reserveCard, isLastTrick && myTurn, "RESERVE");
    if (isLastTrick && myTurn) {
      rCard.onclick = () => playCard(me.reserveCard.id);
    }
    resArea.appendChild(rCard);
  } else {
    resArea.classList.add("hidden");
  }

  const myCardsBox = document.getElementById("myHandCards");
  myCardsBox.innerHTML = "";
  me.hand.forEach(card => {
    const legal = isCardLegalToPlay(me, card);
    const commInfo = g.communicatedCards.find(c => c.seat === me.seat && c.card.id === card.id && !c.played);
    const el = createCardElement(
      card,
      legal,
      commInfo ? "REMINDER" : null,
      commInfo ? commInfo.position : null
    );
    if (!legal && myTurn) {
      el.classList.add("unplayable");
    }
    if (legal) {
      el.onclick = () => playCard(card.id);
    }
    myCardsBox.appendChild(el);
  });
}

render();
