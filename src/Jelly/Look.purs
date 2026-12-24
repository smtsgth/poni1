-- | How the game looks: the colours and proportions of the jellies and their faces, the
-- | pops, lights and chain words, the marks on the board and the next-pair preview. Change a
-- | value here to change the look. The drawing itself is in `Jelly.Render` and
-- | `Jelly.Render.*`; where things go on the screen is in `Jelly.View` and `index.html`; the
-- | backgrounds are in `Jelly.Backgrounds` and `Jelly.Background.*`.
module Jelly.Look where

-- ---- jelly colours ----

type Palette = { b :: String, l :: String, d :: String }

palette :: Int -> Palette
palette c = case c of
  0 -> { b: "#ff4f7a", l: "#ffc2d3", d: "#b8164a" }
  1 -> { b: "#45c96d", l: "#c4f5cf", d: "#1d7e3c" }
  2 -> { b: "#3d8bff", l: "#c4dcff", d: "#1a4fb0" }
  3 -> { b: "#ffc21a", l: "#fff0b3", d: "#b07c00" }
  4 -> { b: "#a660ff", l: "#e3cbff", d: "#6a2cc0" }
  _ -> { b: "#c3c6d6", l: "#ffffff", d: "#6f7388" }

-- | The eyes and mouth, the cheeks, the white gloss on a jelly and the white rim of the
-- | jelly being moved.
faceColour :: String
faceColour = "#24122e"

cheekColour :: String
cheekColour = "rgba(255,90,140,.35)"

glossColour :: String
glossColour = "rgba(255,255,255,.75)"

heldRimColour :: String
heldRimColour = "rgba(255,255,255,.9)"

-- ---- the shape and face of a jelly ----

-- | A jelly's radius as a share of a cell: a little over half, so that neighbours touch.
radiusShare :: Number
radiusShare = 0.515

-- | A landing jelly wobbles `squashSwings` times as it settles, up to `squashDepth` wider
-- | and narrower.
squashSwings :: Number
squashSwings = 3.0

squashDepth :: Number
squashDepth = 0.28

-- | Eyes close for `blinkFor` seconds every `blinkEvery`; the position of a jelly shifts
-- | its moment (by these seconds per pixel), so that neighbours do not blink together.
blinkEvery :: Number
blinkEvery = 4.0

blinkFor :: Number
blinkFor = 0.12

blinkShift :: { x :: Number, y :: Number }
blinkShift = { x: 0.0031, y: 0.0009 }

-- | How far the eyes and cheeks sit from the middle (in radii).
eyeSpread :: Number
eyeSpread = 0.27

cheekSpread :: Number
cheekSpread = 0.5

-- ---- joined jellies ----

-- | The dark rim around a joined body (a share of a cell), and the shares of the body
-- | that the light colour at its top and the dark at its bottom take (in cells); the base
-- | colour fills the middle.
rimShare :: Number
rimShare = 0.035

lightBand :: Number
lightBand = 0.45

darkFrom :: Number
darkFrom = 0.55

darkBand :: Number
darkBand = 0.35

-- | The shape of a joined body, in cells: the margin inside a cell, the corner radius, the
-- | half-width of a neck at its ends and at its waist, how far it reaches from the edge
-- | between two cells, and the radius of the filling where four meet.
bodyShape :: { margin :: Number, round :: Number, neck :: Number, waist :: Number, reach :: Number, middle :: Number }
bodyShape = { margin: 0.005, round: 0.47, neck: 0.44, waist: 0.35, reach: 0.42, middle: 0.3 }

-- ---- popping and the falling pair ----

-- | A popping jelly wobbles for `wobble` of the pop time (by `wobbleSize`, at
-- | `wobbleRate`), then shrinks away from `shrinkFrom` over `shrink` of it.
popLook :: { wobble :: Number, wobbleSize :: Number, wobbleRate :: Number, shrink :: Number, shrinkFrom :: Number }
popLook = { wobble: 0.6, wobbleSize: 0.08, wobbleRate: 30.0, shrink: 0.4, shrinkFrom: 1.15 }

-- | The faint picture of where the pair would land: its size and opacity.
ghostScale :: Number
ghostScale = 0.55

ghostAlpha :: Number
ghostAlpha = 0.3

-- | The falling pair's idle wobble: its period (ms, over 2π) and depth.
wobbleMs :: Number
wobbleMs = 180.0

wobbleDepth :: Number
wobbleDepth = 0.04

-- ---- the lights after a pop: how they move ----

-- | The sizes and speeds below are pixels on a cell this wide.
designCell :: Number
designCell = 120.0

-- | The speeds are per frame of this many ms.
frameMs :: Number
frameMs = 16.0

-- | The effects stop getting fancier past chain `levelCap`, and there are never more
-- | orbs or stars than these. Curved paths and a ring start at chain `curveFrom`, stars at
-- | `starsFrom`, launches in waves at `wavesFrom`.
levelCap :: Int
levelCap = 6

orbsMax :: Int
orbsMax = 20

starsMax :: Int
starsMax = 4

curveFrom :: Int
curveFrom = 2

starsFrom :: Int
starsFrom = 3

wavesFrom :: Int
wavesFrom = 4

-- | The orbs: how unevenly they are spread round, their speed and size (plus up to the
-- | spread), their life in ms (longer for high chains), the gap between waves and how much
-- | the path curves per chain link.
orbLook ::
  { jitter :: Number, speed :: Number, speedSpread :: Number, size :: Number, sizeSpread :: Number
  , life :: Number, lifeSpread :: Number, lifePerLevel :: Number, waveGap :: Number, swirl :: Number
  }
orbLook =
  { jitter: 0.8, speed: 4.0, speedSpread: 6.0, size: 7.0, sizeSpread: 6.0
  , life: 650.0, lifeSpread: 300.0, lifePerLevel: 70.0, waveGap: 110.0, swirl: 0.012
  }

waves :: Int
waves = 3

-- | The stars: the same, plus the angle they are turned by, the upward push and their spin.
starLook ::
  { jitter :: Number, turned :: Number, speed :: Number, speedSpread :: Number, lift :: Number
  , size :: Number, sizeSpread :: Number, spin :: Number, life :: Number, lifePerLevel :: Number
  }
starLook =
  { jitter: 0.6, turned: 0.4, speed: 2.0, speedSpread: 2.5, lift: 1.2
  , size: 9.0, sizeSpread: 5.0, spin: 0.03, life: 1000.0, lifePerLevel: 80.0
  }

-- | The ring: its first radius in cells, life in ms and growth (cells per ms).
ringLook :: { size :: Number, life :: Number, growth :: Number }
ringLook = { size: 0.25, life: 450.0, growth: 0.0022 }

-- ---- the lights after a pop: how they are drawn ----

-- | The popped jellies' lights: an orb's glow and streak, a star's turn and arms, a ring's
-- | line (sizes are in radii or cells).
orbGlow :: { size :: Number, alpha :: Number, tailAlpha :: Number, tailWidth :: Number, tail :: Number, head :: Number }
orbGlow = { size: 2.2, alpha: 0.3, tailAlpha: 0.8, tailWidth: 1.4, tail: 9.0, head: 0.9 }

starShape :: { turn :: Number, arm :: Number, width :: Number, core :: Number }
starShape = { turn: 3.0, arm: 2.4, width: 0.5, core: 0.6 }

ringLine :: { alpha :: Number, width :: Number }
ringLine = { alpha: 0.8, width: 0.07 }

-- | The bright middle of an orb and of a star.
sparkCore :: String
sparkCore = "#fff"

-- ---- chain words ----

-- | How long a chain word stays up, in ms.
textMs :: Number
textMs = 1100.0

-- | Chain words: letter size (in cells), font, how they grow, settle, rise and fade (the
-- | shares of their life), the room kept from the board's edges, and their colours.
chainWord ::
  { size :: Number, font :: String, grow :: Number, peak :: Number, settle :: Number, settleBy :: Number
  , fadeFrom :: Number, fade :: Number, margin :: Number, rise :: Number, outline :: Number
  , ink :: String, colour :: String
  }
chainWord =
  { size: 0.53, font: "\"Mochiy Pop One\",sans-serif", grow: 0.15, peak: 1.2, settle: 0.2, settleBy: 0.2
  , fadeFrom: 0.7, fade: 0.3, margin: 1.7, rise: 0.7, outline: 0.12
  , ink: "#1b2142", colour: "#ffd23f"
  }

-- ---- marks on the board ----

-- | Grid dots and the cross over the spawn column: colours and sizes (in cells).
dotColour :: String
dotColour = "rgba(40,30,90,.1)"

dotRadius :: Number
dotRadius = 0.05

cross :: { colour :: String, width :: Number, arm :: Number }
cross = { colour: "rgba(255,93,143,.7)", width: 0.07, arm: 0.18 }

-- ---- the next pair ----

-- | The preview is drawn at `cell` pixels a cell and then scaled to fit; its layout is
-- | in cells (`small` is the size of the second pair).
previewLook :: { cell :: Number, width :: Number, x :: Number, first :: Number, second :: Number, small :: Number }
previewLook = { cell: 120.0, width: 1.3, x: 0.65, first: 0.6, second: 2.55, small: 0.62 }
