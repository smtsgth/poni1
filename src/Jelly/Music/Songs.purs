-- | The five songs: tempo, key, instruments, chord progressions and rhythm patterns.
-- | Patterns are 16 steps per bar; "x" marks a hit, "." a rest.
module Jelly.Music.Songs (Song, songs, p1) where

import Prelude

type Song =
  { name :: String, bpm :: Number, key :: Int, minor :: Boolean, len :: Number, seed :: Int
  , swing :: Number, modu :: Int, leadOct :: Int, seventh :: Boolean
  , lead :: String, alt :: String, altOct :: Int, chord :: String, bass :: String, arp :: String, pad :: String
  , progA :: Array (Array Int), progB :: Array (Array Int), progC :: Array (Array Int)
  , bassP :: String, comp :: String, kick :: String, snare :: String, hat :: String
  , cells :: Array String, cad :: String
  }

-- | A progression with one chord per bar.
p1 :: Array Int -> Array (Array Int)
p1 = map (\c -> [ c ])

songs :: Array Song
songs =
  [ { name: "ぷるぷるマーチ", bpm: 132.0, key: 60, minor: false, len: 330.0, seed: 11, swing: 0.0, modu: 2, leadOct: 1, seventh: false
    , lead: "marimba", alt: "glockenspiel", altOct: 2, chord: "pizzicato_strings", bass: "acoustic_bass", arp: "glockenspiel", pad: ""
    , progA: p1 [ 1, 6, 4, 5, 1, 6 ] <> [ [ 4, 5 ], [ 1 ] ], progB: p1 [ 4, 5, 3, 6, 4, 5 ] <> [ [ 2, 5 ], [ 5 ] ], progC: p1 [ 6, 4, 1, 5, 6, 4, 2, 5 ]
    , bassP: "R.......5.......", comp: "....x.......x...", kick: "x.......x.......", snare: "....x.......x..x", hat: "x.x.x.x.x.x.x.x."
    , cells: [ "x...x...x...x...", "x.x.x...x.x.x...", "x...x.x.x.......", "x.x.x.x.x...x...", "x..xx...x...x..." ], cad: "x...x...x......."
    }
  , { name: "ソーダの泡", bpm: 108.0, key: 65, minor: false, len: 360.0, seed: 23, swing: 0.33, modu: 0, leadOct: 0, seventh: true
    , lead: "flute", alt: "vibraphone", altOct: 1, chord: "electric_piano_1", bass: "acoustic_bass", arp: "vibraphone", pad: ""
    , progA: p1 [ 1, 3, 4, 5, 1, 3, 2, 5 ], progB: p1 [ 4, 4, 3, 6, 2, 2, 5, 5 ], progC: p1 [ 6, 2, 5, 1, 6, 2, 4, 5 ]
    , bassP: "R.....R.5...3...", comp: "x.....x...x.....", kick: "x.........x.....", snare: "....x.......x...", hat: "x.x.x.x.x.x.x.x."
    , cells: [ "x..x..x...x.....", "x.......x.x.x...", "..x.x...x...x...", "x...x..x....x...", "x.x...x.x......." ], cad: "x...x.x.x......."
    }
  , { name: "夜のゼリー工場", bpm: 92.0, key: 57, minor: true, len: 390.0, seed: 37, swing: 0.3, modu: 0, leadOct: 1, seventh: false
    , lead: "vibraphone", alt: "music_box", altOct: 1, chord: "electric_piano_1", bass: "acoustic_bass", arp: "music_box", pad: "string_ensemble_1"
    , progA: p1 [ 1, 6, 4, 5, 1, 6, 4, 5 ], progB: p1 [ 4, 7, 3, 6, 2, 5, 1, 5 ], progC: p1 [ 6, 7, 1, 1, 6, 7, 5, 5 ]
    , bassP: "R...3...5...8...", comp: "..x.....x.x.....", kick: "x.....x...x.....", snare: "....x.......x...", hat: "x.x.x.x.x.x.x.x."
    , cells: [ "x.....x.x...x...", "x...x...x.......", "..x...x.x.x.x...", "x.......x..x..x." ], cad: "x.......x......."
    }
  , { name: "いちごの坂道", bpm: 146.0, key: 62, minor: false, len: 335.0, seed: 41, swing: 0.0, modu: 1, leadOct: 1, seventh: false
    , lead: "steel_drums", alt: "marimba", altOct: 1, chord: "acoustic_guitar_nylon", bass: "slap_bass_1", arp: "marimba", pad: ""
    , progA: p1 [ 1, 5, 6, 3, 4, 1, 4, 5 ], progB: p1 [ 4, 5, 6, 1, 2, 4, 5, 5 ], progC: p1 [ 6, 5, 4, 5, 6, 5, 4, 5 ]
    , bassP: "R..R..R.5..5..8.", comp: "x..x..x.x..x..x.", kick: "x..x..x...x..x..", snare: "....x.......x...", hat: "xxxxxxxxxxxxxxxx"
    , cells: [ "x.x.x.x.x.x.x...", "x..x..x.x.x.x...", "x.xxx.x.x...x...", "x...x.x.x.x.x.x." ], cad: "x.x.x...x......."
    }
  , { name: "連鎖フィーバー", bpm: 164.0, key: 64, minor: true, len: 330.0, seed: 53, swing: 0.0, modu: 2, leadOct: 0, seventh: false
    , lead: "trumpet", alt: "glockenspiel", altOct: 2, chord: "pizzicato_strings", bass: "slap_bass_1", arp: "glockenspiel", pad: "string_ensemble_1"
    , progA: p1 [ 1, 7, 6, 7, 1, 7, 6, 5 ], progB: p1 [ 6, 7, 1, 1, 6, 7, 5, 5 ], progC: p1 [ 4, 5, 1, 6, 4, 5, 5, 5 ]
    , bassP: "R.R.8.R.R.R.8.R.", comp: "x.x.x.x.x.x.x.x.", kick: "x...x...x...x...", snare: "....x.......x...", hat: "x.x.x.x.x.x.x.x."
    , cells: [ "x.x.x.xxx...x...", "x..x..x.x.x.x.x.", "xxx.x.x.x...x.x.", "x.x...x.x.x.x..." ], cad: "x.x.x.x.x......."
    }
  ]

