-- | How the page and its workers talk: one string a message, fields separated by
-- | `fieldSep`, lists by `listSep`, and a tag first that says what is asked (a self-play
-- | request has none). `Worker` describes each message.
module Jelly.Protocol where

-- | The script a worker runs (built from `Worker`).
workerScript :: String
workerScript = "js/worker.js"

-- | A neural CPU's placement with looking ahead.
placeTag :: String
placeTag = "P"

-- | Learning from the teacher.
imitateTag :: String
imitateTag = "I"

-- | A trial of a network.
trialTag :: String
trialTag = "E"

fieldSep :: String
fieldSep = ";"

listSep :: String
listSep = ","
