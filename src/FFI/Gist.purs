-- | Files of one secret gist, through which devices share what they keep. `names` are all the
-- | files the game keeps there: the gist is known by holding one of them. What fails is an error
-- | whose message is the status GitHub answered with (0: it could not be reached, 422: the file
-- | there cannot be read).
module FFI.Gist (getFile, putFile, Named, writeTexts, readTexts) where

import Prelude

import Effect (Effect)
import Promise (Promise)

-- | The text of a file, "" if there is none yet.
foreign import getFile :: String -> Array String -> String -> Effect (Promise String)

-- | Write a file.
foreign import putFile :: String -> Array String -> String -> String -> Effect (Promise Unit)

-- | A text and what it is called.
type Named = { name :: String, text :: String }

-- | Several named texts as one.
foreign import writeTexts :: Array Named -> String

-- | Read them back; none if it is not such a text.
foreign import readTexts :: String -> Array Named
