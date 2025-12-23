{-# LANGUAGE FlexibleContexts          #-}
{-# LANGUAGE NoMonomorphismRestriction #-}
{-# LANGUAGE TypeFamilies              #-}
{-# LANGUAGE ViewPatterns              #-}

module Guitar.Fretboard where

import Diagrams.Prelude
import Diagrams.Backend.SVG.CmdLine
import Data.List.NonEmpty (NonEmpty)
import Data.List.NonEmpty qualified as NE
import Data.Text qualified as T

newtype Fretboard a =
  Fretboard { _Fretboard :: NonEmpty (Fret a) }

data FretState a
  = Fretted a
  | O -- Makes easier to visually build diagrams.
  | Unfretted
  | X -- Makes easier to visually build diagrams.

data FretNotes a
  = FretNotes
  { fn6th :: FretState a
  , fn5th :: FretState a
  , fn4th :: FretState a
  , fn3rd :: FretState a
  , fnsnd :: FretState a
  , fnfst :: FretState a
  }

explodeNotes :: FretNotes a -> NonEmpty (FretState a)
explodeNotes (FretNotes six five four three two one)
  = six NE.:| [five, four, three, two, one]

data Fret a
  = Nut (FretNotes a)
  | Fret !Int (FretNotes a)

fretNumber :: Fret a -> Int
fretNumber = \case
  Nut     _ -> 0
  Fret fn _ -> fn

class FretboardRenderable a b where
  renderToFretboard :: a -> Diagram b

instance FretboardRenderable a B => FretboardRenderable (FretState a) B where
  renderToFretboard = \case
    Fretted a -> renderToFretboard a
    O         -> circle 1 # fc white
    Unfretted -> circle 1 # lw none
    X         -> cross

cross :: Diagram B
cross = (text "X" # fc black) <> circle 1 # lc red

instance FretboardRenderable a B => FretboardRenderable (Fretboard a) B where
  renderToFretboard = renderFretboard

instance FretboardRenderable () B where
  renderToFretboard () = mempty

instance FretboardRenderable T.Text B where
  renderToFretboard txt = (text (T.unpack txt) # fc black) <> (circle 1 # fc aqua)

renderFretboard :: FretboardRenderable a B => Fretboard a -> Diagram B
renderFretboard (Fretboard (f NE.:| frets)) =
  (allFrets # translateX (-6.4 * fromIntegral (length frets))) <>
  (strings $ length frets)
  where
    allFrets = hsep 5 $ map renderToFretboard (f : frets)

strings :: Int -> Diagram B
strings numAvailableFrets =
  (vsep 2.5 [_1st, _2nd, _3rd, _4th, _5th, _6th])
  where

    stringLength :: Double
    stringLength = 12.8 * (fromIntegral numAvailableFrets :: Double)

    _6th, _5th, _4th, _3rd, _2nd, _1st :: Diagram B
    _6th = rect stringLength 0.1
    _5th = rect stringLength 0.1
    _4th = rect stringLength 0.1
    _3rd = rect stringLength 0.1
    _2nd = rect stringLength 0.1
    _1st = rect stringLength 0.1

instance FretboardRenderable a B => FretboardRenderable (Fret a) B where
  renderToFretboard = renderFret

renderFret :: FretboardRenderable a B => Fret a -> Diagram B
renderFret = \case
  Nut (explodeNotes -> (n NE.:| notes))
    -> (vsep 0.5 $ map renderToFretboard (n :notes)) <> fret
  Fret _num (explodeNotes -> (n NE.:| notes))
    -> (vsep 0.5 (map renderToFretboard (n :notes)) # translateX (-6.5)) <> fret

fret :: Diagram B
fret = rect 0.2 13 # showOrigin # translateY (-6.5)

--
-- Examples
--

emptyFretboard :: Fretboard ()
emptyFretboard = Fretboard $ mkNut NE.:| (map mkFret [1 .. 23])
  where
    mkNut =
      Nut $ FretNotes Unfretted Unfretted Unfretted Unfretted Unfretted Unfretted
    mkFret num =
      Fret num $ FretNotes Unfretted Unfretted Unfretted Unfretted Unfretted Unfretted

gchord :: Fretboard T.Text
gchord = Fretboard $
  nutPosition NE.:| [ firstFret, secondFret, thirdFret]
  where
    nutPosition :: Fret T.Text
    nutPosition = Nut $ FretNotes Unfretted O O O Unfretted Unfretted

    firstFret :: Fret T.Text
    firstFret = Fret 1 $ FretNotes Unfretted Unfretted Unfretted Unfretted Unfretted Unfretted

    secondFret :: Fret T.Text
    secondFret = Fret 2 $ FretNotes Unfretted Unfretted Unfretted Unfretted (Fretted "B") Unfretted

    thirdFret :: Fret T.Text
    thirdFret = Fret 3 $ FretNotes (Fretted "G") Unfretted Unfretted Unfretted Unfretted (Fretted "G")

achord :: Fretboard T.Text
achord = Fretboard $
  nutPosition NE.:| [ firstFret, secondFret]
  where
    nutPosition :: Fret T.Text
    nutPosition = Nut $ FretNotes O Unfretted Unfretted Unfretted O X

    firstFret :: Fret T.Text
    firstFret = Fret 1 $ FretNotes Unfretted Unfretted Unfretted Unfretted Unfretted Unfretted

    secondFret :: Fret T.Text
    secondFret = Fret 2 $ FretNotes Unfretted (Fretted "C#") (Fretted "A") (Fretted "E") Unfretted Unfretted
