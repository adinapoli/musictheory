{-# LANGUAGE NoMonomorphismRestriction #-}
{-# LANGUAGE FlexibleContexts          #-}
{-# LANGUAGE TypeFamilies              #-}
module Main where

import Diagrams.Prelude
import Diagrams.Backend.SVG.CmdLine

import Guitar.Fretboard

main :: IO ()
main = mainWith (vsep 5 [ renderToFretboard @_ @B emptyFretboard
                        , renderToFretboard @_ @B gchord
                        , renderToFretboard @_ @B achord
                        ]
                        )
