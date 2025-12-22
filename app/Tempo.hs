{-# OPTIONS_GHC -Wno-unused-matches #-}
{-# OPTIONS_GHC -Wno-incomplete-patterns #-}
module Tempo where

import Worms
import Labs2025 
import Tarefa3Nova (avancaEstado)

-- | Tempo em segundos.
type Segundos = Float

-- | Função que avança o tempo no estado do jogo no Gloss.
reageTempo :: Segundos -> Worms -> Worms
reageTempo 1.5 it = aplicaAvanca it
reageTempo _ it = it

aplicaAvanca :: Worms -> Worms
aplicaAvanca t = tworms (avancaEstado (testado t))

                                  