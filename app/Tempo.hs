{-# OPTIONS_GHC -Wno-unused-matches #-}
{-# OPTIONS_GHC -Wno-incomplete-patterns #-}
module Tempo where

import Worms
import Tarefa3Nova (avancaEstado)

-- | Tempo em segundos.
type Segundos = Float

tqueda :: Float
tqueda = 1.0

-- | Função que avança o tempo no estado do jogo no Gloss.
reageTempo :: Segundos -> Worms -> Worms
reageTempo n it = let t = tempo it + n
  in if t >= tqueda
     then aplicaAvanca it {tempo = 0}
     else it {tempo = t}

aplicaAvanca :: Worms -> Worms
aplicaAvanca Worms {estadoWorms = estado ,resolucao = res,framerate = fr, gravidade = g ,imagens = l,jogador = n , tempo = t,turno=tur, tela=te, posrato = (x,y)
                  }  
    = Worms {estadoWorms = avancaEstado estado ,resolucao = res,framerate = fr, gravidade = g ,imagens = l,jogador = n, tempo = t,turno=tur - 1, tela=te, posrato = (x,y)} 

                                  