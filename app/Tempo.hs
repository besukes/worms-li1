{-# OPTIONS_GHC -Wno-unused-matches #-}
{-# OPTIONS_GHC -Wno-incomplete-patterns #-}
module Tempo where

import Worms
import Tarefa3Nova (avancaEstado)
import Tarefa2Nova
import Labs2025_1
-- | Tempo em segundos.
type Segundos = Float


-- | Função que avança o tempo no estado do jogo no Gloss.
reageTempo :: Segundos -> Worms -> Worms
reageTempo n it@Worms{tela=Bots} = let t = tempo it+n
    in if t >= 0.5 then avancaBot it {tempo = 0}
       else it {tempo = t}
reageTempo n it@Worms{tela=PVP} = let t = tempo it + n
  in if t >= 0.5
     then aplicaAvanca it {tempo = 0}
     else it {tempo = t}
reageTempo n it = it
 
avancaBot :: Worms -> Worms
avancaBot w@Worms {jogador = 0} = aplicaAvanca w
avancaBot Worms{estadoWorms = estado ,resolucao = res,framerate = fr, imagens = l,jogador = n , tempo = temp,
                turno=tur, tela=te, posrato = (x,y),jogadasNoTurno = (h:t)}
        = undefined

aplicaAvanca :: Worms -> Worms
aplicaAvanca Worms {estadoWorms = estado@Estado{minhocasEstado=lMe} ,resolucao = res,framerate = fr, 
                   imagens = l,jogador = n , tempo = temp,turno=tur, tela=te, posrato = (x,y),
                   jogadasNoTurno = (h:t)}
-------------------------------------------------------------------------------------------------------------------
    | tur == 0 = Worms {estadoWorms = avancaEstado estado ,resolucao = res,framerate = fr,imagens = l
                  ,jogador = novoJogador , tempo = temp,turno=2, tela=te, posrato = (x,y),jogadasNoTurno = []} 
------------------------------------------------------------------------------------------------------------------- 
    | otherwise = Worms {estadoWorms = efetuaJogada n h estado ,resolucao = res,framerate = fr, 
                        imagens = l,jogador = n, tempo = temp,turno=tur - 1, tela=te, 
                        posrato = (x,y),jogadasNoTurno = t}
-------------------------------------------------------------------------------------------------------------------
          where novoJogador = if n+1 == length lMe then 0 else n+1
aplicaAvanca Worms {estadoWorms = estado ,resolucao = res,framerate = fr,imagens = l
                  ,jogador = n , tempo = t,turno=tur, tela=te, posrato = (x,y),jogadasNoTurno = []
                   } 
-------------------------------------------------------------------------------------------------------------------
    = Worms {estadoWorms = avancaEstado estado ,resolucao = res,framerate = fr,
              imagens = l,jogador = n, tempo = t,turno=tur, tela=te, posrato = (x,y),jogadasNoTurno = []} 

                                  