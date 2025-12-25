{-# OPTIONS_GHC -Wno-unused-matches #-}
{-# OPTIONS_GHC -Wno-incomplete-patterns #-}
module Tempo where

import Worms
import Tarefa3Nova (avancaEstado,Danos,avancaObjeto)
import Tarefa2Nova
import Tarefa4Nova (jogadaTatica)
import Auxiliares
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
avancaBot w@Worms{estadoWorms = estado@Estado{mapaEstado=m,minhocasEstado=lMe,objetosEstado=o} ,resolucao = res
                ,framerate = fr, imagens = l,jogador = n , tempo = temp,turno=tur, tela=te, posrato = (x,y)
                ,jogadasNoTurno = lista}
        | tur == 0 = aplicaAvanca w
        | otherwise= Worms{estadoWorms = efetuaJogada n jogada estado ,resolucao = res,
                          framerate = fr, imagens = l,jogador = n , tempo = temp,turno=tur-1, tela=te, 
                          posrato = (x,y),jogadasNoTurno = []}
    where (_,jogada) = jogadaTatica 0 novoEstado
          novoEstado = Estado{mapaEstado=novoMapa,objetosEstado=[],minhocasEstado= [encontraIndiceLista1 n lMe]}
          novoMapa = atualizaMapa (removeDaLista lMe n) m
atualizaMapa :: [Minhocas] -> MapaJogo -> MapaJogo
atualizaMapa [] m = m
atualizaMapa (Minhoca{posicaoMinhoca=Nothing}:t) m = atualizaMapa t m
atualizaMapa (Minhoca{posicaoMinhoca=Just pos}:t) m 
    = atualizaMapa t $ atualizaPosicaoMatriz pos Pedra m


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
aplicaAvanca Worms {estadoWorms = estado@Estado{objetosEstado=ob} ,resolucao = res,framerate = fr,imagens = l
                  ,jogador = n , tempo = t,turno=tur, tela=te, posrato = (x,y),jogadasNoTurno = []
                   } 
-------------------------------------------------------------------------------------------------------------------
    = Worms {estadoWorms = novoEstado ,resolucao = res,framerate = fr,
              imagens = l,jogador = n, tempo = t,turno=tur, tela=te, posrato = (x,y),jogadasNoTurno = []} 
        where novoEstado = if not(null listaDanosCausados) then
                            atualizaMapaExplosao listaDanosCausados proxEstado
                           else proxEstado
              proxEstado = avancaEstado estado
              listaDanosCausados = juntaListaDanos (map (\c -> case avancaObjeto estado 0 c of 
                                                                Right danos' -> danos'
                                                                _-> []) 
                                                    ob)
juntaListaDanos :: [Danos] -> Danos
juntaListaDanos [x] = x
juntaListaDanos ((h:t):t1)

                                  