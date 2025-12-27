{-# OPTIONS_GHC -Wno-unused-matches #-}
{-# OPTIONS_GHC -Wno-incomplete-patterns #-}
module Tempo where

import Worms
import Tarefa3Nova (avancaEstado,Danos,avancaObjeto,Dano)
import Tarefa2Nova
import Tarefa4Nova (jogadaTatica)
import Auxiliares
import Labs2025_1
-- | Tempo em segundos.
type Segundos = Float


-- | Função que avança o tempo no estado do jogo no Gloss.
reageTempo :: Segundos -> Worms -> Worms
reageTempo n it@Worms{tela=Bots,estadoWorms = Estado{mapaEstado= m,objetosEstado=o,minhocasEstado=e}} = 
  let t = tempo it + n
  in if t >= 0.5 then 
        avancaBot w {tempo = 0}
     else it {tempo = t}
  where w = it{estadoWorms = Estado{mapaEstado=atualizaMapaComExplosao m (procuraTerrenos m Explosao)
                ,objetosEstado=o,minhocasEstado=e}}
reageTempo n it@Worms{tela=PVP,estadoWorms = Estado{mapaEstado= m,objetosEstado=o,minhocasEstado=e}} = 
    let t = tempo it + n
    in if t >= 0.5 then 
          aplicaAvanca w {tempo = 0}
       else it {tempo = t}
    where w = it{estadoWorms = Estado{mapaEstado=atualizaMapaComExplosao m (procuraTerrenos m Explosao)
                ,objetosEstado=o,minhocasEstado=e}}
            
reageTempo n it = it


atualizaMapaComExplosao :: MapaJogo -> [Posicao] -> MapaJogo
atualizaMapaComExplosao = foldl (\ mapa h -> atualizaPosicaoMatriz1 h Ar mapa)
 
avancaBot :: Worms -> Worms
avancaBot w@Worms {jogador = 0} = aplicaAvanca w
avancaBot w@Worms{estadoWorms = estado@Estado{mapaEstado=m,minhocasEstado=lMe,objetosEstado=o} ,resolucao = res
                ,framerate = fr, imagens = l,jogador = n , tempo = temp,turno=tur, tela=te, posrato = (x,y)
                ,jogadasNoTurno = lista,listaDanos = lDanos , tipoJogada = armaEscolhida,gifMinhoca=gif , minhocaJ=mh, volume = vol}
        | tur == 0 = Worms {estadoWorms = efetuaJogada n jogada novoEstado ,resolucao = res,framerate = fr
                    ,imagens = l,jogador = novoJogador , tempo = temp,turno=2, tela=te, posrato = (x,y)
                    ,jogadasNoTurno = [],listaDanos= listaDanosCausados , tipoJogada = armaEscolhida,
                    gifMinhoca=0, minhocaJ = encontraIndiceLista1 n (minhocasEstado novoEstado) , volume = vol} 
        | otherwise = Worms{estadoWorms = efetuaJogada n jogada novoEstado ,resolucao = res,
                          framerate = fr, imagens = l,jogador = n , tempo = temp,turno=tur-1, tela=te, 
                          posrato = (x,y),jogadasNoTurno = [jogada],listaDanos = listaDanosCausados, 
                          tipoJogada = armaEscolhida,gifMinhoca=0, minhocaJ = encontraIndiceLista1 n (minhocasEstado novoEstado), volume = vol
                          }
    where (_,jogada) = jogadaTatica 0 novoEstado1
          novoEstado1 = Estado{mapaEstado=novoMapa,objetosEstado=[],minhocasEstado= [encontraIndiceLista1 n lMe]}
          novoMapa = atualizaMapa (removeDaLista lMe n) m
          novoEstado = atualizaMapaExplosao listaDanosCausados proxEstado
          proxEstado = avancaEstado estado
          listaDanosCausados = juntaListaDanos (map (\c -> case avancaObjeto estado 0 c of 
                                                                Right danos' -> danos'
                                                                _-> []) 
                                                o)
          novoJogador = if n+1 == length lMe then 0 else n+1

atualizaMapa :: [Minhocas] -> MapaJogo -> MapaJogo
atualizaMapa [] m = m
atualizaMapa (Minhoca{posicaoMinhoca=Nothing}:t) m = atualizaMapa t m
atualizaMapa (Minhoca{posicaoMinhoca=Just pos}:t) m 
    | ePosicaoValida pos (dimensaoMatriz m) = atualizaMapa t $ atualizaPosicaoMatriz1 pos Pedra m
    | otherwise = atualizaMapa t m


aplicaAvanca :: Worms -> Worms
aplicaAvanca worms@Worms {estadoWorms = estado@Estado{minhocasEstado=lMe,objetosEstado=ob} ,resolucao = res,
                   framerate = fr, imagens = l,jogador = n , tempo = temp,turno=tur, tela=te, posrato = (x,y),
                   jogadasNoTurno = (h:t),listaDanos = lDanos, tipoJogada = armaEscolhida,gifMinhoca=gif , minhocaJ = mh , volume = vol}
-------------------------------------------------------------------------------------------------------------------
    | tur == 0 = Worms {estadoWorms = efetuaJogada n h novoEstado ,resolucao = res,framerate = fr,imagens = l
                  ,jogador = novoJogador , tempo = temp,turno=2, tela=te, posrato = (x,y),jogadasNoTurno = [],
                  listaDanos= listaDanosCausados, tipoJogada = armaEscolhida,gifMinhoca=0, minhocaJ = encontraIndiceLista1 n (minhocasEstado novoEstado), volume = vol} 
------------------------------------------------------------------------------------------------------------------- 
    | otherwise = Worms {estadoWorms = efetuarJogada ,resolucao = res,framerate = fr, 
                        imagens = l,jogador = n, tempo = temp,turno=tur - 1, tela=te, 
                        posrato = (x,y),jogadasNoTurno = t,listaDanos = listaDanosCausados, 
                        tipoJogada = armaEscolhida,gifMinhoca=0, minhocaJ = encontraIndiceLista1 n (minhocasEstado novoEstado), volume = vol
                        }
-------------------------------------------------------------------------------------------------------------------
          where novoJogador = if n+1 == length lMe then 0 else n+1
                novoEstado = atualizaMapaExplosao listaDanosCausados proxEstado
                proxEstado = avancaEstado estado
                listaDanosCausados = juntaListaDanos (map (\c -> case avancaObjeto estado 0 c of 
                                                                Right danos' -> danos'
                                                                _-> []) 
                                                     ob)
                efetuarJogada = if jogadaJetpack h then efetuaJogada n h estado 
                                else efetuaJogada n h novoEstado
aplicaAvanca worms@Worms {estadoWorms = estado@Estado{objetosEstado=ob} ,resolucao = res,framerate = fr,imagens = l
                  ,jogador = n , tempo = t,turno=tur, tela=te, posrato = (x,y),jogadasNoTurno = [],
                  listaDanos= lDanos , tipoJogada = armaEscolhida,gifMinhoca= gif , minhocaJ = mh , volume = vol
                   } 
-------------------------------------------------------------------------------------------------------------------
    = Worms {estadoWorms = novoEstado ,resolucao = res,framerate = fr,
              imagens = l,jogador = n, tempo = t,turno=tur, tela=te, posrato = (x,y),jogadasNoTurno = [],
              listaDanos = listaDanosCausados, tipoJogada = armaEscolhida,gifMinhoca=sprite, minhocaJ = encontraIndiceLista1 n (minhocasEstado novoEstado), volume = vol}
------------------------------------------------------------------------------------------------------------------- 
        where novoEstado = atualizaMapaExplosao listaDanosCausados proxEstado
              proxEstado = avancaEstado estado
              sprite = if gif == 0 then 1 else 0
              listaDanosCausados = juntaListaDanos (map (\c -> case avancaObjeto estado 0 c of 
                                                                Right danos' -> danos'
                                                                _-> []) 
                                                    ob)
jogadaJetpack :: Jogadas -> Bool
jogadaJetpack (Dispara Jetpack _) = True
jogadaJetpack _ = False
juntaListaDanos :: [Danos] -> Danos
juntaListaDanos = foldr juntaDanos [] 
juntaDanos :: Danos -> Danos -> Danos
juntaDanos [] l = l
juntaDanos (h:t) l = let (danos1,novaLista) = juntaAux h l []
                     in danos1 : juntaDanos t novaLista
juntaAux :: (Posicao,Dano) -> Danos  -> Danos -> ((Posicao,Dano),Danos)
juntaAux (pos,danos) [] l = ((pos,danos),l)
juntaAux (pos,danos) ((p1,d1):t) l | pos==p1 = juntaAux (pos,danos+d1) t l
                                   | otherwise= juntaAux (pos,danos) t ((p1,d1):l)

atualizaMapaExplosao :: Danos -> EstadoJogo -> EstadoJogo
atualizaMapaExplosao l Estado{mapaEstado=m,objetosEstado=ob,minhocasEstado=mE}
    = Estado{minhocasEstado=mE,objetosEstado=ob,mapaEstado = mapaExplosao l m}
mapaExplosao :: Danos -> MapaJogo -> MapaJogo
mapaExplosao [] m = m
mapaExplosao ((pos,danos):t) m 
    = let novoMapa = if ePosicaoValida pos (dimensaoMatriz m) && (sitioExplosao == Ar || danos>=1000)
                        then atualizaPosicaoMatriz1 pos Explosao m
                     else m
      in mapaExplosao t novoMapa
                where sitioExplosao = encontraPosicaoMatriz1 pos m

