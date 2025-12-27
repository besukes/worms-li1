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
avancaBot w@Worms{estadoWorms = estado@Estado{minhocasEstado=lMe},jogador = n ,turno=tur,gifMinhoca=gif}
        | tur == 0 = w {estadoWorms = novoEstado,jogador = novoJogador,turno=2, jogadasNoTurno = [],
                        listaDanos= listaDanosCausados,gifMinhoca=0,supplyDrop= novaPos,randomN = novaChave,
                        armaDrop = novaArma,minhocaJ = encontraIndiceLista1 novoJogador (minhocasEstado novoEstado)}
        | otherwise = w {estadoWorms = novoEstado,turno=tur-1,jogadasNoTurno = jogada,
                        listaDanos = listaDanosCausados,gifMinhoca=sprite,randomN = novaChave,
                        minhocaJ = encontraIndiceLista1 n (minhocasEstado novoEstado),
                        supplyDrop = novaPos, armaDrop =novaArma}
    where (novoEstado,novaPos,novaChave,novaArma,jogada,listaDanosCausados) = atualizaEstado w
          novoJogador = if n+1==length lMe then 0 else n+1
          sprite = if gif == 0 then 1 else 0


aplicaAvanca :: Worms -> Worms
aplicaAvanca worms@Worms {estadoWorms = Estado{minhocasEstado=lMe} ,
                  jogador = n,turno=tur,jogadasNoTurno = lJogadas,gifMinhoca=gif}
-------------------------------------------------------------------------------------------------------------------
    | tur == 0 = worms {estadoWorms = novoEstado,jogador = novoJogador ,turno=alteraTurno,jogadasNoTurno = [],
                  listaDanos= listaDanosCausados,gifMinhoca=0, 
                  minhocaJ = encontraIndiceLista1 novoJogador (minhocasEstado novoEstado),
                  supplyDrop=novoIndice,randomN = novaChave,armaDrop = novaArma} 
------------------------------------------------------------------------------------------------------------------- 
    | otherwise = worms {estadoWorms = novoEstado ,turno=novoTurno,jogadasNoTurno = jogada,
                        listaDanos = listaDanosCausados,gifMinhoca=sprite,
                        minhocaJ = encontraIndiceLista1 n (minhocasEstado novoEstado),
                        supplyDrop =novoIndice,randomN = novaChave,armaDrop = novaArma}
-------------------------------------------------------------------------------------------------------------------
          where (novoEstado,novoIndice,novaChave,novaArma,jogada,listaDanosCausados) = atualizaEstado worms
                novoJogador | listaVazia = n
                            | otherwise = if n+1==length lMe then 0 else n+1
                novoTurno = if listaVazia then tur else tur-1
                sprite = if listaVazia && gif==0 then 1 else 0
                alteraTurno = if listaVazia then tur else 2
                listaVazia = null lJogadas


atualizaEstado :: Worms -> (EstadoJogo,Int,Int,Int,[Jogadas],Danos)
atualizaEstado w@Worms{estadoWorms=estado@Estado{mapaEstado=m,objetosEstado=o,minhocasEstado=lMe},
    jogador=n,armaDrop=aD,randomN=i,supplyDrop=indice,tela=te,jogadasNoTurno=l}
---------------------------------------------------------------------------------------------------
    | null l && (te/=Bots || n==0) = (novoEstado,novoIndice,chave,aD,[],listaDanosCausados)
----------------------------------------------------------------------------------------------------
    | boolC && testaDrop posDrop o = 
            (adicionaObjeto (Drop {posicaoDrop=posDrop,armaDrop1= arma1,armaDrop2=arma2,
                municaoDrop1=mun1,municaoDrop2=mun2,explodeDrop=False}) efetuarJogada
            ,novoIndice,chave,novaArma,novaLista,listaDanosCausados)
------------------------------------------------------------------------------------------------------
    | otherwise = (efetuarJogada,novoIndice,chave,aD,novaLista,listaDanosCausados)
            where   efetuarJogada = if jogadaJetpack jogada then efetuaJogada n jogada estado
                                    else efetuaJogada n jogada novoEstado
                    novoEstado = atualizaMapaExplosao listaDanosCausados (avancaEstado estado)
                    (_,jogada) = if te==Bots && n/=0 then 
                                    jogadaTatica 0 novoEstado1
                                 else (n,head l)
                    novoEstado1 = Estado{mapaEstado=atualizaMapa (removeDaLista lMe n) m,objetosEstado=[],
                                minhocasEstado= [encontraIndiceLista1 n lMe]}
                    listaDanosCausados = 
                        juntaListaDanos (map (\c -> case avancaObjeto estado 0 c of 
                                                        Right danos' -> danos'
                                                        _-> []) o)
                    (arma1,mun1) = procuraArma aD 
                    (arma2,mun2) = procuraArma (if aD+1 == 7 then 0 else aD+1) 
                    novoIndice = if boolC then indice+1 else indice
                    posDrop = encontraIndiceLista1 novoIndice posLivres
                    posLivres = sortMaisAlta $ filter(\c -> ePosicaoEstadoLivre c estado 
                        && ePosicaoEstadoLivre (movePosicao Sul c) estado) (procuraTerrenos m Ar)
                    boolC = i==80
                    chave = if i>=80 then 0 else i+1
                    novaArma = if aD+1 == 7 then 0 else aD+1
                    novaLista | te==Bots = [jogada]
                              | otherwise = if null l then [] else tail l
              
procuraArma :: Int -> (TipoArma,Int)
procuraArma n = case n of 
                    0 -> (Bazuca,4)
                    1 -> (Escavadora,10)
                    2 -> (Dinamite,5)
                    3 -> (Nuke,1)
                    4 -> (Jetpack,10)
                    5 -> (Laser,2)
                    6 -> (Pocao,2)
                    7 -> (Mina,2)


atualizaMapa :: [Minhocas] -> MapaJogo -> MapaJogo
atualizaMapa [] m = m
atualizaMapa (Minhoca{posicaoMinhoca=Nothing}:t) m = atualizaMapa t m
atualizaMapa (Minhoca{posicaoMinhoca=Just pos}:t) m 
    | ePosicaoValida pos (dimensaoMatriz m) = atualizaMapa t $ atualizaPosicaoMatriz1 pos Pedra m
    | otherwise = atualizaMapa t m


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

