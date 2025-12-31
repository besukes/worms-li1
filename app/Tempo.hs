{-# OPTIONS_GHC -Wno-unused-matches #-}
{-# OPTIONS_GHC -Wno-incomplete-patterns #-}
module Tempo where

import Worms
import Tarefa3Nova (avancaEstado,Danos,avancaObjeto,Dano)
import Tarefa2Nova
import Tarefa4Nova (jogadaTatica,funcaoDevolveDanosFinaisC,temMunicaoMinhocas)
import Auxiliares
import Labs2025_1
-- | Tempo em segundos.
type Segundos = Float


-- | Função que avança o tempo no estado do jogo no Gloss.
reageTempo :: Segundos -> Worms -> Worms
reageTempo n it@Worms{tela=Bots,estadoWorms = estado@Estado{mapaEstado= m}} 
    = let t = tempo it + n
          w = it{estadoWorms = estado{mapaEstado=atualizaMapaComExplosao m (procuraTerrenos m Explosao)}}
      in if t >= 0.5 then avancaBot w {tempo = 0}else it {tempo = t}
reageTempo n it@Worms{tela=PVP,estadoWorms = estado@Estado{mapaEstado= m}} 
    = let t = tempo it + n
          w = it{estadoWorms = estado{mapaEstado=atualizaMapaComExplosao m (procuraTerrenos m Explosao)}}
      in if t >= 0.5 then aplicaAvanca w {tempo = 0}else it {tempo = t}
reageTempo n it@Worms{tela=Tteams,estadoWorms = estado@Estado{mapaEstado= m,minhocasEstado=l}} 
    =  let t = tempo it + n
           w = it{estadoWorms = estado{mapaEstado=atualizaMapaComExplosao m (procuraTerrenos m Explosao)}}
       in if t >= 0.5 then aplicaAvanca w {tempo = 0}else it {tempo = t}
reageTempo n it = it

atualizaMapaComExplosao :: MapaJogo -> [Posicao] -> MapaJogo
atualizaMapaComExplosao = foldl (\ mapa h -> atualizaPosicaoMatriz1 h Ar mapa)
 
avancaBot :: Worms -> Worms
avancaBot w@Worms {jogador = 0,pontosEquipa=u,estadoWorms=Estado{minhocasEstado=lMe}} 
    | not $ estaViva $ encontraIndiceLista1 0 lMe = 
        if existemMinhocasVivas (removeDaLista lMe 0) then 
            w{tela=FimJogo,pontosEquipa= atualizaIndiceLista 0 (-1000) u}
        else w{tela=FimJogo}
    | otherwise = aplicaAvanca w
avancaBot w@Worms{estadoWorms = estado@Estado{minhocasEstado=lMe},jogador = n ,turno=tur,gifMinhoca=gif,
    minhocaJ = mi,nukeUsada=(nDetonada,detonador),pontosEquipa=u}
        | not(estaViva (encontraIndiceLista1 0 lMe )) || not(temMunicaoMinhocas lMe)
            = if existemMinhocasVivas (removeDaLista lMe 0) then 
                w{tela=FimJogo,pontosEquipa= atualizaIndiceLista 0 (-1000) u}
            else w{tela=FimJogo}
        | vidaMinhoca mi == Morta = 
            w{estadoWorms = avancaEstado estado,jogador = novoJogador,turno=2, jogadasNoTurno = [],
                gifMinhoca=0,supplyDrop= novaPos,randomN = novaChave,
                armaDrop = novaArma,minhocaJ = encontraIndiceLista1 novoJogador (minhocasEstado novoEstado)}
        | tur == 0 = w {estadoWorms = novoEstado,jogador = novoJogador,turno=2, jogadasNoTurno = [],
                        listaDanos= listaDanosCausados,gifMinhoca=0,supplyDrop= novaPos,randomN = novaChave,
                        armaDrop = novaArma,minhocaJ = encontraIndiceLista1 novoJogador (minhocasEstado novoEstado),
                        pontosEquipa = novosPontos,
                        nukeUsada=(nukeDetonada,op)}
        | otherwise = w {estadoWorms = novoEstado,turno=tur-1,jogadasNoTurno = jogada,
                        listaDanos = listaDanosCausados,gifMinhoca=sprite,randomN = novaChave,
                        minhocaJ = encontraIndiceLista1 n (minhocasEstado novoEstado),
                        supplyDrop = novaPos, armaDrop =novaArma,pontosEquipa = novosPontos,
                        nukeUsada=(nukeDetonada,op)}
    where (novoEstado,novaPos,novaChave,novaArma,jogada,listaDanosCausados,danosDisparo) 
            = atualizaEstado w
          novoJogador = if n+1==length lMe then 0 else n+1
          sprite = if gif == 0 then 1 else 0
          novosPontos = atualizaPontos w danosDisparo
          verificaDanos = foldr ((||).(\(_,d) -> d>=1000)) False danosDisparo
          (nukeDetonada,op) = if nDetonada then (nDetonada,detonador) 
                else (verificaDanos, if verificaDanos then n else detonador)

aplicaAvanca :: Worms -> Worms
aplicaAvanca worms@Worms {tela=tl,estadoWorms = Estado{minhocasEstado=lMe} ,
    jogador = n,turno=tur,jogadasNoTurno = lJogadas,gifMinhoca=gif,nukeUsada=(nDetonada,detonador)}
    | tl==Tteams && equipasVivas lMe = worms{tela=FimJogo,numeroMinhocas=4}
    | not(existemMinhocasVivas lMe) = worms{tela=FimJogo}
-------------------------------------------------------------------------------------------------------------------
    | tur == 0 = worms {estadoWorms = novoEstado,jogador = novoJogador ,turno=alteraTurno,jogadasNoTurno = [],
                  listaDanos= listaDanosCausados,gifMinhoca=sprite, 
                  minhocaJ = encontraIndiceLista1 novoJogador (minhocasEstado novoEstado),
                  supplyDrop=novoIndice,randomN = novaChave,armaDrop = novaArma,pontosEquipa=novosPontos,
                  nukeUsada=(nukeDetonada,op)} 
------------------------------------------------------------------------------------------------------------------- 
    | otherwise = worms {estadoWorms = novoEstado ,turno=novoTurno,jogadasNoTurno = jogada,
                        listaDanos = listaDanosCausados,gifMinhoca=sprite,
                        minhocaJ = encontraIndiceLista1 n (minhocasEstado novoEstado),
                        supplyDrop =novoIndice,randomN = novaChave,armaDrop = novaArma,pontosEquipa=novosPontos,
                        nukeUsada=(nukeDetonada,op)}
-------------------------------------------------------------------------------------------------------------------
          where (novoEstado,novoIndice,novaChave,novaArma,jogada,listaDanosCausados,danosDisparo) 
                    = atualizaEstado worms
                novoJogador | listaVazia = n
                            | otherwise = if n+1==length lMe then 0 else n+1
                novoTurno = if listaVazia then tur else tur-1
                sprite = if listaVazia && gif==0 then 1 else 0
                alteraTurno = if listaVazia then tur else 2
                listaVazia = null lJogadas
                novosPontos = atualizaPontos worms danosDisparo
                verificaDanos = foldr ((||).(\(_,d) -> d>=1000)) False danosDisparo
                (nukeDetonada,op) = if nDetonada then (nDetonada,detonador) 
                else (verificaDanos, if verificaDanos then n else detonador)


atualizaEstado :: Worms -> (EstadoJogo,Int,Int,Int,[Jogadas],Danos,Danos)
atualizaEstado w@Worms{estadoWorms=estado@Estado{mapaEstado=m,objetosEstado=o,minhocasEstado=lMe},
    jogador=n,armaDrop=aD,randomN=i,supplyDrop=indice,tela=te,jogadasNoTurno=l}
---------------------------------------------------------------------------------------------------
    | null l && (te/=Bots || n==0) = (novoEstado,novoIndice,chave,aD,[],listaDanosCausados,danosDisparo)
----------------------------------------------------------------------------------------------------
    | boolC && testaDrop posDrop o = 
            (adicionaObjeto (Drop {posicaoDrop=posDrop,armaDrop1= arma1,armaDrop2=arma2,
                municaoDrop1=mun1,municaoDrop2=mun2,explodeDrop=False}) efetuarJogada
            ,novoIndice,chave,novaArma,novaLista,listaDanosCausados,danosDisparo)
------------------------------------------------------------------------------------------------------
    | otherwise = (efetuarJogada,novoIndice,chave,aD,novaLista,listaDanosCausados,danosDisparo)
            where   efetuarJogada = if jogadaJetpack jogada then efetuaJogada n jogada estado
                                    else efetuaJogada n jogada novoEstado
                    novoEstado = atualizaMapaExplosao listaDanosCausados (avancaEstado estado)
                    ticks = if not(estaViva (encontraIndiceLista1 0 lMe)) then 10
                            else 0
                    (_,jogada) = if te==Bots && n/=0 then 
                                    jogadaTatica ticks novoEstado1
                                 else (n,head l)
                    novoEstado1 = Estado{mapaEstado=atualizaMapa (removeDaLista lMe n) m,objetosEstado=[],
                                minhocasEstado= [encontraIndiceLista1 n lMe]}
                    listaDanosCausados = 
                        juntaListaDanos (map (\c -> case avancaObjeto estado 0 c of 
                                                        Right danos' -> danos'
                                                        _-> []) o)
                    danosDisparo = if (null l && (te/=Bots || n==0)) || not(minhocaTemDisparo (pegaArma jogada) n o) 
                            || not(estaViva (encontraIndiceLista1 n lMe)) then [] 
                        else let estadoDanos=efetuaJogada n jogada estado{objetosEstado=[]}
                             in juntaListaDanos (map (\c -> funcaoDevolveDanosFinaisC (Left c) estadoDanos 0) 
                                                (objetosEstado estadoDanos)
                                                )
                    (arma1,mun1) = procuraArma aD 
                    (arma2,mun2) = procuraArma (if aD+1 == 8 then 0 else aD+1) 
                    novoIndice = if boolC then indice+1 else indice
                    posDrop = encontraIndiceLista1 novoIndice posLivres
                    posLivres = sortMaisAlta $ filter(\c -> ePosicaoEstadoLivre c estado 
                        && ePosicaoEstadoLivre (movePosicao Sul c) estado) (procuraTerrenos m Ar)
                    boolC = i==80
                    chave = if i>=80 then 0 else i+1
                    novaArma = if aD+1 == 8 then 0 else aD+1
                    novaLista | te==Bots && n/=0 = [jogada]
                              | otherwise = if null l then [] else tail l
                    pegaArma :: Jogadas -> TipoArma
                    pegaArma (Move _) = Bazuca
                    pegaArma (Dispara arma4 _) = arma4
              
procuraArma :: Int -> (TipoArma,Int)
procuraArma n = case n of 
                    0 -> (Bazuca,4)
                    1 -> (Escavadora,10)
                    2 -> (Dinamite,5)
                    3 -> (Nuke,1)
                    4 -> (Jetpack,10)
                    5 -> (Laser,2)
                    6 -> (Pocao,2)
                    _ -> (Mina,2)

atualizaPontos :: Worms -> Danos -> [Pontos]
atualizaPontos Worms{pontosEquipa=l} [] = l
atualizaPontos Worms{modojogo=Teams,pontosEquipa=l,jogador=n,estadoWorms=e} lDanos 
    = atualizaIndiceLista j novaLista l
        where novaLista = encontraIndiceLista1 j l + danosParaPontos lDanos1 e
              j = mod n 2
              lDanos1 = filter (\(h,_) -> ePosicaoValida h (dimensaoMatriz (mapaEstado e))) lDanos
atualizaPontos Worms{pontosEquipa=l,jogador=n,estadoWorms=e} lDanos
    = let novaLista= encontraIndiceLista1 n l 
            + danosParaPontos (filter (\(h,_) -> ePosicaoValida h (dimensaoMatriz (mapaEstado e))) lDanos) e
      in atualizaIndiceLista n novaLista l
danosParaPontos :: Danos -> EstadoJogo -> Pontos
danosParaPontos [] e = 0
danosParaPontos (h@(pos,d):t) e@Estado{mapaEstado=m,minhocasEstado=lMe}
    = let danosTerreno = if posAfetada==Terra || posAfetada== Neve then 10 
                         else if posAfetada == Musgo then 20 else 0
          danosMinhoca = if testaMinhoca pos lMe then 0 else danosCausados h lMe
      in danosTerreno + danosMinhoca + danosParaPontos t e
            where posAfetada = encontraPosicaoMatriz1 pos m 
danosCausados :: (Posicao,Dano) -> [Minhocas] -> Pontos
danosCausados d [] = 0
danosCausados (pos,d) (Minhoca{vidaMinhoca=Viva k,posicaoMinhoca=Just p}:t) 
    | pos==p = if k-d <0 then k else d
    | otherwise = 0
danosCausados d (_:t) = danosCausados d t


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

vencedorJogo :: [Pontos] -> Int -> Int -> Int
vencedorJogo [] _ m = m
vencedorJogo [x] _ m = m
vencedorJogo (h:u:t) i m | u>=h = vencedorJogo (u:t) (i+1) (i+1)
                         | otherwise = vencedorJogo (h:t) (i+1) m


equipasVivas :: [Minhocas] -> Bool
equipasVivas l = ( ( estaViva (encontraIndiceLista1 0 l) || estaViva(encontraIndiceLista1 2 l) )
                                            && 
                    not( estaViva (encontraIndiceLista1 1 l) || estaViva (encontraIndiceLista1 3 l) )
                 )                          || 
                ( ( estaViva (encontraIndiceLista1 1 l) || estaViva(encontraIndiceLista1 3 l) )
                                            && 
                 not(estaViva (encontraIndiceLista1 0 l) || estaViva (encontraIndiceLista1 2 l))
                )
                || (not(estaViva (encontraIndiceLista1 0 l)) && not(estaViva(encontraIndiceLista1 1 l)) 
                        && not(estaViva (encontraIndiceLista1 2 l)) 
                        && not(estaViva(encontraIndiceLista1 3 l))
                    )
estaViva :: Minhocas -> Bool
estaViva Minhoca{posicaoMinhoca=Nothing} = False
estaViva Minhoca{vidaMinhoca=Morta} = False
estaViva _ = True