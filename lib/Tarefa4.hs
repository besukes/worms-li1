{-# OPTIONS_GHC -Wno-incomplete-patterns #-}
{-|
Module      : Tarefa4
Description : Implementar uma tática de jogo.

Módulo para a realização da Tarefa 4 de LI1\/LP1 em 2025\/26.
-}
module Tarefa4 where

import Data.Either

import Labs2025
import Tarefa2 ( efetuaJogada )
import Tarefa3
import Tarefa0_2025(eTerrenoDestrutivel,estaNoAr,ePosicaoEstadoLivre,eTerrenoOpaco)

-- | Função principal da Tarefa 4. Dado um estado retorna uma lista de jogadas, com exatamente 100 jogadas.
tatica :: Estado -> [(NumMinhoca,Jogada)]
tatica e = reverse $ snd $ foldl avancaTatica (e,[]) [0..99]

-- | Aplica uma sequência de jogadas a um estado, avançando o tempo entre jogadas.
avancaTatica :: (Estado,[(NumMinhoca,Jogada)]) -> Ticks -> (Estado,[(NumMinhoca,Jogada)])
avancaTatica (e,js) tick = (avancaJogada j e,j:js)
    where j = jogadaTatica tick e

-- | Aplica uma jogada de uma minhoca a um estado, e avança o tempo.
avancaJogada :: (NumMinhoca,Jogada) -> Estado -> Estado
avancaJogada (i,j) e@(Estado _ objetos minhocas) = foldr aplicaDanos e'' danoss''
    where
    e'@(Estado mapa' objetos' minhocas') = efetuaJogada i j e
    minhocas'' = map (avancaMinhocaJogada e') (zip3 [0..] minhocas minhocas')
    (objetos'',danoss'') = partitionEithers $ map (avancaObjetoJogada (e' { minhocasEstado = minhocas''}) objetos) (zip [0..] objetos')
    e'' = Estado mapa' objetos'' minhocas''

-- | Avança o tempo para o estado de uma minhoca, se não efetuou a última jogada.
avancaMinhocaJogada :: Estado -> (NumMinhoca,Minhoca,Minhoca) -> Minhoca
avancaMinhocaJogada e (i,minhoca,minhoca') = if posicaoMinhoca minhoca == posicaoMinhoca minhoca'
    then avancaMinhoca e i minhoca'
    else minhoca'

-- | Avança o tempo para o estado de um objeto, se não foi criado pela última jogada.
avancaObjetoJogada :: Estado -> [Objeto] -> (NumObjeto,Objeto) -> Either Objeto Danos
avancaObjetoJogada e objetos (i,objeto') = if elem objeto' objetos
    then avancaObjeto e i objeto'
    else Left objeto'

-------------------------------------------------------------------------------------------------------------------------------------------------------------------
-----------------------------------------------------------------Funcao Principal da Tarefa4----------------------------------------------------------------------
------------------------------------------------------------------------------------------------------------------------------------------------------------------
-- | Para um número de ticks desde o início da tática, dado um estado, determina a próxima jogada.
jogadaTatica :: Ticks -> Estado -> (NumMinhoca,Jogada)
jogadaTatica _ Estado{minhocasEstado= [] , objetosEstado = _ , mapaEstado = _} = (0,Move Norte)
jogadaTatica t estado@Estado{minhocasEstado= mE , objetosEstado = obE , mapaEstado = mapa} 
    | temDisparo =  if null(procuraTerrenos mapa Terra) then 
                                funcaoAvancaMinhocas estado temDisparo
                    else destruirTerrenos estado
    | otherwise = funcaoAvancaMinhocas estado temDisparo
                        where temDisparo = temMunicaoMinhocas mE

destruirTerrenos :: Estado -> (NumMinhoca,Jogada)
destruirTerrenos e = undefined
-------------------------------------------------------------------------------------------------------------------------------------------------------------------
--------------------------------------------------------------Pondera Qual a melhor minhoca para Avancar-----------------------------------------------------------
--------------------------------------------------------------------------------------------------------------------------------------------------------------------

funcaoAvancaMinhocas :: Estado -> Bool -> (NumMinhoca,Jogada)
funcaoAvancaMinhocas estado@Estado{minhocasEstado= mE , objetosEstado = obE , mapaEstado = mapa} 
    False = if True then
                undefined
            else (0,Move Norte)
funcaoAvancaMinhocas estado@Estado{minhocasEstado= mE , objetosEstado = obE , mapaEstado = mapa} 
    True= undefined
   
indicacoes :: [(NumMinhoca,Jogada,Bool)] -> (NumMinhoca,Jogada)
indicacoes e = undefined


--------------------------------------------------------------------------------------------------------------------------------------------------------------------
---------------------------------------------------------------Encontrar todos os Terrenos de um dado Tipo------------------------------------------------------------------
-----------------------------------------------------------------------------------------------------------------------------------------------------------------
procuraTerrenos :: Mapa -> Terreno -> [Posicao]
procuraTerrenos [] _ = []
procuraTerrenos mapa terreno = funcaoTerreno terreno mapa $ calculaPosicoes $ dimensaoMatriz mapa
funcaoTerreno :: Terreno -> Mapa -> [Posicao] -> [Posicao]
funcaoTerreno _ _ [] = []
funcaoTerreno terreno mapa l
    = filter (\terrenoAtual ->  encontraPosicaoMatriz1 terrenoAtual mapa == terreno) l
calculaPosicoes :: Dimensao -> [Posicao]
calculaPosicoes (i,j) | i>=0 = calculaLinha i j ++ calculaPosicoes (i-1,j)
                      | otherwise = []
    where calculaLinha :: Int -> Int -> [Posicao]
          calculaLinha ind coluna 
            | coluna >= 0 = (ind,coluna):calculaLinha ind (coluna-1)
            | otherwise = []
-------------------------------------------------------------------------------------------------------------------------------------------------------------------
------------------------------------------------------------Verificar Municao Minhocas-----------------------------------------------------------------------------
-----------------------------------------------------------------------------------------------------------------------------------------------------------------------
temMunicaoMinhocas :: [Minhoca] -> Bool
temMunicaoMinhocas l = foldr ((||).municaoUmaMinhoca) False l
municaoUmaMinhoca :: Minhoca -> Bool
municaoUmaMinhoca Minhoca{jetpackMinhoca = mun1 , bazucaMinhoca = mun2,escavadoraMinhoca=mun3,minaMinhoca=mun4,dinamiteMinhoca=mun5} 
        = mun1 >0 || mun2 > 0 || mun3 >0 || mun4 > 0 || mun5 >0
temMunicaoArma :: Minhoca -> Bool
temMunicaoArma Minhoca{bazucaMinhoca = mun1,minaMinhoca=mun2,dinamiteMinhoca=mun3} 
    = mun1 > 0 || mun2 >0 || mun3 >0
-------------------------------------------------------------------------------------------------------------------------------------------------------------------
--------------------------------------------------Verifica se uma Minhoca Consegue Chegar a uma Posicao-----------------------------------------------------------------------------
-----------------------------------------------------------------------------------------------------------------------------------------------------------------------
chegaNaPosicao :: [Posicao] -> Mapa -> (Minhoca,NumMinhoca) -> [(NumMinhoca,Jogada,Ticks,Bool)]
chegaNaPosicao _ _ (Minhoca{vidaMinhoca = Morta},n) = [(n,Move Norte,0,False)]
chegaNaPosicao [] _ _ = []
chegaNaPosicao lPosicoes m (minhoca@Minhoca{jetpackMinhoca = _,posicaoMinhoca = Just _,vidaMinhoca = Viva _},nM)
    = map (\posicao -> consegueChegarP posicao m nM 0 minhoca) lPosicoes
{- Funcao principal que ve se a minhoca consegue chegar na posicao -}
consegueChegarP :: Posicao -> Mapa -> NumMinhoca -> Ticks -> Minhoca -> (NumMinhoca,Jogada,Ticks,Bool)
consegueChegarP (x,y) mapa indice ticks Minhoca{jetpackMinhoca = mun1 ,posicaoMinhoca = Just (xi,yi),vidaMinhoca = Viva k}
    | x == xi && y == yi = (indice,calculaJogada (x,y) (dimensaoMatriz mapa),ticks,True)
    | otherwise =  undefined

calculaJogada = undefined
----------------------------------------------------------------------------------------------------------------------------------------------------------------------
---------------------------------------------Verifica se uma Minhoca sai do Mapa e retorna o Caminho mais proximo para tal-----------------------------------------------------------------------------
-----------------------------------------------------------------------------------------------------------------------------------------------------------------------
{- Funcao que filtra o Caminho mais proximo para a minhoca Sair do Mapa -}
filtraResultado :: [[[Posicao]]] -> [Posicao] -- [Posicao] = a <=> [[a]] -> a
filtraResultado [] = []
filtraResultado ([]:u) = filtraResultado u
filtraResultado ((h:y):u) = fAux (y:u) (length h) h
            where fAux :: [[[Posicao]]] -> Int -> [Posicao] -> [Posicao]
                  fAux [] _ l = l
                  fAux ([]:t) n l = fAux t n l
                  fAux ((h1:t):t1) n l | novoIndice <= n = fAux (t:t1) novoIndice h1
                                       | otherwise = fAux (t:t1) n l
                            where novoIndice = length h1
{- Funcao Principal de verificar se a minhoca sai do mapa -}
saiDoMapa :: Mapa -> Minhoca -> NumMinhoca -> Estado -> [(NumMinhoca,[Posicao],Bool)]
saiDoMapa _  Minhoca{posicaoMinhoca = Nothing,vidaMinhoca = Morta} _ _= [(0,[],False)]
saiDoMapa _  Minhoca{posicaoMinhoca = Just _,vidaMinhoca = Morta} _ _= [(0,[],False)]
saiDoMapa mapa minhoca@Minhoca{jetpackMinhoca = _ ,posicaoMinhoca = Just (xi,yi),vidaMinhoca = Viva _} indice estado
    | not(ePosicaoValida (xi,yi) (dimensaoMatriz mapa) ) = [(indice,[],True)]
    | xi == 0 = [(indice,[(xi-1,yi)],True)]
    | otherwise = if yi == dY && not(estaNoAr mapa (xi,yi)) then [(indice,[(xi,yi+1)],True)]
                  else if yi == 0 && not(estaNoAr mapa (xi,yi)) then [(indice,[(xi,yi-1)],True)]
                       else [(indice,lPosicao,boolean)]
        where lPosicao = filtraResultado (map (\h -> algoritmoPosicao h (xi,yi) minhoca True True estado [[(xi,yi)]]) lExtremosFiltrada)
              boolean = not (null lPosicao)
              dim@(_,dY) = dimensaoMatriz mapa
              lExtremos = extremosMatrizFiltra(posicoesExtremos dim)
              lExtremosFiltrada = filter (\h -> ePosicaoEstadoLivre h estado) lExtremos

-------------------------------------------------------------------------------------------------------------------------------------------------------------
-------------------------------------------------------------Calcula os Extremos de um Mapa-----------------------------------------------------------------------------
-----------------------------------------------------------------------------------------------------------------------------------------------------------------------
extremosMatrizFiltra :: [Posicao] -> [Posicao]
extremosMatrizFiltra [] = []
extremosMatrizFiltra (h:t) | elem h t = extremosMatrizFiltra t
                           | otherwise = h:extremosMatrizFiltra t
posicoesExtremos :: Dimensao -> [Posicao]
posicoesExtremos (i,j) = calculaLinhas (i,j) (i,j) ++ calculaColunas (i,j) (i,j)
    where calculaLinhas :: Dimensao -> Dimensao -> [Posicao]
          calculaLinhas (d1,d2) (x,y) | y==0 && x==0 = [(0,0)]
                                      | d1==0 = (0,y):calculaLinhas(0,d2) (0,y-1)
                                      | d2==0 = (x,0):calculaLinhas(d1-x,d2) (0,y)
                                      | otherwise = (d1,d2):calculaLinhas(d1,d2-1) (x,y)
          calculaColunas :: Dimensao -> Dimensao -> [Posicao]
          calculaColunas (d1,d2) (x,y) | x==0 = [(0,0)]
                                       | d2==0 = (x,0):calculaColunas(d1,d2) (x-1,y)
                                       | d1==0 = (0,y):calculaColunas(d1,d2-y) (x,y)
                                       | otherwise = (d1,d2):calculaColunas(d1-1,d2) (x,y)
---------------------------------------------------------------------------------------------------------------------------------------------------------------------
----------------------------------------------------------------------Testes-------------------------------------------------------------------------------------------
m1 :: Mapa
m1 = [[Terra,Terra,Terra,Terra,Terra],
      [Terra,Terra,Terra,Terra,Terra],
      [Terra,Terra,Ar,Terra,Terra],
      [Terra,Terra,Terra,Terra,Terra],
      [Terra,Terra,Terra,Terra,Terra]]
m2 :: Mapa
m2 = [[Ar,Ar,Ar,Ar,Ar]
    ,[Ar,Ar,Ar,Ar,Ar]
    ,[Ar,Ar,Ar,Ar,Ar]
    ,[Terra,Terra,Terra,Terra,Terra]
    ,[Pedra,Pedra,Pedra,Ar,Agua]]
estadoTeste :: Estado
estadoTeste = Estado{objetosEstado = [] ,minhocasEstado = [minhoca1,minhoca2] , mapaEstado = m2}
estadoTest2 :: Estado
estadoTest2 = Estado{objetosEstado = [] ,minhocasEstado = [minhoca1] , mapaEstado = m1}

minhoca1 :: Minhoca
minhoca1 = Minhoca{posicaoMinhoca = Just (2,2),
 vidaMinhoca = Viva 1,
  jetpackMinhoca = 10 , 
  bazucaMinhoca = 10 ,
   escavadoraMinhoca = 10,
    minaMinhoca = 10,
     dinamiteMinhoca = 10}
minhoca2 :: Minhoca
minhoca2 = Minhoca{posicaoMinhoca = Just (2,3),
 vidaMinhoca = Viva 1,
  jetpackMinhoca = 10 , 
  bazucaMinhoca = 10 ,
   escavadoraMinhoca = 10,
    minaMinhoca = 10,
     dinamiteMinhoca = 10}
-------------------------------------------------------------------------------------------------------------------------------------------------------------------
---------------------------------------Algoritmo que verifica se uma Minhoca chega a uma posicao e retorna todas as posicoes movimentacoes dela-----------------------------------------------------------------------------
-----------------------------------------------------------------------------------------------------------------------------------------------------------------------
algoritmoPosicao :: Posicao -> Posicao -> Minhoca -> Bool -> Bool -> Estado -> [[Posicao]]-> [[Posicao]]
algoritmoPosicao posPretendida@(p1,p2) posInicial
        minhoca@Minhoca{posicaoMinhoca = Just posAtual@(x,y) ,jetpackMinhoca = _
                        ,bazucaMinhoca=_,minaMinhoca = _,dinamiteMinhoca=_
                        ,escavadoraMinhoca=_,vidaMinhoca = _} movEsquerda movDireita estado@Estado{mapaEstado=mapa} l@(h:t)
    | not(ePosicaoValida posAtual (dimensaoMatriz mapa)) = []
    | encontraPosicaoMatriz1 posAtual mapa == Agua = []
    | estaNoAr mapa posAtual = 
            if movEsquerda || movDireita then
                algoritmoNoAr posPretendida posInicial minhoca movEsquerda movDireita estado l
            else []
    | p1==x && p2==y = (h:t)
    | otherwise =   if dX <= 0 then 
                        if movEsquerda then 
                            algoritmoEsquerda posPretendida posInicial minhoca movDireita estado l
                        else if movDireita then
                                algoritmoDireita posPretendida posInicial minhoca movEsquerda estado l
                             else []
                    else if movDireita then
                            algoritmoDireita posPretendida posInicial minhoca movEsquerda estado l
                         else if movEsquerda  then
                                algoritmoEsquerda posPretendida posInicial minhoca movDireita estado l
                              else []
            where dX = p1-x
algoritmoEsquerda :: Posicao -> Posicao -> Minhoca -> Bool -> Estado -> [[Posicao]] -> [[Posicao]]
algoritmoEsquerda posP@(p1,_) posI Minhoca{posicaoMinhoca= Just (x,y),jetpackMinhoca = municao,vidaMinhoca =k 
                                        ,bazucaMinhoca=mB,dinamiteMinhoca=mD
                                        ,escavadoraMinhoca=mE,minaMinhoca=mM} boolMoveDireita estado@Estado{mapaEstado=mapa} (h:t)
    | ePosicaoEstadoLivre posEsq estado 
        = if estaNoAr mapa posEsq then
            algoritmoPosicao posP posI Minhoca{posicaoMinhoca= Just posEsqBaixo,jetpackMinhoca = municao,vidaMinhoca =k 
                                                    ,bazucaMinhoca=mB,dinamiteMinhoca=mD
                                                    ,escavadoraMinhoca=mE,minaMinhoca=mM} True boolMoveDireita estado ((posEsqBaixo:h):t)
          else algoritmoPosicao posP posI Minhoca{posicaoMinhoca= Just posEsq,jetpackMinhoca = municao,vidaMinhoca =k 
                                                    ,bazucaMinhoca=mB,dinamiteMinhoca=mD
                                                    ,escavadoraMinhoca=mE,minaMinhoca=mM} True boolMoveDireita estado ((posEsq:h):t)
---------------------------------------------------------------------------------------------------------------------------------------------------------------
----------------------------------------------------------------------------------------------------------------------------------------------------------------
    | avancaParaCima || avancaParaBaixo
        = if avancaParaCima && avancaParaBaixo then
            algoritmoPosicao posP posI Minhoca{posicaoMinhoca = Just posEsqCima ,jetpackMinhoca = municao
                                                  ,vidaMinhoca =k,bazucaMinhoca=mB,dinamiteMinhoca=mD
                                                  ,escavadoraMinhoca=mE,minaMinhoca=mM} True boolMoveDireita estado ((posEsqCima:h):t)
                                                    ++
            algoritmoPosicao posP posI Minhoca{posicaoMinhoca = Just posEsqBaixo ,jetpackMinhoca = municao
                                                  ,vidaMinhoca =k,bazucaMinhoca=mB,dinamiteMinhoca=mD
                                                  ,escavadoraMinhoca=mE,minaMinhoca=mM} True boolMoveDireita estado ((posEsqBaixo:h):t)
----------------------------------------------------------------------------------------------------------------------------------------------
         else if avancaParaCima then 
                algoritmoPosicao posP posI Minhoca{posicaoMinhoca = Just posEsqCima ,jetpackMinhoca = municao
                                                  ,vidaMinhoca =k,bazucaMinhoca=mB,dinamiteMinhoca=mD
                                                  ,escavadoraMinhoca=mE,minaMinhoca=mM} True boolMoveDireita estado ((posEsqCima:h):t)
              else algoritmoPosicao posP posI Minhoca{posicaoMinhoca = Just posEsqBaixo ,jetpackMinhoca = municao
                                                  ,vidaMinhoca =k,bazucaMinhoca=mB,dinamiteMinhoca=mD
                                                  ,escavadoraMinhoca=mE,minaMinhoca=mM} True boolMoveDireita estado ((posEsqBaixo:h):t)
--------------------------------------------------------------------------------------------------------------------------------------------------------------
------------------------------------------------------------------------------------------------------------------------------------------------------------
    | otherwise = if not(ePosicaoValida posEsqCima dim) || not(ePosicaoValida posEsqBaixo dim) || not(ePosicaoValida posEsq dim) 
                        then algoritmoPosicao posP posI Minhoca{posicaoMinhoca= Just posI,jetpackMinhoca = municao,vidaMinhoca =k 
                                                                ,bazucaMinhoca=mB,dinamiteMinhoca=mD
                                                                ,escavadoraMinhoca=mE,minaMinhoca=mM} False boolMoveDireita estado [[posI]]
                  else if p1<x && municao >= (x-p1) && ePosicaoEstadoLivre (x-1,y) estado then
                            algoritmoPosicao posP posI Minhoca{posicaoMinhoca= Just (x-1,y),jetpackMinhoca = municao-1,vidaMinhoca =k
                                                              ,bazucaMinhoca=mB,dinamiteMinhoca=mD
                                                              ,escavadoraMinhoca=mE,minaMinhoca=mM} False boolMoveDireita estado (((x-1,y):h):t)
                        else algoritmoPosicao posP posI Minhoca{posicaoMinhoca= Just posI,jetpackMinhoca = municao,vidaMinhoca =k 
                                                                ,bazucaMinhoca=mB,dinamiteMinhoca=mD
                                                                ,escavadoraMinhoca=mE,minaMinhoca=mM} False boolMoveDireita estado [[posI]]
                    where posEsq = (x,y-1)
                          posEsqCima = (x-1,y-1)
                          posEsqBaixo = (x+1,y-1)
                          avancaParaBaixo = ePosicaoEstadoLivre posEsqBaixo estado
                          avancaParaCima = ePosicaoEstadoLivre posEsqCima estado
                          dim = dimensaoMatriz mapa
algoritmoDireita :: Posicao -> Posicao -> Minhoca -> Bool -> Estado -> [[Posicao]] -> [[Posicao]]
algoritmoDireita posP@(p1,_) posI Minhoca{posicaoMinhoca= Just (x,y),jetpackMinhoca = municao,vidaMinhoca =k 
                                        ,bazucaMinhoca=mB,dinamiteMinhoca=mD,escavadoraMinhoca=mE
                                        ,minaMinhoca=mM} boolMoveEsquerda estado@Estado{mapaEstado=mapa} (h:t)
    | ePosicaoEstadoLivre posDir estado 
        = if estaNoAr mapa posDir then
            algoritmoPosicao posP posI Minhoca{posicaoMinhoca= Just posDirBaixo,jetpackMinhoca = municao,vidaMinhoca =k 
                                                    ,bazucaMinhoca=mB,dinamiteMinhoca=mD
                                                    ,escavadoraMinhoca=mE,minaMinhoca=mM} boolMoveEsquerda True estado ((posDirBaixo:h):t)
          else algoritmoPosicao posP posI Minhoca{posicaoMinhoca= Just posDir,jetpackMinhoca = municao,vidaMinhoca =k 
                                                    ,bazucaMinhoca=mB,dinamiteMinhoca=mD
                                                    ,escavadoraMinhoca=mE,minaMinhoca=mM} boolMoveEsquerda True estado ((posDir:h):t)
---------------------------------------------------------------------------------------------------------------------------------------------------------------
----------------------------------------------------------------------------------------------------------------------------------------------------------------
    | avancaParaCima || avancaParaBaixo
        = if avancaParaCima && avancaParaBaixo then
            algoritmoPosicao posP posI Minhoca{posicaoMinhoca = Just posDirCima ,jetpackMinhoca = municao
                                                  ,vidaMinhoca =k,bazucaMinhoca=mB,dinamiteMinhoca=mD
                                                  ,escavadoraMinhoca=mE,minaMinhoca=mM} boolMoveEsquerda True estado ((posDirCima:h):t)
                                                            ++
            algoritmoPosicao posP posI Minhoca{posicaoMinhoca = Just posDirBaixo ,jetpackMinhoca = municao
                                                  ,vidaMinhoca =k,bazucaMinhoca=mB,dinamiteMinhoca=mD
                                                  ,escavadoraMinhoca=mE,minaMinhoca=mM} boolMoveEsquerda True estado ((posDirBaixo:h):t)
----------------------------------------------------------------------------------------------------------------------------------------------
         else if avancaParaCima then 
                algoritmoPosicao posP posI Minhoca{posicaoMinhoca = Just posDirCima ,jetpackMinhoca = municao
                                                  ,vidaMinhoca =k,bazucaMinhoca=mB,dinamiteMinhoca=mD
                                                  ,escavadoraMinhoca=mE,minaMinhoca=mM} boolMoveEsquerda True estado ((posDirCima:h):t)
              else algoritmoPosicao posP posI Minhoca{posicaoMinhoca = Just posDirBaixo ,jetpackMinhoca = municao
                                                  ,vidaMinhoca =k,bazucaMinhoca=mB,dinamiteMinhoca=mD
                                                  ,escavadoraMinhoca=mE,minaMinhoca=mM} boolMoveEsquerda True estado ((posDirBaixo:h):t)
--------------------------------------------------------------------------------------------------------------------------------------------------------------
------------------------------------------------------------------------------------------------------------------------------------------------------------
    | otherwise = if not(ePosicaoValida posDirCima dim) || not(ePosicaoValida posDirBaixo dim) || not(ePosicaoValida posDir dim) 
                        then algoritmoPosicao posP posI Minhoca{posicaoMinhoca= Just posI,jetpackMinhoca = municao,vidaMinhoca =k 
                                                                ,bazucaMinhoca=mB,dinamiteMinhoca=mD
                                                                ,escavadoraMinhoca=mE,minaMinhoca=mM} boolMoveEsquerda False estado [[posI]]
                  else if p1<x && municao >= (x-p1) && ePosicaoEstadoLivre (x-1,y) estado then
                            algoritmoPosicao posP posI Minhoca{posicaoMinhoca= Just (x-1,y),jetpackMinhoca = municao-1,vidaMinhoca =k
                                                              ,bazucaMinhoca=mB,dinamiteMinhoca=mD
                                                              ,escavadoraMinhoca=mE,minaMinhoca=mM} boolMoveEsquerda False estado (((x-1,y):h):t)
                        else algoritmoPosicao posP posI Minhoca{posicaoMinhoca= Just posI,jetpackMinhoca = municao,vidaMinhoca = k  
                                                                ,bazucaMinhoca=mB,dinamiteMinhoca=mD
                                                                ,escavadoraMinhoca=mE,minaMinhoca=mM} boolMoveEsquerda False estado [[posI]]
                    where posDir = (x,y+1)
                          posDirCima = (x-1,y+1)
                          posDirBaixo = (x+1,y+1)
                          avancaParaBaixo = ePosicaoEstadoLivre posDirBaixo estado
                          avancaParaCima = ePosicaoEstadoLivre posDirCima estado
                          dim = dimensaoMatriz mapa
algoritmoNoAr :: Posicao -> Posicao -> Minhoca -> Bool -> Bool -> Estado -> [[Posicao]]-> [[Posicao]]
algoritmoNoAr posPretendida@(p1,_) posInicial Minhoca{posicaoMinhoca = Just posAtual@(x,y) ,jetpackMinhoca = mJ
        ,bazucaMinhoca=mB,minaMinhoca = mM,dinamiteMinhoca=mD
        ,escavadoraMinhoca=mE,vidaMinhoca = k} movEsquerda movDireita 
        estado@Estado{mapaEstado=mapa} (h:t)
    | movEsquerda = 
            if validoEsquerda && validoCima && mJ >= (x-p1)
                then algoritmoPosicao posPretendida posInicial Minhoca{posicaoMinhoca= Just (x,y-1),
                                jetpackMinhoca =mJ-1,bazucaMinhoca=mB,minaMinhoca=mM,dinamiteMinhoca=mD,
                                escavadoraMinhoca=mE,vidaMinhoca=k} movEsquerda movDireita estado (((x,y-1):h):t)
                                            ++
                     algoritmoPosicao posPretendida posInicial Minhoca{posicaoMinhoca= Just (x-1,y),
                                jetpackMinhoca =mJ-1,bazucaMinhoca=mB,minaMinhoca=mM,dinamiteMinhoca=mD,
                                escavadoraMinhoca=mE,vidaMinhoca=k} movEsquerda movDireita estado (((x-1,y):h):t)
            else  algoritmoPosicao posPretendida posInicial Minhoca{posicaoMinhoca= Just proxPosEsq,
                                jetpackMinhoca =mJ-1,bazucaMinhoca=mB,minaMinhoca=mM,dinamiteMinhoca=mD,
                                escavadoraMinhoca=mE,vidaMinhoca=k} novoBoolEsq movDireita estado 
                                    (calculaLista proxPosEsq posInicial (h:t))
    | movDireita = if validoDireita && validoCima && mJ >= (x-p1)
                then algoritmoPosicao posPretendida posInicial Minhoca{posicaoMinhoca= Just (x,y+1),
                                jetpackMinhoca =mJ-1,bazucaMinhoca=mB,minaMinhoca=mM,dinamiteMinhoca=mD,
                                escavadoraMinhoca=mE,vidaMinhoca=k} movEsquerda movDireita estado (((x,y+1):h):t)
                                            ++
                     algoritmoPosicao posPretendida posInicial Minhoca{posicaoMinhoca= Just (x-1,y),
                                jetpackMinhoca =mJ-1,bazucaMinhoca=mB,minaMinhoca=mM,dinamiteMinhoca=mD,
                                escavadoraMinhoca=mE,vidaMinhoca=k} movEsquerda movDireita estado (((x-1,y):h):t)
            else algoritmoPosicao posPretendida posInicial Minhoca{posicaoMinhoca= Just proxPosDir,
                                jetpackMinhoca =mJ-1,bazucaMinhoca=mB,minaMinhoca=mM,dinamiteMinhoca=mD,
                                escavadoraMinhoca=mE,vidaMinhoca=k} movEsquerda novoBoolDir estado 
                                    (calculaLista proxPosDir posInicial (h:t))
    | otherwise = []
            where posValidaEsq = ePosicaoValida (x,y-1) dim
                  validoEsquerda = posValidaEsq
                                    && not(eTerrenoOpaco(encontraPosicaoMatriz1 (x,y-1) mapa))
                  posValidaCima = ePosicaoValida (x-1,y) dim 
                  validoCima = posValidaCima
                                    && not(eTerrenoOpaco(encontraPosicaoMatriz1 (x-1,y) mapa))
                  posValidaDireita = ePosicaoValida (x,y+1) dim 
                  validoDireita = posValidaDireita
                                    && not(eTerrenoOpaco(encontraPosicaoMatriz1 (x,y+1) mapa))
                  dim = dimensaoMatriz mapa
                  mS = mJ >= (x-p1)
                  mL = mJ>0
                  proxPosEsq = calculaPosicaoE validoEsquerda validoCima mS mL posInicial posAtual
                  proxPosDir = calculaPosicaoD validoDireita validoCima mS mL posInicial posAtual
                  novoBoolEsq = validoEsquerda || validoCima
                  novoBoolDir = validoDireita || validoCima
calculaPosicaoE :: Bool -> Bool -> Bool -> Bool -> Posicao -> Posicao -> Posicao 
calculaPosicaoE vE vC mS mL posI (x,y)
    | vE && mL = (x,y-1)
    | vC && mS = (x-1,y)
    | otherwise = posI
calculaPosicaoD :: Bool -> Bool -> Bool -> Bool -> Posicao -> Posicao -> Posicao 
calculaPosicaoD vE vC mS mL posI (x,y)
    | vE && mL = (x,y+1)
    | vC && mS = (x-1,y)
    | otherwise = posI
calculaLista :: Posicao -> Posicao -> [[Posicao]] -> [[Posicao]]
calculaLista pA pI (h:t)
    | pA==pI = [[pI]]
    | otherwise = (pA:h):t

{- TO DO LIST
1- uma funcao que pega na posicao pretendida , na lista de listas de posicoes de possivel movimento da minhoca(funcao algoritmo) 
    e retorna a proxima jogada e um bool (pares),sendo a jogada o prox movimento da minhoca tendo em conta a lista de posicoes 
    (ATENCAO!! fazer o reverse dessa lista antes) e o bool sendo o caso da minhoca chegar ou nao a essa posicao-}
                           
                
    


{- else if validoEsquerda && mJ>0 then 
                    [(x,y-1)]:algoritmoPosicao posPretendida posInicial Minhoca{posicaoMinhoca= Just (x,y-1),
                                jetpackMinhoca =mJ-1,bazucaMinhoca=mB,minaMinhoca=mM,dinamiteMinhoca=mD,
                                escavadoraMinhoca=mE,vidaMinhoca=k} movEsquerda movDireita estado ([(x,y-1)]:l)
                else if mj >= (x-pi) then 
                    [(x-1,y)]:algoritmoPosicao posPretendida posInicial Minhoca{posicaoMinhoca= Just (x-1,y),
                                jetpackMinhoca =mJ-1,bazucaMinhoca=mB,minaMinhoca=mM,dinamiteMinhoca=mD,
                                escavadoraMinhoca=mE,vidaMinhoca=k} movEsquerda movDireita estado ([(x-1,y)]:l)
                    else algoritmoPosicao posPretendida posInicial Minhoca{posicaoMinhoca= Just posInicial,
                                jetpackMinhoca =mJ-1,bazucaMinhoca=mB,minaMinhoca=mM,dinamiteMinhoca=mD,
                                escavadoraMinhoca=mE,vidaMinhoca=k} False movDireita estado ([posInicial])
        else  algoritmoPosicao posPretendida posInicial Minhoca{posicaoMinhoca= Just posInicial,
                                jetpackMinhoca =mJ-1,bazucaMinhoca=mB,minaMinhoca=mM,dinamiteMinhoca=mD,
                                escavadoraMinhoca=mE,vidaMinhoca=k} False movDireita estado ([posInicial])
            where validoEsquerdo = ePosicaoValida (x,y-1) dim 
                                    && not(eTerrenoOpaco(encontraPosicaoMatriz1 (x,y-1) mapa))
                  validoCima = ePosicaoValida (x-1,y) dim 
                                    && not(eTerrenoOpaco(encontraPosicaoMatriz1 (x-1,y) mapa))
                  validoDireita = ePosicaoValida (x,y+1) dim 
                                    && not(eTerrenoOpaco(encontraPosicaoMatriz1 (x,y+1) mapa))
                  dim = dimensaoMatriz mapa
                  municaoSubirSuficiente = mJ >= (x-p1)
                  municaoLadoSuficiente = mJ> 0 -}

