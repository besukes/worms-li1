{-# OPTIONS_GHC -Wno-incomplete-patterns #-}
{-|
Module      : Tarefa4
Description : Implementar uma tática de jogo.

Módulo para a realização da Tarefa 4 de LI1\/LP1 em 2025\/26.
-}
module Tarefa4 where

import Data.Either ( partitionEithers )

import Labs2025
    ( dimensaoMatriz,
      ePosicaoValida,
      encontraIndiceLista,
      encontraPosicaoMatriz1,
      movePosicao,
      Dimensao,
      Direcao(..),
      Posicao,
      Estado(..),
      Jogada(..),
      Mapa,
      Minhoca(..),
      NumMinhoca,
      NumObjeto,
      Objeto(Disparo, donoDisparo, posicaoDisparo, direcaoDisparo,
             tipoDisparo, tempoDisparo),
      Terreno(Ar, Agua, Terra,Pedra),
      Ticks,
      TipoArma(..),
      VidaMinhoca(Morta, Viva),
      encontraIndiceLista1 )
import Tarefa2 ( efetuaJogada )
import Tarefa3 ( aplicaDanos, avancaMinhoca, avancaObjeto, Danos )
import Tarefa0_2025(estaNoAr,ePosicaoEstadoLivre)

data PosicaoDestino = ForaDoMapa | ParaAgua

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
-----------------------------------------------------------------Funcao Principal da Tarefa4-----------------------------------------------------------------------
-------------------------------------------------------------------------------------------------------------------------------------------------------------------
-- | Para um número de ticks desde o início da tática, dado um estado, determina a próxima jogada.
jogadaTatica :: Ticks -> Estado -> (NumMinhoca,Jogada)
jogadaTatica t estado@Estado{minhocasEstado= mE , objetosEstado = _ , mapaEstado = mapa}
    | minhocasDisparam && not ( null $ procuraTerrenos mapa Terra) =
            destruirTerrenos lista estado t
    | otherwise = calculaMelhorJogada(funcaoAvancaMinhocas estado t 0)
                        where minhocasDisparam = temMunicaoMinhocas mE
                              lista = encontraMinhocaPosicaoMaisAcima (zip mE [0..(length mE)])
------------------------------------------------------------------------------------------------------------------------------------------------------------------------
destruirTerrenos :: [(Minhoca,NumMinhoca)] -> Estado -> Ticks -> (NumMinhoca,Jogada)
destruirTerrenos ((Minhoca{posicaoMinhoca=Just posicao,dinamiteMinhoca=mD,bazucaMinhoca=mB},n):t) estado@(Estado{mapaEstado=mapa}) ticks 
        | null terraAcima = if mB>0 && (tempo<ticks) then
                                    
                                   else if mD>0 && (tempo2<ticks) then

                                        else destruirTerrenos t estado ticks
        | otherwise = 
                    where terraAcima = existeTerraAcima posicao (procuraTerrenos mapa Terra)
destruirTerrenos _ _ _ = (0,Move Norte)


comparaListaDeDanos :: [Danos]->NumMinhoca->[(Danos,Int)]->[(Danos,Int)]->[Direcao]->Ticks->[([([Danos],Posicao)],NumMinhoca)]->Estado ->(NumMinhoca,Jogada)
comparaListaDeDanos (h:t) n ((danos,tempo):t1) l (d1:d2) ticks listaReferencia estadoReferencia
    | h==danos && tempo<ticks = (n,Dispara Bazuca d1)
    | otherwise = comparaListaDeDanos t n t1 l d2 ticks listaReferencia estadoReferencia
comparaListaDeDanos (h:t) n [] ((danos,tempo):t1) (d1:d2) ticks listaReferencia estadoReferencia
    | h==danos && tempo<ticks = (n,Dispara Dinamite d1)
    | otherwise = comparaListaDeDanos t n [] t1 d2 ticks listaReferencia estadoReferencia
comparaListaDeDanos _ _ _ _ _ ticks _ _= (0,Move Norte)
funcaoDevolveDanosFinais :: Either Objeto Danos -> Estado -> Int-> (Danos,Int)
funcaoDevolveDanosFinais (Left ob) estado n = funcaoDevolveDanosFinais (avancaObjeto estado 0 ob) estado (n+1)
funcaoDevolveDanosFinais (Right d) _ n = (d,n)

ondeAvanca :: Estado -> NumMinhoca -> [Posicao] -> (NumMinhoca,Jogada)
ondeAvanca estado@Estado{minhocasEstado=Minhoca{posicaoMinhoca=Just pos@(i,j),escavadoraMinhoca=mun}:t,mapaEstado=mapa} numM lista
    | mun>0 = calculaJogadaEscavadora lDirecao lista 
    | j<0 = ondeAvanca novoEstado (numM+1) lista
    | u-j > j && ePosicaoEstadoLivre (i-1,j+1) estado = (numM,Move Este)
    | u-j < j && ePosicaoEstadoLivre (i-1,j-1) estado = (numM,Move Oeste)
    | otherwise = ondeAvanca novoEstado (numM+1) lista
            where (_,u) = dimensaoMatriz mapa
                  lDirecao = [Sul,Norte,Este,Oeste,Nordeste,Noroeste,Sudeste,Sudoeste]
                  novoEstado = Estado{minhocasEstado=t,mapaEstado=mapa,objetosEstado=[]}
                  calculaJogadaEscavadora :: [Direcao] -> [Posicao] -> (NumMinhoca,Jogada)
                  calculaJogadaEscavadora [] _ = ondeAvanca novoEstado (numM+1) lista
                  calculaJogadaEscavadora (h:t1) l | elem (movePosicao h pos) l = (numM,Dispara Escavadora h)
                                                   | otherwise = calculaJogadaEscavadora t1 l

--------------------------------------------------------------------------------------------------------------------------------------------------------------------
--------------------------------------------------------------Pondera Qual a melhor minhoca para Avancar------------------------------------------------------------
--------------------------------------------------------------------------------------------------------------------------------------------------------------------

funcaoAvancaMinhocas :: Estado -> Ticks -> NumMinhoca -> [(NumMinhoca,Jogada,Int)]
funcaoAvancaMinhocas estado@Estado{minhocasEstado= (h:t) , objetosEstado = ob , mapaEstado = mapa} ticks nMinhoca
    | temMunicao h Dinamite || (temMunicao h Bazuca && calculaPosicaoAcima)
                =   if temMunicao h Bazuca then 
                        [(nMinhoca,Dispara Bazuca Sul,0)]
                    else (nMinhoca,Dispara Dinamite Sul,4):funcaoAvancaMinhocas novoEstado ticks (nMinhoca+1)
    | otherwise = if estaNaBorda pos dim then
                        (nMinhoca,jogadaMapa,0):funcaoAvancaMinhocas novoEstado ticks (nMinhoca+1)
                  else if (saiForaDoMapa || chegaNaAgua) && (lFM < ticks || lCA <ticks)
                        then (num,jogada,tamanhoLista):funcaoAvancaMinhocas novoEstado ticks (nMinhoca+1)
            else funcaoAvancaMinhocas novoEstado ticks (nMinhoca+1)
                    where (_,lForaDoMapa,saiForaDoMapa) = saiDoMapaOuAgua h nMinhoca estado ForaDoMapa
                          (_,lChegaNaAgua,chegaNaAgua) = saiDoMapaOuAgua h nMinhoca estado ParaAgua
                          lFM = length lForaDoMapa
                          lCA = length lChegaNaAgua
                          (listaMaisRapida,bool)= if lFM<lCA then
                                                (lForaDoMapa,saiForaDoMapa)
                                            else (lChegaNaAgua,chegaNaAgua)
                          tamanhoLista = length listaMaisRapida
                          (num,jogada,_) = calculaJogada (nMinhoca,listaMaisRapida,bool) estado
                          novoEstado = Estado{minhocasEstado= t , objetosEstado = ob , mapaEstado = mapa}
                          calculaPosicaoAcima = posAcimaLivre h estado
                          pos = calculaPosicaoMinhoca h
                          (_,jogadaMapa,_) = calculaJogada (nMinhoca,[pos],True) estado
                          dim = dimensaoMatriz mapa
funcaoAvancaMinhocas _ _ _ = []
estaNaBorda :: Posicao -> Dimensao -> Bool
estaNaBorda (x,y) (_,j) = x==0 || y==0 || j==0
posAcimaLivre :: Minhoca -> Estado -> Bool
posAcimaLivre Minhoca{posicaoMinhoca=Nothing} _ = False
posAcimaLivre Minhoca{vidaMinhoca = Morta} _ = False
posAcimaLivre Minhoca{posicaoMinhoca=Just (x,y)} e = ePosicaoEstadoLivre (x-1,y) e
calculaMelhorJogada :: [(NumMinhoca,Jogada,Int)] -> (NumMinhoca,Jogada)
calculaMelhorJogada [] = (0,Move Norte)
calculaMelhorJogada [(n,j,_)] = (n,j)
calculaMelhorJogada ((n,j,i):(n1,j1,i1):t) | i<i1 = calculaMelhorJogada ((n,j,i):t)
                                           | otherwise = calculaMelhorJogada ((n1,j1,i1):t)
--------------------------------------------------------------------------------------------------------------------------------------------------------------------
---------------------------------------------------------------Encontrar todos os Terrenos de um dado Tipo----------------------------------------------------------
--------------------------------------------------------------------------------------------------------------------------------------------------------------------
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
-----------------------------------------------------------------------------------------------------------------------------------------------------------------------
-------------------------------------------------------------Funcoes Interessantes sobre minhocas----------------------------------------------------------------------
-----------------------------------------------------------------------------------------------------------------------------------------------------------------------
temMunicaoMinhocas :: [Minhoca] -> Bool
temMunicaoMinhocas [] = False
temMunicaoMinhocas l = foldr ((||).municaoUmaMinhoca) False l
municaoUmaMinhoca :: Minhoca -> Bool
municaoUmaMinhoca Minhoca{bazucaMinhoca = mun2,escavadoraMinhoca=mun3,minaMinhoca=mun4,dinamiteMinhoca=mun5}
        =  mun2 > 0 || mun3 >0 || mun4 > 0 || mun5 >0
temMunicao :: Minhoca -> TipoArma -> Bool
temMunicao Minhoca{posicaoMinhoca=Nothing} _= False
temMunicao Minhoca{vidaMinhoca=Morta} _= False
temMunicao Minhoca{jetpackMinhoca = m1,minaMinhoca=m2,bazucaMinhoca=m3,dinamiteMinhoca=m4,escavadoraMinhoca=m5} arma
    = case arma of
        Jetpack -> m1>0
        Mina -> m2>0
        Bazuca -> m3>0
        Dinamite -> m4>0
        Escavadora -> m5>0
calculaPosicaoMinhoca :: Minhoca -> Posicao
calculaPosicaoMinhoca Minhoca{posicaoMinhoca=Nothing} = (-1,-1)
calculaPosicaoMinhoca Minhoca{vidaMinhoca=Morta} = (-1,-1)
calculaPosicaoMinhoca Minhoca{posicaoMinhoca=Just k} = k
-------------------------------------------------------------------------------------------------------------------------------------------------------------------
----------------------------------------------------------Ordena as Minhocas pelas que estao mais Acima------------------------------------------------------------
-------------------------------------------------------------------------------------------------------------------------------------------------------------------
encontraMinhocaPosicaoMaisAcima :: [(Minhoca,NumMinhoca)] -> [(Minhoca,NumMinhoca)]
encontraMinhocaPosicaoMaisAcima [] = []
encontraMinhocaPosicaoMaisAcima ((minhoca@Minhoca{posicaoMinhoca=Nothing},n):t) = encontraMinhocaPosicaoMaisAcima t ++ [(minhoca,n)]
encontraMinhocaPosicaoMaisAcima ((minhoca@Minhoca{vidaMinhoca=Morta},n):t) = encontraMinhocaPosicaoMaisAcima t ++ [(minhoca,n)]
encontraMinhocaPosicaoMaisAcima ((minhoca@Minhoca{posicaoMinhoca=Just (x,y)},n):t) 
            = encontraMinhocaPosicaoMaisAcima[ h | h@(m,_) <- t , encontraSeEmCima m (x,y)] 
                                                ++ 
                                           [(minhoca,n)] 
                                                ++ 
              encontraMinhocaPosicaoMaisAcima[ h | h@(m,_) <- t , not(encontraSeEmCima m (x,y))]
encontraSeEmCima :: Minhoca -> Posicao -> Bool
encontraSeEmCima Minhoca{posicaoMinhoca=Nothing} _ = False
encontraSeEmCima Minhoca{vidaMinhoca=Morta} _ = False
encontraSeEmCima Minhoca{posicaoMinhoca=Just (i,_)} (x,_) = x-i<0
existeTerraAcima :: Posicao -> [Posicao] -> [Posicao]
existeTerraAcima _ [] = False
existeTerraAcima (x,y) lista = filter (\(i,j) -> x-i>0) lista
-----------------------------------------------------------------------------------------------------------------------------------------------------------------------
------------------------------------------------Calcula a Jogada da Minhoca tendo em conta a movimentacao da mesma-----------------------------------------------------
-----------------------------------------------------------------------------------------------------------------------------------------------------------------------
calculaJogada :: (NumMinhoca,[Posicao],Bool) -> Estado -> (NumMinhoca,Jogada,Bool)
calculaJogada (i,_,False) _= (i,Move Norte,False)
calculaJogada(i,[],_) _= (i,Move Norte,False)
calculaJogada(i,l,True) estado@Estado{mapaEstado=mapa,minhocasEstado=mE}= jogadaAux (reverse l)
    where (_,coluna) = dimensaoMatriz mapa
          jogadaAux :: [Posicao]  -> (NumMinhoca,Jogada,Bool)
          jogadaAux [(x,y)] | x == 0 = if ePosicaoEstadoLivre (x+1,y) estado && temMunJetpack then
                                            (i,Dispara Jetpack Norte,True)
                                       else(i,Move Norte,True)
                            | not (estaNoAr mapa (x,y)) = (i,testaColuna y coluna,True)
                            | otherwise = (i,Move Norte,False)
          jogadaAux ((x,y):(e,r):_) = (i,moveMinhoca (x,y) (e,r),True)
          temMunJetpack = temMunicao (encontraIndiceLista1 i mE) Jetpack
testaColuna :: Int -> Int -> Jogada
testaColuna j coluna | j == 0 = Move Oeste
                     | j == coluna = Move Este
moveMinhoca :: Posicao -> Posicao -> Jogada
moveMinhoca (x,y) (i,j) | dif == (-1,0) = Move Norte
                        | dif == (1,0) = Move Sul
                        | dif  == (-1,-1) = Move Noroeste
                        | dif == (-1,1) = Move Nordeste
                        | dif == (0,-1) = Move Oeste
                        | dif == (0,1) = Move Este
                        | dif == (1,-1) = Move Sudoeste
                        | dif == (1,1) = Move Sudeste
        where dif = (i-x,j-y)
-----------------------------------------------------------------------------------------------------------------------------------------------------------------------
---------------------------------------------Verifica se uma Minhoca sai do Mapa e retorna o Caminho mais proximo para tal---------------------------------------------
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
saiDoMapaOuAgua::  Minhoca -> NumMinhoca -> Estado -> PosicaoDestino -> (NumMinhoca,[Posicao],Bool)
saiDoMapaOuAgua Minhoca{posicaoMinhoca = Nothing} _ _ _= (0,[],False)
saiDoMapaOuAgua Minhoca{vidaMinhoca = Morta} _ _ _= (0,[],False)
saiDoMapaOuAgua minhoca@Minhoca{jetpackMinhoca = _ ,posicaoMinhoca = Just (xi,yi),vidaMinhoca = Viva _} indice estado@Estado{mapaEstado = mapa} pDestino
    | not (ePosicaoValida (xi,yi) (dimensaoMatriz mapa) ) = (indice,[],True)
    | otherwise = case pDestino of
                    ForaDoMapa -> (indice,saiMaisRapidamente,boolMapa)
                    _ -> (indice,chegaNaAgua,boolAgua)
        where boolMapa = not (null saiMaisRapidamente)
              boolAgua = not (null chegaNaAgua)
              dim@(_,u) = dimensaoMatriz mapa
              lExtremos = extremosMatrizFiltra (posicoesExtremos dim)
              lExtremosFiltrada = sortMaisProxima(filter (\h -> ePosicaoEstadoLivre h estado) lExtremos) (xi,yi)
              lAgua = procuraTerrenos mapa Agua
              lAguaFiltrada = sortMaisProxima(filter (\h -> ePosicaoEstadoLivre h estado) lAgua) (xi,yi)
              chegaNaAgua = funcaoChegaNaPosicao (xi,yi) indice estimativaTicks estado lAguaFiltrada
              estimativaTicks = 9.6*log(fromIntegral(div u 2))
              saiMaisRapidamente = funcaoChegaNaPosicao (xi,yi) indice estimativaTicks estado lExtremosFiltrada

{-Função que ordena a lista de procura de posições para ser em ordem crescente , tendo em conta a distância dessa mesma posição
à posição da minhoca-}
sortMaisProxima :: [Posicao] -> Posicao -> [Posicao]
sortMaisProxima [] _ = []
sortMaisProxima ((p1,p2):t) (x,y) = sortMaisProxima [k | k@(k1,k2) <- t , (k1-x)*(k1-x) + (k2-y)*(k2-y) < d] (x,y) ++ [(p1,p2)]
                                    ++ sortMaisProxima [k | k@(k1,k2) <- t , (k1-x)*(k1-x) + (k2-y)*(k2-y) >= d] (x,y)
            where d = (p1-x)*(p1-x) + (p2-y)*(p2-y)
funcaoChegaNaPosicao :: Posicao -> Int -> Float -> Estado -> [Posicao] -> [Posicao]
funcaoChegaNaPosicao _ _ _ _ [] = []
funcaoChegaNaPosicao posMinhoca@(_,_) nMinhoca estimativa estado (h:t) 
    | not (null listaAlgoritmo) = listaAlgoritmo
    | otherwise = funcaoChegaNaPosicao posMinhoca nMinhoca estimativa estado t
        where (_,listaAlgoritmo) = chegaNaPosicao nMinhoca h estado
minhocasSaemDoMapa :: Estado -> [(NumMinhoca,[Posicao],Bool)]
minhocasSaemDoMapa estado@Estado{minhocasEstado=l} = map (\(minhoca,numM) -> saiDoMapaOuAgua minhoca numM estado ForaDoMapa) lista
        where lista = minhocaPar l 1
minhocaPar :: [Minhoca] -> Int -> [(Minhoca,NumMinhoca)]
minhocaPar [] _= []
minhocaPar (h:t) n = (h,n-1):minhocaPar t (n+1) -- tem sempre que ser chamada com n=1
-----------------------------------------------------------------------------------------------------------------------------------------------------------------------
-------------------------------------------Verifica se uma Minhoca chega numa Posicao e retorna o Caminho mais proximo para tal----------------------------------------
-----------------------------------------------------------------------------------------------------------------------------------------------------------------------
chegaNaPosicao :: NumMinhoca -> Posicao -> Estado -> (NumMinhoca,[Posicao])
chegaNaPosicao numM posDesejada estado@Estado{minhocasEstado = l ,mapaEstado = m}
    | x<0 || y <0 = (-1,[])
    | otherwise = (numM,filtraCaminho listaPosicoes)
        where minhocaSelecionada@Minhoca{posicaoMinhoca= Just (x,y)} = auxEncontraMinhoca (encontraIndiceLista numM l)
              listaPosicoes = algoritmoPosicao posDesejada (x,y) minhocaSelecionada True True ticksEsperados estado [[(x,y)]]
              ticksEsperados = 9.6*log(fromIntegral(div u 2))
              (_,u) = dimensaoMatriz m
              auxEncontraMinhoca :: Maybe Minhoca -> Minhoca
              auxEncontraMinhoca (Just minhoca@Minhoca{posicaoMinhoca=Just _}) = minhoca
              auxEncontraMinhoca _ = Minhoca{posicaoMinhoca=Just (-1,-1),vidaMinhoca=Morta,jetpackMinhoca=0
                                            ,dinamiteMinhoca=0,bazucaMinhoca=0,minaMinhoca=0,escavadoraMinhoca=0}
filtraCaminho :: [[Posicao]] -> [Posicao]
filtraCaminho [] = []
filtraCaminho [x] = x
filtraCaminho (h1:h2:t) | length h1 <= length h2 
                            = filtraCaminho (h1:t)
                        | otherwise = filtraCaminho(h2:t)
-----------------------------------------------------------------------------------------------------------------------------------------------------------------------
------------------------------------------------------------------Calcula os Extremos de um Mapa-----------------------------------------------------------------------
-----------------------------------------------------------------------------------------------------------------------------------------------------------------------
extremosMatrizFiltra :: [Posicao] -> [Posicao]
extremosMatrizFiltra [] = []
extremosMatrizFiltra (h:t) | elem h t = extremosMatrizFiltra t
                           | otherwise = h:extremosMatrizFiltra t
posicoesExtremos :: Dimensao -> [Posicao]
posicoesExtremos (i,j) = calculaLinhas (i,j) (i,j) ++ calculaColunas (i,j) (i,j)
    where calculaLinhas :: Dimensao -> Dimensao -> [Posicao]
          calculaLinhas (d1,d2) (x,y) | y==0 && x==0 = [(0,0)]
                                      | d1==0 = (0,y):calculaLinhas (0,d2) (0,y-1)
                                      | d2==0 = (x,0):calculaLinhas (d1-x,d2) (0,y)
                                      | otherwise = (d1,d2):calculaLinhas (d1,d2-1) (x,y)
          calculaColunas :: Dimensao -> Dimensao -> [Posicao]
          calculaColunas (d1,d2) (x,y) | x==0 = [(0,0)]
                                       | d2==0 = (x,0):calculaColunas (d1,d2) (x-1,y)
                                       | d1==0 = (0,y):calculaColunas (d1,d2-y) (x,y)
                                       | otherwise = (d1,d2):calculaColunas (d1-1,d2) (x,y)
-----------------------------------------------------------------------------------------------------------------------------------------------------------------------
---------------------------------------Algoritmo que verifica se uma Minhoca chega a uma posicao e retorna todas as posicoes movimentacoes dela------------------------
-----------------------------------------------------------------------------------------------------------------------------------------------------------------------
algoritmoPosicao :: Posicao -> Posicao -> Minhoca -> Bool -> Bool -> Float -> Estado -> [[Posicao]]-> [[Posicao]]
algoritmoPosicao posPretendida@(p1,p2) posInicial@(i1,i2)
        minhoca@Minhoca{posicaoMinhoca = Just posAtual@(x,y) ,jetpackMinhoca = mJ
                        ,bazucaMinhoca=mB,minaMinhoca = mM,dinamiteMinhoca=mD
                        ,escavadoraMinhoca=mE,vidaMinhoca = k} movEsquerda movDireita ticksEsperados estado@Estado{mapaEstado=mapa} l@(h:t)
    | posInicial == posPretendida = l
    | otimizadora posInicial l 0 = []
    | ticksEsperados < 0 = []
    | not (ePosicaoValida posAtual dim) || not(ePosicaoEstadoLivre posPretendida estado) = []
    | encontraPosicaoMatriz1 posAtual mapa == Agua = []
    | (p2==y) && p1<x && ePosicaoEstadoLivre (x-1,y) estado && mJ>0 
                =  algoritmoPosicao posPretendida posInicial Minhoca{posicaoMinhoca = Just (x-1,y) ,jetpackMinhoca = mJ-1
                                        ,bazucaMinhoca=mB,minaMinhoca = mM,dinamiteMinhoca=mD
                                        ,escavadoraMinhoca=mE,vidaMinhoca = k} movEsquerda movDireita (ticksEsperados-1) estado (((x-1,y):h):t)
    | p1==x && p2==y = if ePosicaoEstadoLivre (i1+1,i2) estado 
                            then l
                        else    if movDireita then 
                                    l ++ algoritmoPosicao posPretendida posInicial Minhoca{posicaoMinhoca = Just posInicial ,jetpackMinhoca = mJ
                                                                ,bazucaMinhoca=mB,minaMinhoca = mM,dinamiteMinhoca=mD
                                                                ,escavadoraMinhoca=mE,vidaMinhoca = k} False True (fromIntegral(length l)) 
                                                                estado [[posInicial]]
                                else l
    | ePosicaoEstadoLivre (x+1,y) estado =
        if (x,y)==posInicial then 
            algoritmoPosicao posPretendida posInicial Minhoca{posicaoMinhoca = Just (x+1,y) ,jetpackMinhoca = mJ
                                                    ,bazucaMinhoca=mB,minaMinhoca = mM,dinamiteMinhoca=mD
                                                    ,escavadoraMinhoca=mE,vidaMinhoca = k} movEsquerda movDireita (ticksEsperados-1) estado (((x+1,y):h):t)
        else    if movEsquerda || movDireita then
                    algoritmoNoAr posPretendida posInicial minhoca movEsquerda movDireita ticksEsperados estado l
                else []
    | not(ePosicaoValida (x+1,y) dim) = algoritmoNoAr posPretendida posInicial minhoca movEsquerda movDireita ticksEsperados estado l
    | otherwise = if movEsquerda then
                        algoritmoEsquerda posPretendida posInicial minhoca movDireita ticksEsperados estado l
                  else if movDireita then
                            algoritmoDireita posPretendida posInicial minhoca movEsquerda ticksEsperados estado l
                       else []
                            where dim = dimensaoMatriz mapa
algoritmoEsquerda :: Posicao -> Posicao -> Minhoca -> Bool -> Float -> Estado -> [[Posicao]] -> [[Posicao]]
algoritmoEsquerda posP posI Minhoca{posicaoMinhoca= Just (x,y),jetpackMinhoca = municao,vidaMinhoca =k
                                        ,bazucaMinhoca=mB,dinamiteMinhoca=mD
                                        ,escavadoraMinhoca=mE,minaMinhoca=mM} boolMoveDireita estimativa estado@Estado{mapaEstado=mapa} (h:t)
    | otimizadora posI (h:t) 0 = []
    | ePosicaoEstadoLivre posEsq estado
        = if estaNoAr mapa posEsq then
            algoritmoPosicao posP posI Minhoca{posicaoMinhoca= Just posEsqBaixo,jetpackMinhoca = municao,vidaMinhoca =k
                                                    ,bazucaMinhoca=mB,dinamiteMinhoca=mD
                                                    ,escavadoraMinhoca=mE,minaMinhoca=mM} True boolMoveDireita (estimativa-1) estado ((posEsqBaixo:h):t)
          else algoritmoPosicao posP posI Minhoca{posicaoMinhoca= Just posEsq,jetpackMinhoca = municao,vidaMinhoca =k
                                                    ,bazucaMinhoca=mB,dinamiteMinhoca=mD
                                                    ,escavadoraMinhoca=mE,minaMinhoca=mM} True boolMoveDireita (estimativa-1) estado ((posEsq:h):t)
---------------------------------------------------------------------------------------------------------------------------------------------------------------------
---------------------------------------------------------------------------------------------------------------------------------------------------------------------
    | avancaParaCima || avancaParaBaixo
        = if avancaParaCima && avancaParaBaixo then
            algoritmoPosicao posP posI Minhoca{posicaoMinhoca = Just posEsqCima ,jetpackMinhoca = municao
                                                  ,vidaMinhoca =k,bazucaMinhoca=mB,dinamiteMinhoca=mD
                                                  ,escavadoraMinhoca=mE,minaMinhoca=mM} True boolMoveDireita (estimativa-1)estado ((posEsqCima:h):t)
                                                    ++
            algoritmoPosicao posP posI Minhoca{posicaoMinhoca = Just posEsqBaixo ,jetpackMinhoca = municao
                                                  ,vidaMinhoca =k,bazucaMinhoca=mB,dinamiteMinhoca=mD
                                                  ,escavadoraMinhoca=mE,minaMinhoca=mM} True boolMoveDireita (estimativa-1) estado ((posEsqBaixo:h):t)
---------------------------------------------------------------------------------------------------------------------------------------------------------------------
         else if avancaParaCima then
                algoritmoPosicao posP posI Minhoca{posicaoMinhoca = Just posEsqCima ,jetpackMinhoca = municao
                                                  ,vidaMinhoca =k,bazucaMinhoca=mB,dinamiteMinhoca=mD
                                                  ,escavadoraMinhoca=mE,minaMinhoca=mM} True boolMoveDireita (estimativa-1) estado ((posEsqCima:h):t)
              else algoritmoPosicao posP posI Minhoca{posicaoMinhoca = Just posEsqBaixo ,jetpackMinhoca = municao
                                                  ,vidaMinhoca =k,bazucaMinhoca=mB,dinamiteMinhoca=mD
                                                  ,escavadoraMinhoca=mE,minaMinhoca=mM} True boolMoveDireita (estimativa-1) estado ((posEsqBaixo:h):t)
---------------------------------------------------------------------------------------------------------------------------------------------------------------------
---------------------------------------------------------------------------------------------------------------------------------------------------------------------
    | otherwise = if not (ePosicaoValida posEsqCima dim) || not (ePosicaoValida posEsqBaixo dim) || not (ePosicaoValida posEsq dim)
                        then algoritmoPosicao posP posI Minhoca{posicaoMinhoca= Just posI,jetpackMinhoca = municao,vidaMinhoca =k
                                                            ,bazucaMinhoca=mB,dinamiteMinhoca=mD
                                                            ,escavadoraMinhoca=mE,minaMinhoca=mM} False boolMoveDireita estimativa estado [[posI]]
                                                            ++ 
                             algoritmoPosicao posP posI Minhoca{posicaoMinhoca= Just (x,y),jetpackMinhoca = municao,vidaMinhoca =k
                                                                ,bazucaMinhoca=mB,dinamiteMinhoca=mD
                                                                ,escavadoraMinhoca=mE,minaMinhoca=mM} False boolMoveDireita estimativaOriginal estado (h:t)
                  else if ePosicaoEstadoLivre (x-1,y) estado then
                            algoritmoPosicao posP posI Minhoca{posicaoMinhoca= Just (x-1,y),jetpackMinhoca = municao,vidaMinhoca =k
                                                              ,bazucaMinhoca=mB,dinamiteMinhoca=mD
                                                              ,escavadoraMinhoca=mE,minaMinhoca=mM} False boolMoveDireita (estimativa-1) estado (((x-1,y):h):t)
                                                                ++
                            algoritmoPosicao posP posI Minhoca{posicaoMinhoca= Just posI,jetpackMinhoca = municao,vidaMinhoca =k
                                                                ,bazucaMinhoca=mB,dinamiteMinhoca=mD
                                                                ,escavadoraMinhoca=mE,minaMinhoca=mM} False boolMoveDireita estimativaOriginal estado [[posI]]
                        else algoritmoPosicao posP posI Minhoca{posicaoMinhoca= Just posI,jetpackMinhoca = municao,vidaMinhoca =k
                                                                ,bazucaMinhoca=mB,dinamiteMinhoca=mD
                                                                ,escavadoraMinhoca=mE,minaMinhoca=mM} False boolMoveDireita estimativaOriginal estado [[posI]]
                    where posEsq = (x,y-1)
                          posEsqCima = (x-1,y-1)
                          posEsqBaixo = (x+1,y-1)
                          avancaParaBaixo = ePosicaoEstadoLivre posEsqBaixo estado
                          avancaParaCima = ePosicaoEstadoLivre posEsqCima estado
                          dim@(_,d2) = dimensaoMatriz mapa
                          estimativaOriginal = 9*log(fromIntegral (div d2 2))

algoritmoDireita :: Posicao -> Posicao -> Minhoca -> Bool -> Float -> Estado -> [[Posicao]] -> [[Posicao]]
algoritmoDireita posP posI Minhoca{posicaoMinhoca= Just (x,y),jetpackMinhoca = municao,vidaMinhoca =k
                                        ,bazucaMinhoca=mB,dinamiteMinhoca=mD,escavadoraMinhoca=mE
                                        ,minaMinhoca=mM} boolMoveEsquerda estimativa estado@Estado{mapaEstado=mapa} (h:t)
    | (posP == posDirCima && avancaParaCima) || (posP == posDirBaixo && avancaParaBaixo) || (posP==posDir && avancaDireita) 
            = (posP:h):t
    | otimizadora posI (h:t) 0 = []
    | avancaDireita
        = if estaNoAr mapa posDir then
            algoritmoPosicao posP posI Minhoca{posicaoMinhoca= Just posDirBaixo,jetpackMinhoca = municao,vidaMinhoca =k
                                                    ,bazucaMinhoca=mB,dinamiteMinhoca=mD
                                                    ,escavadoraMinhoca=mE,minaMinhoca=mM} boolMoveEsquerda True (estimativa-1) estado ((posDirBaixo:h):t)
                                                             ++
            algoritmoPosicao posP posI Minhoca{posicaoMinhoca= Just (x,y),jetpackMinhoca = municao,vidaMinhoca =k
                                                    ,bazucaMinhoca=mB,dinamiteMinhoca=mD
                                                    ,escavadoraMinhoca=mE,minaMinhoca=mM} True False (estimativa-1) estado (((x,y):h):t)
          else algoritmoPosicao posP posI Minhoca{posicaoMinhoca= Just posDir,jetpackMinhoca = municao,vidaMinhoca =k
                                                    ,bazucaMinhoca=mB,dinamiteMinhoca=mD
                                                    ,escavadoraMinhoca=mE,minaMinhoca=mM} boolMoveEsquerda True (estimativa-1) estado ((posDir:h):t)
-----------------------------------------------------------------------------------------------------------------------------------------------------------------------
-----------------------------------------------------------------------------------------------------------------------------------------------------------------------
    | avancaParaCima || avancaParaBaixo
        = if avancaParaCima && avancaParaBaixo then
            algoritmoPosicao posP posI Minhoca{posicaoMinhoca = Just posDirCima ,jetpackMinhoca = municao
                                                  ,vidaMinhoca =k,bazucaMinhoca=mB,dinamiteMinhoca=mD
                                                  ,escavadoraMinhoca=mE,minaMinhoca=mM} boolMoveEsquerda True (estimativa-1) estado ((posDirCima:h):t)
                                                            ++
            algoritmoPosicao posP posI Minhoca{posicaoMinhoca = Just posDirBaixo ,jetpackMinhoca = municao
                                                  ,vidaMinhoca =k,bazucaMinhoca=mB,dinamiteMinhoca=mD
                                                  ,escavadoraMinhoca=mE,minaMinhoca=mM} boolMoveEsquerda True (estimativa-1) estado ((posDirBaixo:h):t)
-----------------------------------------------------------------------------------------------------------------------------------------------------------------------
         else if avancaParaCima then
                algoritmoPosicao posP posI Minhoca{posicaoMinhoca = Just posDirCima ,jetpackMinhoca = municao
                                                  ,vidaMinhoca =k,bazucaMinhoca=mB,dinamiteMinhoca=mD
                                                  ,escavadoraMinhoca=mE,minaMinhoca=mM} boolMoveEsquerda True (estimativa-1) estado ((posDirCima:h):t)
              else algoritmoPosicao posP posI Minhoca{posicaoMinhoca = Just posDirBaixo ,jetpackMinhoca = municao
                                                  ,vidaMinhoca =k,bazucaMinhoca=mB,dinamiteMinhoca=mD
                                                  ,escavadoraMinhoca=mE,minaMinhoca=mM} boolMoveEsquerda True (estimativa-1) estado ((posDirBaixo:h):t)
-----------------------------------------------------------------------------------------------------------------------------------------------------------------------
-----------------------------------------------------------------------------------------------------------------------------------------------------------------------
    | otherwise = if not (ePosicaoValida posDirCima dim) || not (ePosicaoValida posDirBaixo dim) || not (ePosicaoValida posDir dim)
                        then algoritmoPosicao posP posI Minhoca{posicaoMinhoca= Just posI,jetpackMinhoca = municao,vidaMinhoca =k
                                                                ,bazucaMinhoca=mB,dinamiteMinhoca=mD
                                                                ,escavadoraMinhoca=mE,minaMinhoca=mM} boolMoveEsquerda False estimativaOriginal estado [[posI]]
                                                            ++
                             algoritmoPosicao posP posI Minhoca{posicaoMinhoca= Just (x,y),jetpackMinhoca = municao,vidaMinhoca =k
                                                                ,bazucaMinhoca=mB,dinamiteMinhoca=mD
                                                                ,escavadoraMinhoca=mE,minaMinhoca=mM} True False estimativa estado (h:t)            
                  else if ePosicaoEstadoLivre (x-1,y) estado then
                            algoritmoPosicao posP posI Minhoca{posicaoMinhoca= Just (x-1,y),jetpackMinhoca = municao,vidaMinhoca =k
                                                            ,bazucaMinhoca=mB,dinamiteMinhoca=mD
                                                            ,escavadoraMinhoca=mE,minaMinhoca=mM} boolMoveEsquerda False (estimativa-1) estado (((x-1,y):h):t)
                        else []
                    where posDir = (x,y+1)
                          posDirCima = (x-1,y+1)
                          posDirBaixo = (x+1,y+1)
                          avancaParaBaixo = ePosicaoEstadoLivre posDirBaixo estado
                          avancaParaCima = ePosicaoEstadoLivre posDirCima estado
                          avancaDireita = ePosicaoEstadoLivre posDir estado
                          dim@(_,d2) = dimensaoMatriz mapa
                          estimativaOriginal = 9*log(fromIntegral(div d2 2))

algoritmoNoAr :: Posicao -> Posicao -> Minhoca -> Bool -> Bool -> Float -> Estado -> [[Posicao]]-> [[Posicao]]
algoritmoNoAr posPretendida@(x1,y1) posInicial minhoca@Minhoca{posicaoMinhoca = Just posAtual@(x,y) ,jetpackMinhoca = mJ
        ,bazucaMinhoca=mB,minaMinhoca = mM,dinamiteMinhoca=mD
        ,escavadoraMinhoca=mE,vidaMinhoca = k} movEsquerda movDireita ticksEsperados
        estado@Estado{mapaEstado=mapa} (h:t)
    | ticksEsperados < 0 = []
    | otimizadora posAtual (h:t) 0 = []
    | posPretendida == posAtual = h:t
    | not(ePosicaoEstadoLivre posAtual estado) = []
    -- | otimizadora (x,y) (h:t) 0 = []
    | not(ePosicaoEstadoLivre (x+1,y) estado) && ePosicaoValida (x+1,y) dim 
            = algoritmoPosicao posPretendida posInicial minhoca movEsquerda movDireita ticksEsperados estado (h:t)
    | movEsquerda =
        if x-x1>0 then
            if mJ>0 then 
                    if (validoCima && validoNordeste) || (validoCima && validoEsquerda) || (validoEsquerda && validoNordeste) then
                                algoritmoNoAr posPretendida posInicial Minhoca{posicaoMinhoca= Just pos1,
                                        jetpackMinhoca =mJ-1,bazucaMinhoca=mB,minaMinhoca=mM,dinamiteMinhoca=mD,
                                        escavadoraMinhoca=mE,vidaMinhoca=k} movEsquerda movDireita (ticksEsperados-1) estado ((pos1:h):t)
                                                                        ++
                                algoritmoNoAr posPretendida posInicial Minhoca{posicaoMinhoca= Just pos2,
                                        jetpackMinhoca =mJ-1,bazucaMinhoca=mB,minaMinhoca=mM,dinamiteMinhoca=mD,
                                        escavadoraMinhoca=mE,vidaMinhoca=k} movEsquerda movDireita (ticksEsperados-1) estado ((pos2:h):t)
-----------------------------------------------------------------------------------------------------------------------------------------------------------------------------
                    else algoritmoPosicao posPretendida posInicial Minhoca{posicaoMinhoca= Just posNovaEsq,
                                    jetpackMinhoca =mJ-1,bazucaMinhoca=mB,minaMinhoca=mM,dinamiteMinhoca=mD,
                                    escavadoraMinhoca=mE,vidaMinhoca=k} movEsquerda movDireita (ticksEsperados-1) estado ((posNovaEsq:h):t)
            else [] 
-----------------------------------------------------------------------------------------------------------------------------------------------------------------------------
        else if x==x1 then 
                if validoEsquerda then
                    algoritmoNoAr posPretendida posInicial Minhoca{posicaoMinhoca= Just (x,y-1),
                                        jetpackMinhoca =mJ-1,bazucaMinhoca=mB,minaMinhoca=mM,dinamiteMinhoca=mD,
                                        escavadoraMinhoca=mE,vidaMinhoca=k} True False (ticksEsperados-1) estado (((x,y-1):h):t)
                else []
            else if validoBaixo || (validoEsquerda && mJ>0) then 
                    if validoBaixo && validoEsquerda && mJ>0 then
                                algoritmoNoAr posPretendida posInicial Minhoca{posicaoMinhoca= Just (x+1,y),
                                        jetpackMinhoca =mJ,bazucaMinhoca=mB,minaMinhoca=mM,dinamiteMinhoca=mD,
                                        escavadoraMinhoca=mE,vidaMinhoca=k} True False (ticksEsperados-1) estado (((x+1,y):h):t)
                                                                        ++
                                algoritmoNoAr posPretendida posInicial Minhoca{posicaoMinhoca= Just (x,y-1),
                                        jetpackMinhoca =mJ-1,bazucaMinhoca=mB,minaMinhoca=mM,dinamiteMinhoca=mD,
                                        escavadoraMinhoca=mE,vidaMinhoca=k} True False (ticksEsperados-1) estado (((x,y-1):h):t)
--------------------------------------------------------------------------------------------------------------------------------------------------------------------------
                    else if validoEsquerda && mJ>0 then
                                algoritmoNoAr posPretendida posInicial Minhoca{posicaoMinhoca= Just (x,y-1),
                                        jetpackMinhoca =mJ-1,bazucaMinhoca=mB,minaMinhoca=mM,dinamiteMinhoca=mD,
                                        escavadoraMinhoca=mE,vidaMinhoca=k} True False (ticksEsperados-1) estado (((x,y-1):h):t)
----------------------------------------------------------------------------------------------------------------------------------------------------------------------
                         else  algoritmoNoAr posPretendida posInicial Minhoca{posicaoMinhoca= Just (x+1,y),
                                        jetpackMinhoca =mJ,bazucaMinhoca=mB,minaMinhoca=mM,dinamiteMinhoca=mD,
                                        escavadoraMinhoca=mE,vidaMinhoca=k} True False (ticksEsperados-1) estado (((x+1,y):h):t)
                else []
--------------------------------------------------------------------------------------------------------------------------------------------------------------------
--------------------------------------------------------------------------------------------------------------------------------------------------------------------
--------------------------------------------------------------------------------------------------------------------------------------------------------------------
    | movDireita = 
        if x-x1>0 then
            if mJ>0 then
                if (validoCima && validoNordeste) || (validoCima && validoEsquerda) || (validoEsquerda && validoNordeste) then
                            algoritmoNoAr posPretendida posInicial Minhoca{posicaoMinhoca= Just pos3,
                                    jetpackMinhoca =mJ-1,bazucaMinhoca=mB,minaMinhoca=mM,dinamiteMinhoca=mD,
                                    escavadoraMinhoca=mE,vidaMinhoca=k} movEsquerda movDireita (ticksEsperados-1) estado ((pos3:h):t)
                                                                        ++
                            algoritmoNoAr posPretendida posInicial Minhoca{posicaoMinhoca= Just pos4,
                                    jetpackMinhoca =mJ-1,bazucaMinhoca=mB,minaMinhoca=mM,dinamiteMinhoca=mD,
                                    escavadoraMinhoca=mE,vidaMinhoca=k} movEsquerda movDireita (ticksEsperados-1) estado ((pos4:h):t)
-----------------------------------------------------------------------------------------------------------------------------------------------------------------------------
                else algoritmoPosicao posPretendida posInicial Minhoca{posicaoMinhoca= Just posNovaDir,
                            jetpackMinhoca =mJ-1,bazucaMinhoca=mB,minaMinhoca=mM,dinamiteMinhoca=mD,
                            escavadoraMinhoca=mE,vidaMinhoca=k} movEsquerda movDireita (ticksEsperados-1) estado ((posNovaDir:h):t)
            else [] 
-----------------------------------------------------------------------------------------------------------------------------------------------------------------------------
        else if y1-y>0 then
                    if validoBaixo || (validoDireita && mJ>0) then 
                        if validoBaixo && validoDireita && mJ>0 then
                                algoritmoNoAr posPretendida posInicial Minhoca{posicaoMinhoca= Just (x+1,y),
                                        jetpackMinhoca =mJ,bazucaMinhoca=mB,minaMinhoca=mM,dinamiteMinhoca=mD,
                                        escavadoraMinhoca=mE,vidaMinhoca=k} False movDireita (ticksEsperados-1) estado (((x+1,y):h):t)
                                                                        ++
                                algoritmoNoAr posPretendida posInicial Minhoca{posicaoMinhoca= Just (x,y+1),
                                        jetpackMinhoca =mJ-1,bazucaMinhoca=mB,minaMinhoca=mM,dinamiteMinhoca=mD,
                                        escavadoraMinhoca=mE,vidaMinhoca=k} False movDireita (ticksEsperados-1) estado (((x,y+1):h):t)
--------------------------------------------------------------------------------------------------------------------------------------------------------------------------
                        else if validoDireita && mJ>0 then
                                algoritmoNoAr posPretendida posInicial Minhoca{posicaoMinhoca= Just (x,y+1),
                                        jetpackMinhoca =mJ-1,bazucaMinhoca=mB,minaMinhoca=mM,dinamiteMinhoca=mD,
                                        escavadoraMinhoca=mE,vidaMinhoca=k} False movDireita (ticksEsperados-1) estado (((x,y+1):h):t)
----------------------------------------------------------------------------------------------------------------------------------------------------------------------
                            else   algoritmoNoAr posPretendida posInicial Minhoca{posicaoMinhoca= Just (x+1,y),
                                        jetpackMinhoca =mJ,bazucaMinhoca=mB,minaMinhoca=mM,dinamiteMinhoca=mD,
                                        escavadoraMinhoca=mE,vidaMinhoca=k} False movDireita (ticksEsperados-1) estado (((x+1,y):h):t)
                    else []
--------------------------------------------------------------------------------------------------------------------------------------------------------------------
                else if y1 == y then
                            if validoBaixo then 
                                    algoritmoNoAr posPretendida posInicial Minhoca{posicaoMinhoca= Just (x+1,y),
                                        jetpackMinhoca =mJ,bazucaMinhoca=mB,minaMinhoca=mM,dinamiteMinhoca=mD,
                                        escavadoraMinhoca=mE,vidaMinhoca=k} False movDireita (ticksEsperados-1) estado (((x+1,y):h):t)
                            else []
                    else if validoBaixo || (validoEsquerda && mJ>0) then 
                            if validoBaixo && validoEsquerda && mJ>0 then
                                algoritmoNoAr posPretendida posInicial Minhoca{posicaoMinhoca= Just (x+1,y),
                                        jetpackMinhoca =mJ,bazucaMinhoca=mB,minaMinhoca=mM,dinamiteMinhoca=mD,
                                        escavadoraMinhoca=mE,vidaMinhoca=k} True False (ticksEsperados-1) estado (((x+1,y):h):t)
                                                                        ++
                                algoritmoNoAr posPretendida posInicial Minhoca{posicaoMinhoca= Just (x,y-1),
                                        jetpackMinhoca =mJ-1,bazucaMinhoca=mB,minaMinhoca=mM,dinamiteMinhoca=mD,
                                        escavadoraMinhoca=mE,vidaMinhoca=k} True False (ticksEsperados-1) estado (((x,y-1):h):t)
--------------------------------------------------------------------------------------------------------------------------------------------------------------------------
                            else if validoEsquerda && mJ>0 then
                                algoritmoNoAr posPretendida posInicial Minhoca{posicaoMinhoca= Just (x,y-1),
                                        jetpackMinhoca =mJ-1,bazucaMinhoca=mB,minaMinhoca=mM,dinamiteMinhoca=mD,
                                        escavadoraMinhoca=mE,vidaMinhoca=k} True False (ticksEsperados-1) estado (((x,y-1):h):t)
----------------------------------------------------------------------------------------------------------------------------------------------------------------------
                                else   algoritmoNoAr posPretendida posInicial Minhoca{posicaoMinhoca= Just (x+1,y),
                                        jetpackMinhoca =mJ,bazucaMinhoca=mB,minaMinhoca=mM,dinamiteMinhoca=mD,
                                        escavadoraMinhoca=mE,vidaMinhoca=k} True False (ticksEsperados-1) estado (((x+1,y):h):t)
                          else [] 
--------------------------------------------------------------------------------------------------------------------------------------------------------------------
    | otherwise = []
            where validoNoroeste = ePosicaoValida (x-1,y-1) dim 
                                    && ePosicaoEstadoLivre (x-1,y-1) estado
                  validoCima = ePosicaoValida (x-1,y) dim
                                    && ePosicaoEstadoLivre (x-1,y) estado
                  validoEsquerda = ePosicaoValida (x,y-1) dim 
                                    && ePosicaoEstadoLivre (x,y-1) estado
                  validoNordeste = ePosicaoValida (x-1,y+1) dim 
                                    && ePosicaoEstadoLivre (x-1,y+1) estado
                  validoBaixo = ePosicaoValida (x+1,y) dim
                                    && ePosicaoEstadoLivre (x+1,y) estado
                  validoDireita = ePosicaoValida (x,y+1) dim 
                                    && ePosicaoEstadoLivre (x,y+1) estado
                  dim = dimensaoMatriz mapa
                  (pos1,pos2) = calculaPosicaoParEsq validoEsquerda validoCima validoNoroeste posAtual
                  (pos3,pos4) = calculaPosicaoParDir validoDireita validoCima validoNordeste posAtual
                  posNovaEsq = calculaPosicaoE validoEsquerda validoCima validoNoroeste posInicial posAtual
                  posNovaDir = calculaPosicaoD validoDireita validoCima validoNordeste posInicial posAtual
-----------------------------------------------------------------------------------------------------------------------------------------------------------------------
---------------------------------------------------------------Funcoes Auxiliares da Funcao AlgoritmoNoAr--------------------------------------------------------------
-----------------------------------------------------------------------------------------------------------------------------------------------------------------------
calculaPosicaoE :: Bool -> Bool -> Bool -> Posicao -> Posicao -> Posicao
calculaPosicaoE vE vC vNO posI (x,y)
    | vE = (x,y-1)
    | vC = (x-1,y)
    | vNO = (x-1,y-1)
    | otherwise = posI
calculaPosicaoD :: Bool -> Bool -> Bool -> Posicao -> Posicao -> Posicao
calculaPosicaoD vD vC vNE posI (x,y)
    | vD  = (x,y+1)
    | vC  = (x-1,y)
    | vNE = (x-1,y+1)
    | otherwise = posI
calculaLista :: Posicao -> Posicao -> [[Posicao]] -> [[Posicao]]
calculaLista pA pI (h:t)
    | pA==pI = [[pI]]
    | otherwise = (pA:h):t
calculaPosicaoParDir :: Bool -> Bool -> Bool -> Posicao -> (Posicao,Posicao)
calculaPosicaoParDir vD vC vNE (x,y) | vD && vC = ((x,y+1),(x-1,y))
                                     | vD && vNE = ((x,y+1),(x-1,y+1))
                                     | otherwise = ((x-1,y),(x-1,y+1))
calculaPosicaoParEsq :: Bool -> Bool -> Bool -> Posicao -> (Posicao,Posicao)
calculaPosicaoParEsq vE vC vNO (x,y) | vE && vC = ((x,y-1),(x-1,y))
                                     | vE && vNO= ((x,y-1),(x-1,y-1))
                                     | otherwise = ((x-1,y),(x-1,y-1))
-----------------------------------------------------------------------------------------------------------------------------------------------------------------------
---------------------------------------------------------------Funcao que otimiza o percurso da minhoca----------------------------------------------------------------
-----------------------------------------------------------------------------------------------------------------------------------------------------------------------                 
otimizadora :: Posicao -> [[Posicao]] -> Int -> Bool
otimizadora _ [] n = n>=2 
otimizadora p (h:t) n | n>=2 = True
                      | otherwise = otimizadora p t (fAux p h n)
        where fAux :: Posicao -> [Posicao] -> Int -> Int
              fAux _ [] i = i
              fAux pos (u:k) i | pos==u = fAux pos k (i+1)
                               | otherwise = fAux pos k i







estado8 :: Estado
estado8 =Estado
    { mapaEstado =
        [[Ar,Ar,Ar,Ar,Ar]
        ,[Ar,Ar,Ar,Ar,Ar]
        ,[Ar,Terra,Ar,Ar,Ar]
        ,[Terra,Terra,Terra,Terra,Agua]
        ,[Pedra,Pedra,Pedra,Ar,Agua]
        ]
    , objetosEstado =
        [Disparo {posicaoDisparo = (2,2), direcaoDisparo = Norte, tipoDisparo = Dinamite, tempoDisparo = Just 4, donoDisparo = 0}
        ,Disparo {posicaoDisparo = (2,3), direcaoDisparo = Norte, tipoDisparo = Mina, tempoDisparo = Nothing, donoDisparo = 0}
        ]
    , minhocasEstado =
        [
        Minhoca {posicaoMinhoca = Just (1,1), vidaMinhoca = Viva 100, jetpackMinhoca = 0, escavadoraMinhoca = 0, bazucaMinhoca = 0, minaMinhoca = 0, dinamiteMinhoca = 0}
        ]
    }                                                                   
