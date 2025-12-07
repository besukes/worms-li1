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
      Terreno(Ar, Agua, Terra),
      Ticks,
      TipoArma(..),
      VidaMinhoca(Morta, Viva),
      encontraIndiceLista1 )
import Tarefa2 ( efetuaJogada )
import Tarefa3 ( aplicaDanos, avancaMinhoca, avancaObjeto, Danos )
import Tarefa0_2025(estaNoAr,ePosicaoEstadoLivre,testaMinhoca)

data PosicaoDestino = ForaDoMapa | ParaAgua
data DirecaoDestruicao = Baixo | Lados | Cima 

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
            destruirTerrenos lista estado t k
    | otherwise = calculaMelhorJogada(funcaoAvancaMinhocas estado t 0)
                        where minhocasDisparam = temMunicaoMinhocas mE
                              lista = encontraMinhocaPosicaoMaisAcima (zip mE [0..(length mE)])
                              k = calculaEstragos estado Cima
------------------------------------------------------------------------------------------------------------------------------------------------------------------------
destruirTerrenos :: [(Minhoca,NumMinhoca)] -> Estado -> Ticks -> [([([Danos],Posicao)],NumMinhoca)] -> (NumMinhoca,Jogada)
destruirTerrenos [] e t _= calculaMelhorJogada(funcaoAvancaMinhocas e t 0)
destruirTerrenos l@((Minhoca{posicaoMinhoca=Just posicao,dinamiteMinhoca=mD,bazucaMinhoca=mB},_):t) estado@(Estado{mapaEstado=mapa}) ticks k
        | null terraAcima = if mD>0 || mB>0 then
                                if consegueDestruirSemCair then 
                                    comparaListaDeDanos l estado ticks novaLista novaLista Lados
                                else if null novaLista then 
                                        comparaListaDeDanos l estado ticks listaDanosBaixo listaDanosBaixo Baixo
                                     else comparaListaDeDanos l estado ticks novaLista novaLista Lados
                            else destruirTerrenos t estado ticks k
        | otherwise = comparaListaDeDanos l estado ticks k k Cima
                    where terraAcima = existeTerraAcima posicao (procuraTerrenos mapa Terra)
                          (consegueDestruirSemCair,novaLista) = calculaDestruicaoSemCair (calculaEstragos estado Lados)
                          listaDanosBaixo = calculaEstragos estado Baixo
destruirTerrenos _ _ _ _ = (0,Move Norte)

calculaDestruicaoSemCair :: [([([Danos],Posicao)],NumMinhoca)] -> (Bool,[([([Danos],Posicao)],NumMinhoca)])
calculaDestruicaoSemCair [] = (False,[])
calculaDestruicaoSemCair l1 = (not (null l2),l2)
            where l2 = map naoCaiMinhoca l1
naoCaiMinhoca :: ([([Danos],Posicao)],NumMinhoca) -> ([([Danos],Posicao)],NumMinhoca)
naoCaiMinhoca ([],n) = ([],n)
naoCaiMinhoca (lista,n)= (lista2,n)
        where lista2 = map naoCaiMinhoca2 lista
naoCaiMinhoca2 :: ([Danos],Posicao) -> ([Danos],Posicao)
naoCaiMinhoca2 ([],p) = ([],p)
naoCaiMinhoca2 (h:t,p) | elem (movePosicao Sul p) (converteDanos h) = naoCaiMinhoca2 (t,p)
                       | otherwise = (h:m,ms)
        where (m,ms) = naoCaiMinhoca2 (t,p)
converteDanos :: Danos -> [Posicao]
converteDanos [] = []
converteDanos ((p,_):t) = p:converteDanos t

comparaListaDeDanos :: [(Minhoca,NumMinhoca)]->Estado->Ticks->[([([Danos],Posicao)],NumMinhoca)]->[([([Danos],Posicao)],NumMinhoca)]->DirecaoDestruicao-> (NumMinhoca,Jogada)
comparaListaDeDanos (_:xs) e t [] listaReferencia _= destruirTerrenos xs e t listaReferencia
comparaListaDeDanos l@((_,indice):xs) e t (([],numMinhoca):t1) listaReferencia dD
        | indice == numMinhoca = comparaListaDeDanos xs e t listaReferencia listaReferencia dD
        | otherwise = comparaListaDeDanos l e t t1 listaReferencia dD
comparaListaDeDanos l@((m,i):_) e t (((danos,pos):t1,n):t2) listaReferencia dD
        | i == n = if calculaPosicaoMinhoca m == pos then
                        procuraDanos (m,i) danos t e dD
                   else if existeCaminho  then
                            (i,jogada)
                        else comparaListaDeDanos l e t ((t1,n):t2) listaReferencia dD
        | otherwise = comparaListaDeDanos l e t t2 listaReferencia dD
    where (_,jogada,_) = calculaJogada (i,listaAlgoritmo,existeCaminho) e
          (_,listaAlgoritmo) = chegaNaPosicao i pos e
          existeCaminho = not(null listaAlgoritmo) && length listaAlgoritmo < t
procuraDanos :: (Minhoca,NumMinhoca) -> [Danos] -> Ticks -> Estado-> DirecaoDestruicao->(NumMinhoca,Jogada)
procuraDanos (Minhoca{posicaoMinhoca=Nothing},_) _ _ _ _= (0,Dispara Bazuca Norte)
procuraDanos (Minhoca{vidaMinhoca=Morta},_) _ _ _ _= (0,Dispara Bazuca Norte)
procuraDanos (Minhoca{posicaoMinhoca=Just k},i) (h:_) ticks e Cima
        | danos1==h && tempo1<ticks = (i,Dispara Bazuca Norte)
        | danos2==h && tempo2<ticks = (i,Dispara Bazuca Nordeste)
        | danos3==h && tempo3<ticks = (i,Dispara Bazuca Noroeste)
        | otherwise = (0,Dispara Bazuca Norte)
            where disparoNorte = Disparo{posicaoDisparo=k,direcaoDisparo=Norte,tipoDisparo=Bazuca,donoDisparo=i,tempoDisparo=Nothing}
                  disparoNordeste = Disparo{posicaoDisparo=k,direcaoDisparo=Nordeste,tipoDisparo=Bazuca,donoDisparo=i,tempoDisparo=Nothing}
                  disparoNoroeste = Disparo{posicaoDisparo=k,direcaoDisparo=Noroeste,tipoDisparo=Bazuca,donoDisparo=i,tempoDisparo=Nothing}
                  (danos1,tempo1) = funcaoDevolveDanosFinais2 (Left disparoNorte) e 0
                  (danos2,tempo2) = funcaoDevolveDanosFinais2 (Left disparoNordeste) e 0
                  (danos3,tempo3) = funcaoDevolveDanosFinais2 (Left disparoNoroeste) e 0
procuraDanos (Minhoca{posicaoMinhoca=Just k},i) (h:_) ticks e Lados
        | danos1==h && tempo1<ticks = (i,Dispara Bazuca Este)
        | danos2==h && tempo2<ticks = (i,Dispara Bazuca Oeste)
        | danos3==h && tempo3<ticks = (i,Dispara Dinamite Nordeste)
        | danos4==h && tempo4<ticks = (i,Dispara Dinamite Noroeste)
        | otherwise = (0,Dispara Bazuca Este)
            where disparo1= Disparo{posicaoDisparo=k,direcaoDisparo=Este,tipoDisparo=Bazuca,donoDisparo=i,tempoDisparo=Nothing}
                  disparo2 = Disparo{posicaoDisparo=k,direcaoDisparo=Oeste,tipoDisparo=Bazuca,donoDisparo=i,tempoDisparo=Nothing}
                  disparo3 = Disparo{posicaoDisparo=k,direcaoDisparo=Nordeste,tipoDisparo=Dinamite,donoDisparo=i,tempoDisparo=Just 4}
                  disparo4 = Disparo{posicaoDisparo=k,direcaoDisparo=Noroeste,tipoDisparo=Dinamite,donoDisparo=i,tempoDisparo=Just 4}
                  (danos1,tempo1) = funcaoDevolveDanosFinais2 (Left disparo1) e 0
                  (danos2,tempo2) = funcaoDevolveDanosFinais2 (Left disparo2) e 0
                  (danos3,tempo3) = funcaoDevolveDanosFinais2 (Left disparo3) e 0
                  (danos4,tempo4) = funcaoDevolveDanosFinais2 (Left disparo4) e 0
procuraDanos _ _ _ _ Baixo = undefined

funcaoDevolveDanosFinais2 :: Either Objeto Danos -> Estado -> Int-> (Danos,Int)
funcaoDevolveDanosFinais2 (Left ob) estado n = funcaoDevolveDanosFinais2 (avancaObjeto estado 0 ob) estado (n+1)
funcaoDevolveDanosFinais2 (Right d) _ n = (d,n)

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
ondeAvanca _ _ _ = (-1,Move Norte)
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
funcaoAvancaMinhocas estado@Estado{mapaEstado=mapa} _ nMinhoca = [(n,jogada,5)]
            where (n,jogada) = ondeAvanca estado nMinhoca (procuraTerrenos mapa Terra)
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
existeTerraAcima _ [] = []
existeTerraAcima (x,_) lista = filter (\(i,_) -> x-i>0) lista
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
          jogadaAux ((x,y):(e,r):_) = (i,moveMinhoca (x,y) (e,r) estado,True)
          temMunJetpack = temMunicao (encontraIndiceLista1 i mE) Jetpack
testaColuna :: Int -> Int -> Jogada
testaColuna j coluna | j == 0 = Move Oeste
                     | j == coluna = Move Este
moveMinhoca :: Posicao -> Posicao -> Estado -> Jogada
moveMinhoca (x,y) (i,j) estado  | dif == (-1,0) = if ePosicaoEstadoLivre (x+1,y) estado then 
                                                        Dispara Jetpack Norte
                                                  else Move Norte
                                | dif == (1,0) = Move Sul
                                | dif  == (-1,-1) = if ePosicaoEstadoLivre (x+1,y) estado then 
                                                        Dispara Jetpack Noroeste
                                                  else Move Noroeste
                                | dif == (-1,1) = if ePosicaoEstadoLivre (x+1,y) estado then 
                                                        Dispara Jetpack Nordeste
                                                  else Move Nordeste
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
saiDoMapaOuAgua Minhoca{jetpackMinhoca = _ ,posicaoMinhoca = Just (xi,yi),vidaMinhoca = Viva _} indice estado@Estado{mapaEstado = mapa} pDestino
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
                        ,escavadoraMinhoca=mE,vidaMinhoca = k} movEsquerda movDireita ticksEsperados estado@Estado{mapaEstado=mapa,minhocasEstado=lMe} l@(h:t)
    | posInicial == posPretendida = l
    | otimizadora posInicial l 0 = []
    | ticksEsperados < 0 = []
    | not (ePosicaoValida posAtual dim) || not(ePosicaoEstadoLivre posPretendida estado) = []
    | encontraPosicaoMatriz1 posAtual mapa == Agua = []
    | (p2==y) && p1<x && ePosicaoEstadoLivre (x-1,y) estado
                =  if ePosicaoEstadoLivre(x+1,y) estado then 
                        if mJ>0 then
                            algoritmoPosicao posPretendida posInicial Minhoca{posicaoMinhoca = Just (x-1,y) ,jetpackMinhoca = mJ-1
                                        ,bazucaMinhoca=mB,minaMinhoca = mM,dinamiteMinhoca=mD
                                        ,escavadoraMinhoca=mE,vidaMinhoca = k} movEsquerda movDireita (ticksEsperados-1) estado (((x-1,y):h):t)
                        else []
                    else algoritmoPosicao posPretendida posInicial Minhoca{posicaoMinhoca = Just (x-1,y) ,jetpackMinhoca = mJ
                                        ,bazucaMinhoca=mB,minaMinhoca = mM,dinamiteMinhoca=mD
                                        ,escavadoraMinhoca=mE,vidaMinhoca = k} movEsquerda movDireita (ticksEsperados-1) estado (((x-1,y):h):t)                  
    | p1==x && p2==y = if ePosicaoEstadoLivre (i1+1,i2) estado || not(testaMinhoca posInicial lMe)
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
-----------------------------------------------------------------------------------------------------------------------------------------------------------------------
---------------------------------------------------------Funcoes que calculam o dano de um certo objeto----------------------------------------------------------------
-----------------------------------------------------------------------------------------------------------------------------------------------------------------------                 

todosOsDisparosPossiveis :: Objeto -> DirecaoDestruicao -> [Objeto]
todosOsDisparosPossiveis Disparo{posicaoDisparo = (x,y),direcaoDisparo = _,tipoDisparo = arma,tempoDisparo = tempo,donoDisparo = n} Cima 
    = [Disparo{posicaoDisparo = (x,y),direcaoDisparo = Noroeste,tipoDisparo = arma,tempoDisparo = tempo,donoDisparo = n}
      ,Disparo{posicaoDisparo = (x,y),direcaoDisparo = Nordeste,tipoDisparo = arma,tempoDisparo = tempo,donoDisparo = n}  
      ,Disparo{posicaoDisparo = (x,y),direcaoDisparo = Norte,tipoDisparo = arma,tempoDisparo = tempo,donoDisparo = n}]
todosOsDisparosPossiveis Disparo{posicaoDisparo = (x,y),direcaoDisparo = _,tipoDisparo = arma,tempoDisparo = tempo,donoDisparo = n} Lados 
    = case arma of
        Dinamite -> [Disparo{posicaoDisparo = (x,y),direcaoDisparo = Noroeste,tipoDisparo = arma,tempoDisparo = tempo,donoDisparo = n}
                    ,Disparo{posicaoDisparo = (x,y),direcaoDisparo = Nordeste,tipoDisparo = arma,tempoDisparo = tempo,donoDisparo = n}]
        Bazuca -> [Disparo{posicaoDisparo = (x,y),direcaoDisparo = Oeste,tipoDisparo = arma,tempoDisparo = tempo,donoDisparo = n}
                    ,Disparo{posicaoDisparo = (x,y),direcaoDisparo = Este,tipoDisparo = arma,tempoDisparo = tempo,donoDisparo = n}]
todosOsDisparosPossiveis Disparo{posicaoDisparo = (x,y),direcaoDisparo = _,tipoDisparo = arma,tempoDisparo = tempo,donoDisparo = n} Baixo 
    = [Disparo{posicaoDisparo = (x,y),direcaoDisparo = Sudoeste,tipoDisparo = arma,tempoDisparo = tempo,donoDisparo = n}
        ,Disparo{posicaoDisparo = (x,y),direcaoDisparo = Sudeste,tipoDisparo = arma,tempoDisparo = tempo,donoDisparo = n}]
        
                      

devolveTodosOsDanos :: NumMinhoca -> [Objeto] -> Estado -> ([Danos],Int)
devolveTodosOsDanos n l estado@Estado{mapaEstado=mapa,minhocasEstado=mE}= ordenaDanos(map (\h -> funcaoDevolveDanosFinais (Left h) estado) l) terrenosTerra
    where terrenosTerra = fAux (procuraTerrenos mapa Terra) (encontraIndiceLista n mE)
          fAux :: [Posicao] -> Maybe Minhoca -> [Posicao]
          fAux _ Nothing = []
          fAux _ (Just Minhoca{posicaoMinhoca=Nothing}) = []
          fAux _ (Just Minhoca{vidaMinhoca=Morta}) = []
          fAux lpos (Just Minhoca{posicaoMinhoca=Just (x,_)}) = filter(\(i,_) -> x-i>0) lpos
ordenaDanos :: [Danos] -> [Posicao] -> ([Danos],Int)
ordenaDanos [] _  = ([],0)
ordenaDanos lD lP = (newSort listaNova , maxDanos)
        where maxDanos = calculaMaxDanos listaNova 0 
              listaNova = zip lD (map (\h -> danosParaInt h lP) lD)
danosParaInt :: Danos -> [Posicao] -> Int
danosParaInt [] _ = 0
danosParaInt ((pos,_):t) lista 
    | elem pos lista = 1 + danosParaInt t lista
    | otherwise = danosParaInt t lista
calculaMaxDanos :: [(Danos,Int)] -> Int -> Int
calculaMaxDanos [] n = n
calculaMaxDanos ((_,nDanos):t) n = calculaMaxDanos t (max nDanos n)
newSort :: [(Danos,Int)] -> [Danos]
newSort [] = []
newSort ((d,n):t) = newSort[x | x@(_,i)<- t , i>=n] ++ [d] ++ newSort[x | x@(_,i) <- t , i<n]

funcaoDevolveDanosFinais :: Either Objeto Danos -> Estado -> Danos
funcaoDevolveDanosFinais (Left ob) estado = funcaoDevolveDanosFinais (avancaObjeto estado 0 ob) estado
funcaoDevolveDanosFinais(Right d) _ = d

calculaDanosPossiveisObjeto :: [Posicao] -> NumMinhoca -> Estado -> TipoArma -> DirecaoDestruicao -> (([([Danos],Posicao)],Int), NumMinhoca)
calculaDanosPossiveisObjeto [] n _ _ _= (([],0),n)
calculaDanosPossiveisObjeto l n e ob direcao = case ob of
                                    Bazuca -> (ordenar(map (\pos -> (devolveTodosOsDanos n (todosOsDisparosPossiveis Disparo{posicaoDisparo = pos ,direcaoDisparo = Norte
                                            ,tipoDisparo = Bazuca,tempoDisparo = Nothing,donoDisparo = n} direcao) e,pos)) l) , n)
                                    Dinamite -> (ordenar(map (\pos -> (devolveTodosOsDanos n (todosOsDisparosPossiveis Disparo{posicaoDisparo = pos ,direcaoDisparo = Norte
                                            ,tipoDisparo = Dinamite,tempoDisparo = Just 4,donoDisparo = n} direcao) e,pos)) l) , n)
                                    _ -> (([],0),n)
ordenar :: [(([Danos],Int),Posicao)] -> ([([Danos],Posicao)],Int)
ordenar [] = ([],0)
ordenar lista = (novoSort lista,maxDmg lista 0)
maxDmg :: [(([Danos],Int),Posicao)] -> Int -> Int
maxDmg [] i = i
maxDmg (((_,n),_):t) i = maxDmg t (max n i)
novoSort :: [(([Danos],Int),Posicao)]-> [([Danos],Posicao)]
novoSort [] = []
novoSort (((lD,n),pos):t) = novoSort[x | x@((_,i),_) <- t , i>=n] ++ [(lD,pos)] ++ novoSort[x | x@((_,i),_) <- t , i<n]


todosObjetos :: DirecaoDestruicao -> Estado -> NumMinhoca -> [Posicao] -> [(([([Danos],Posicao)],Int),NumMinhoca)]
todosObjetos d estado@(Estado{minhocasEstado=(h:t),mapaEstado=m,objetosEstado=ob}) n posLivres
    = case d of 
        Cima -> if temDisparoBazuca then 
                    calculaDanosPossiveisObjeto posicoesLivresFinal n estado Bazuca d
                        : todosObjetos d novoEstado (n+1) posLivres
                else todosObjetos d novoEstado (n+1) posLivres
        _ -> if temDisparoDinamite || temDisparoBazuca then
                    if temDisparoDinamite && temDisparoBazuca then
                            calculaDanosPossiveisObjeto posicoesLivresFinal n estado Dinamite d
                            :calculaDanosPossiveisObjeto posicoesLivresFinal n estado Bazuca d
                                : todosObjetos d novoEstado (n+1) posLivres
                    else if temDisparoDinamite then 
                            calculaDanosPossiveisObjeto posicoesLivresFinal n estado Dinamite d
                                : todosObjetos d novoEstado (n+1) posLivres
                         else calculaDanosPossiveisObjeto posicoesLivresFinal n estado Bazuca d
                                : todosObjetos d novoEstado (n+1) posLivres
                 else todosObjetos d novoEstado (n+1) posLivres
    where novoEstado = Estado{mapaEstado=m ,objetosEstado=ob,minhocasEstado=t}
          temDisparoBazuca = temMunicao h Bazuca 
          temDisparoDinamite = temMunicao h Dinamite
          (_,u) = dimensaoMatriz m
          maxDist = 4.8*log(fromIntegral(div u 2))
          posicoesLivresFinal = posLivresMinhoca h posLivres maxDist
todosObjetos _ _ _ _= [] 
posLivresMinhoca :: Minhoca -> [Posicao] -> Float -> [Posicao]
posLivresMinhoca Minhoca{posicaoMinhoca=Just (x,y),vidaMinhoca= Viva _} lista ticks
    = filter (\(p1,p2) -> not(fromIntegral(abs(x-p1))>=ticks || fromIntegral(abs(y-p2))>=ticks)) lista
posLivresMinhoca _ _ _ = []

-------------------------------------------------------------------------------------------------------------------------------------------------------------------
-------------------------------------------Funcoes que dado todos os danos possiveis calcula os que causam mais estragos e ordena a lista--------------------------
-------------------------------------------------------------------------------------------------------------------------------------------------------------------
calculaEstragos :: Estado -> DirecaoDestruicao -> [([([Danos],Posicao)],NumMinhoca)]
calculaEstragos estado@Estado{mapaEstado =mapa} dD
        = filtraFinal2 $ map filtraFinal1 $ ordenaListaFinal $ alteraLista $ todosObjetos dD estado 0 $ procuraTerrenos mapa Ar

alteraLista :: [(([([Danos],Posicao)],Int),NumMinhoca)] -> [([([Danos],Posicao)],NumMinhoca,Int)]
alteraLista [] = []
alteraLista (((l,i),n):t) = (l,n,i):alteraLista t
ordenaListaFinal :: [([([Danos],Posicao)],NumMinhoca,Int)] -> [([([Danos],Posicao)],NumMinhoca)]
ordenaListaFinal [] = []
ordenaListaFinal ((lDanosP,n,k):xs) = ordenaListaFinal [x1 | x1@(_,_,i)<-xs , i>=k] ++ [(lDanosP,n)] ++ ordenaListaFinal [x1 | x1@(_,_,i)<-xs,i<k]

filtraFinal1 :: ([([Danos],Posicao)],NumMinhoca) -> ([([Danos],Posicao)],NumMinhoca)
filtraFinal1 ([],n) = ([],n)
filtraFinal1 (([],_):t1,n) = filtraFinal1 (t1,n)
filtraFinal1 ((l,p):t1,n) = ((l,p):m,ms)
        where (m,ms) = filtraFinal1 (t1,n)
filtraFinal2 :: [([([Danos],Posicao)],NumMinhoca)] -> [([([Danos],Posicao)],NumMinhoca)]
filtraFinal2 [] = []
filtraFinal2 (([],_):t) = filtraFinal2 t 
filtraFinal2 ((l,n):t) = (l,n):filtraFinal2 t