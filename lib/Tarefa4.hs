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
import Tarefa0_2025(estaNoAr,ePosicaoEstadoLivre,removeDaLista)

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
            destruirTerrenos lista estado t
    | otherwise = funcaoAvancaMinhocas mE estado t 0
                        where minhocasDisparam = temMunicaoMinhocas mE
                              lista = encontraMinhocaPosicaoMaisAcima (zip mE [0..(length mE -1)])
------------------------------------------------------------------------------------------------------------------------------------------------------------------------
destruirTerrenos :: [(Minhoca,NumMinhoca)] -> Estado -> Ticks -> (NumMinhoca,Jogada)
destruirTerrenos [] e@Estado{minhocasEstado=l} t = funcaoAvancaMinhocas l e t 0
destruirTerrenos ((Minhoca{posicaoMinhoca=Nothing},_):t) estado ticks = destruirTerrenos t estado ticks
destruirTerrenos ((Minhoca{vidaMinhoca= Morta},_):t) estado ticks = destruirTerrenos t estado ticks
destruirTerrenos l@((Minhoca{posicaoMinhoca=Just posicao,dinamiteMinhoca=mD,bazucaMinhoca=mB,vidaMinhoca= Viva _},numMinhoca):t) 
    estado@(Estado{mapaEstado=mapa}) ticks
        | null terraAcima = if mD>0 || mB>0 then
                                if consegueDestruirSemCair then 
                                    comparaListaDeDanos l estado ticks novaLista Lados
                                else if null novaLista then -- nao e um "rebundant if , pois depende da lista"
                                        if null listaDanosBaixo then 
                                            destruirTerrenos t estado ticks
                                        else comparaListaDeDanos l estado ticks listaDanosBaixo Baixo
                                     else comparaListaDeDanos l estado ticks listaDanosLados Lados
                            else destruirTerrenos t estado ticks
        | otherwise = comparaListaDeDanos l estado ticks listaDanosCima Cima
                    where terraAcima = existeTerraAcima posicao (procuraTerrenos mapa Terra)
                          (consegueDestruirSemCair,novaLista) = calculaDestruicaoSemCair listaDanosLados
                          listaDanosLados = calculaEstragos estado numMinhoca Lados
                          listaDanosBaixo = calculaEstragos estado numMinhoca Baixo
                          listaDanosCima = calculaEstragos estado numMinhoca Cima


calculaDestruicaoSemCair :: [([([(Danos,Jogada)],Posicao)],NumMinhoca)] -> (Bool,[([([(Danos,Jogada)],Posicao)],NumMinhoca)])
calculaDestruicaoSemCair l1 = (not(null l2),l2)
            where l2 = map naoCaiMinhoca l1
naoCaiMinhoca :: ([([(Danos,Jogada)],Posicao)],NumMinhoca) -> ([([(Danos,Jogada)],Posicao)],NumMinhoca)
naoCaiMinhoca (([],_):t,n) = naoCaiMinhoca (t,n)
naoCaiMinhoca (lista,n)= filtraLista (lista2,n)
        where lista2 = map naoCaiMinhoca2 lista
naoCaiMinhoca2 :: ([(Danos,Jogada)],Posicao) -> ([(Danos,Jogada)],Posicao)
naoCaiMinhoca2 ([],p) = ([],p)
naoCaiMinhoca2 (h:t,p) | elem (movePosicao Sul p) (converteDanos h) = naoCaiMinhoca2 (t,p)
                       | otherwise = (h:m,ms)
        where (m,ms) = naoCaiMinhoca2 (t,p)
converteDanos :: (Danos,Jogada) -> [Posicao]
converteDanos ([],_) = []
converteDanos ((p,_):t,n) = p:converteDanos (t,n)
filtraLista :: ([([(Danos,Jogada)],Posicao)],NumMinhoca) -> ([([(Danos,Jogada)],Posicao)],NumMinhoca)
filtraLista ([],n) = ([],n)
filtraLista (([],_):t,n) = filtraLista (t,n)
filtraLista ((lista,pos):t,n) = ((lista,pos):m ,ms)
    where (m,ms) = filtraLista (t,n)



comparaListaDeDanos :: [(Minhoca,NumMinhoca)] -> Estado -> Ticks -> [([([(Danos,Jogada)],Posicao)],NumMinhoca)] -> DirecaoDestruicao -> (NumMinhoca,Jogada)
comparaListaDeDanos (_:xs) e t [] _= destruirTerrenos xs e t
comparaListaDeDanos l@((_,indice):xs) e t (([],numMinhoca):t1) dD
        | indice == numMinhoca = destruirTerrenos xs e t
        | otherwise = comparaListaDeDanos l e t t1 dD
comparaListaDeDanos l@((m,i):_) e t ((((_,jogada):_,pos):t1,n):t2) dD
        | i == n = if calculaPosicaoMinhoca m == pos then
                        (i,jogada)
                   else if existeCaminho  then
                            (i,jogadaMove)
                        else comparaListaDeDanos l e t ((t1,n):t2) dD
        | otherwise = comparaListaDeDanos l e t t2 dD
    where (_,jogadaMove,_) = calculaJogada (i,listaAlgoritmo,existeCaminho) e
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
procuraDanos (Minhoca{posicaoMinhoca=Just k},i) (h:_) ticks e dD
        | danos1==h && tempo1<ticks = (i,Dispara Bazuca dir1)
        | danos2==h && tempo2<ticks = (i,Dispara Bazuca dir2)
        | danos3==h && tempo3<ticks = (i,Dispara Dinamite Nordeste)
        | danos4==h && tempo4<ticks = (i,Dispara Dinamite Noroeste)
        | otherwise = (0,Dispara Bazuca Este)
            where disparo1= Disparo{posicaoDisparo=k,direcaoDisparo=dir1,tipoDisparo=Bazuca,donoDisparo=i,tempoDisparo=Nothing}
                  disparo2 = Disparo{posicaoDisparo=k,direcaoDisparo=dir2,tipoDisparo=Bazuca,donoDisparo=i,tempoDisparo=Nothing}
                  disparo3 = Disparo{posicaoDisparo=k,direcaoDisparo=Nordeste,tipoDisparo=Dinamite,donoDisparo=i,tempoDisparo=Just 4}
                  disparo4 = Disparo{posicaoDisparo=k,direcaoDisparo=Noroeste,tipoDisparo=Dinamite,donoDisparo=i,tempoDisparo=Just 4}
                  (danos1,tempo1) = funcaoDevolveDanosFinais2 (Left disparo1) e 0
                  (danos2,tempo2) = funcaoDevolveDanosFinais2 (Left disparo2) e 0
                  (danos3,tempo3) = funcaoDevolveDanosFinais2 (Left disparo3) e 0
                  (danos4,tempo4) = funcaoDevolveDanosFinais2 (Left disparo4) e 0
                  dir1 = case dD of
                            Lados -> Este
                            _ -> Sudeste
                  dir2 = case dD of
                            Lados -> Oeste
                            _ -> Sudoeste


funcaoDevolveDanosFinais2 :: Either Objeto Danos -> Estado -> Int-> (Danos,Int)
funcaoDevolveDanosFinais2 (Left ob) estado n = funcaoDevolveDanosFinais2 (avancaObjeto estado 0 ob) estado (n+1)
funcaoDevolveDanosFinais2 (Right d) _ n = (d,n)

ondeAvanca :: Estado -> NumMinhoca -> [Posicao] -> (NumMinhoca,Jogada)
ondeAvanca Estado{minhocasEstado=Minhoca{posicaoMinhoca=Just pos@(_,j),escavadoraMinhoca=mun,vidaMinhoca=Viva _}:t,mapaEstado=mapa} numM lista
    | mun>0 = calculaJogadaEscavadora lDirecao lista 
    | j<0 = ondeAvanca novoEstado (numM+1) lista
    | otherwise = ondeAvanca novoEstado (numM+1) lista
            where lDirecao = [Sul,Norte,Este,Oeste,Nordeste,Noroeste,Sudeste,Sudoeste]
                  novoEstado = Estado{minhocasEstado=t,mapaEstado=mapa,objetosEstado=[]}
                  calculaJogadaEscavadora :: [Direcao] -> [Posicao] -> (NumMinhoca,Jogada)
                  calculaJogadaEscavadora [] _ = ondeAvanca novoEstado (numM+1) lista
                  calculaJogadaEscavadora (h:t1) l | elem (movePosicao h pos) l = (numM,Dispara Escavadora h)
                                                   | otherwise = calculaJogadaEscavadora t1 l
ondeAvanca Estado{minhocasEstado=Minhoca{posicaoMinhoca=Nothing}:t,mapaEstado=mapa} numM lista 
    = ondeAvanca novoEstado (numM+1) lista
        where novoEstado = Estado{minhocasEstado=t,mapaEstado=mapa,objetosEstado=[]}
ondeAvanca Estado{minhocasEstado=Minhoca{vidaMinhoca=Morta}:t,mapaEstado=mapa} numM lista 
    = ondeAvanca novoEstado (numM+1) lista
        where novoEstado = Estado{minhocasEstado=t,mapaEstado=mapa,objetosEstado=[]}
ondeAvanca _ _ _ = (0,Move Norte)
--------------------------------------------------------------------------------------------------------------------------------------------------------------------
--------------------------------------------------------------Pondera Qual a melhor minhoca para Avancar------------------------------------------------------------
--------------------------------------------------------------------------------------------------------------------------------------------------------------------

funcaoAvancaMinhocas :: [Minhoca] -> Estado -> Ticks -> NumMinhoca -> (NumMinhoca,Jogada)
funcaoAvancaMinhocas [] estado@Estado{mapaEstado=mapa} _ _ = (0,Move Norte) --ondeAvanca estado 0 (procuraTerrenos mapa Terra)
funcaoAvancaMinhocas (Minhoca{vidaMinhoca=Morta}:t) estado ticks n = funcaoAvancaMinhocas t estado ticks (n+1)
funcaoAvancaMinhocas (Minhoca{posicaoMinhoca=Nothing}:t) estado ticks n = funcaoAvancaMinhocas t estado ticks (n+1)
funcaoAvancaMinhocas (h@Minhoca{vidaMinhoca=Viva _ ,posicaoMinhoca=Just pos@(x,y)}:t) estado@Estado{mapaEstado = mapa} ticks nMinhoca
    | temMunicao h Dinamite || (temMunicao h Bazuca && ePosicaoEstadoLivre (x-1,y) estado)
                =   if temMunicao h Bazuca then 
                        (nMinhoca,Dispara Bazuca Sul)
                    else (nMinhoca,Dispara Dinamite Sul)
    | otherwise = if estaNaBorda pos dim then
                        (n,jogadaMapa)
                  else  if (saiForaDoMapa && lFM <ticks && lFM>0) || (chegaNaAgua&& lCA <ticks && lCA>0) then 
                            (num,jogada)
                        else funcaoAvancaMinhocas t estado ticks (nMinhoca+1)
                    where (_,lForaDoMapa,saiForaDoMapa) = saiDoMapaOuAgua h nMinhoca estado ForaDoMapa
                          (_,lChegaNaAgua,chegaNaAgua) = saiDoMapaOuAgua h nMinhoca estado ParaAgua
                          lFM = length lForaDoMapa
                          lCA = length lChegaNaAgua
                          (listaMaisRapida,bool)= calculaListaMaisRapida (lForaDoMapa,saiForaDoMapa,lFM) (lChegaNaAgua,chegaNaAgua,lCA)
                          (num,jogada,_) = calculaJogada (nMinhoca,listaMaisRapida,bool) estado
                          (n,jogadaMapa,_) = calculaJogada (nMinhoca,[pos],True) estado
                          dim = dimensaoMatriz mapa

calculaListaMaisRapida :: ([Posicao],Bool,Int) -> ([Posicao],Bool,Int) -> ([Posicao],Bool)
calculaListaMaisRapida (l1,foraDoMapa,tamanho1) (l2,caiNaAgua,tamanho2)
    | tamanho1 == 0 || tamanho2 == 0 =
            if tamanho1 == 0 then 
                (l2,caiNaAgua)
            else (l1,foraDoMapa)
    | tamanho1<tamanho2 = (l1,True)
    | otherwise = (l2,True)
estaNaBorda :: Posicao -> Dimensao -> Bool
estaNaBorda (x,y) (_,j) = x==0 || y==0 || y==j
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
encontraSeEmCima Minhoca{posicaoMinhoca=Just (i,_)} (x,_) = i<x
existeTerraAcima :: Posicao -> [Posicao] -> [Posicao]
existeTerraAcima _ [] = []
existeTerraAcima (x,_) lista = filter (\(i,_) -> x>i) lista
-----------------------------------------------------------------------------------------------------------------------------------------------------------------------
------------------------------------------------Calcula a Jogada da Minhoca tendo em conta a movimentacao da mesma-----------------------------------------------------
-----------------------------------------------------------------------------------------------------------------------------------------------------------------------
calculaJogada :: (NumMinhoca,[Posicao],Bool) -> Estado -> (NumMinhoca,Jogada,Bool)
calculaJogada (i,_,False) _= (i,Move Norte,False)
calculaJogada(i,l,True) estado@Estado{mapaEstado=mapa,minhocasEstado=mE,objetosEstado=ob}= jogadaAux (reverse l)
    where (_,coluna) = dimensaoMatriz mapa
          jogadaAux :: [Posicao]  -> (NumMinhoca,Jogada,Bool)
          jogadaAux [(x,y)] | x == 0 = if ePosicaoEstadoLivre (x+1,y) estado' && temMunJetpack then
                                            (i,Dispara Jetpack Norte,True)
                                       else(i,Move Norte,True)
                            | not (ePosicaoEstadoLivre (x+1,y) estado') = (i,testaColuna y coluna,True)
                            | otherwise = (a,b,True)
                                where (a,b) = ondeAvanca estado i (procuraTerrenos mapa Terra)
                                      estado' = Estado{mapaEstado=mapa,minhocasEstado=removeDaLista mE i,objetosEstado=ob}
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
{- Funcao Principal de verificar se a minhoca sai do mapa -}
saiDoMapaOuAgua::  Minhoca -> NumMinhoca -> Estado -> PosicaoDestino -> (NumMinhoca,[Posicao],Bool)
saiDoMapaOuAgua Minhoca{posicaoMinhoca = Nothing} n _ _= (n,[],False)
saiDoMapaOuAgua Minhoca{vidaMinhoca = Morta} n _ _= (n,[],False)
saiDoMapaOuAgua Minhoca{posicaoMinhoca = Just (xi,yi),vidaMinhoca = Viva _} indice 
    estado@Estado{mapaEstado = mapa,minhocasEstado=lMe,objetosEstado=ob} pDestino
    | not (ePosicaoValida (xi,yi) (dimensaoMatriz mapa) ) = (indice,[],True)
    | otherwise = case pDestino of
                    ForaDoMapa -> (indice,saiMaisRapidamente,boolMapa)
                    _ -> (indice,chegaNaAgua,boolAgua)
        where boolMapa = not (null saiMaisRapidamente)
              boolAgua = not (null chegaNaAgua)
              dim@(_,u) = dimensaoMatriz mapa
              lExtremos = extremosMatrizFiltra (posicoesExtremos dim)
              lExtremosFiltrada = sortMaisProxima(filter (\h -> ePosicaoEstadoLivre h estado') lExtremos) (xi,yi)
              lAgua = procuraTerrenos mapa Agua
              lAguaFiltrada = sortMaisProxima(filter (\h -> ePosicaoEstadoLivre h estado') lAgua) (xi,yi)
              chegaNaAgua = funcaoChegaNaPosicao indice estimativaTicks estado lAguaFiltrada
              estimativaTicks = 9.6*log(fromIntegral(div u 2))
              saiMaisRapidamente = funcaoChegaNaPosicao indice estimativaTicks estado lExtremosFiltrada
              estado' = Estado{mapaEstado = mapa,minhocasEstado=removeDaLista lMe indice,objetosEstado=ob}

{-Função que ordena a lista de procura de posições para ser em ordem crescente , tendo em conta a distância dessa mesma posição
à posição da minhoca-}
sortMaisProxima :: [Posicao] -> Posicao -> [Posicao]
sortMaisProxima [] _ = []
sortMaisProxima ((p1,p2):t) (x,y) = sortMaisProxima [k | k@(k1,k2) <- t , (k1-x)*(k1-x) + (k2-y)*(k2-y) < d] (x,y) ++ [(p1,p2)]
                                    ++ sortMaisProxima [k | k@(k1,k2) <- t , (k1-x)*(k1-x) + (k2-y)*(k2-y) >= d] (x,y)
            where d = (p1-x)*(p1-x) + (p2-y)*(p2-y)
funcaoChegaNaPosicao :: NumMinhoca -> Float -> Estado -> [Posicao] -> [Posicao]
funcaoChegaNaPosicao  _ _ _ [] = []
funcaoChegaNaPosicao nMinhoca estimativa estado (h:t) 
    | not (null listaAlgoritmo) = listaAlgoritmo
    | otherwise = funcaoChegaNaPosicao nMinhoca estimativa estado t
        where (_,listaAlgoritmo) = chegaNaPosicao nMinhoca h estado
-----------------------------------------------------------------------------------------------------------------------------------------------------------------------
-------------------------------------------Verifica se uma Minhoca chega numa Posicao e retorna o Caminho mais proximo para tal----------------------------------------
-----------------------------------------------------------------------------------------------------------------------------------------------------------------------
chegaNaPosicao :: NumMinhoca -> Posicao -> Estado -> (NumMinhoca,[Posicao])
chegaNaPosicao numM posDesejada Estado{minhocasEstado = lMe ,mapaEstado = m,objetosEstado=ob}
    | x<0 || y <0 = (-1,[])
    | otherwise = (numM,filtraCaminho listaPosicoes)
        where minhocaSelecionada@Minhoca{posicaoMinhoca= Just (x,y)} = auxEncontraMinhoca (encontraIndiceLista numM lMe)
              estado' =Estado{mapaEstado=m,minhocasEstado=removeDaLista lMe numM,objetosEstado=ob}
              listaPosicoes = algoritmoPosicao posDesejada (x,y) minhocaSelecionada True True ticksEsperados estado' [[(x,y)]]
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
    | p1==x && p2==y = if ePosicaoEstadoLivre (i1+1,i2) estado -- || not(testaMinhoca posInicial lMe)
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
                                                            ,escavadoraMinhoca=mE,minaMinhoca=mM} False boolMoveDireita estimativaOriginal estado [[posI]]
                                                            ++ 
                             algoritmoPosicao posP posI Minhoca{posicaoMinhoca= Just (x,y),jetpackMinhoca = municao,vidaMinhoca =k
                                                                ,bazucaMinhoca=mB,dinamiteMinhoca=mD
                                                                ,escavadoraMinhoca=mE,minaMinhoca=mM} False boolMoveDireita estimativa estado (h:t)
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
                          estimativaOriginal = 9.6*log(fromIntegral (div d2 2))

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
                        then algoritmoPosicao posP posI Minhoca{posicaoMinhoca= Just (x,y),jetpackMinhoca = municao,vidaMinhoca =k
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
                          dim = dimensaoMatriz mapa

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
                    if (validoCima && validoNoroeste) || (validoCima && validoEsquerda) || (validoEsquerda && validoNoroeste) then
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
                if (validoCima && validoNordeste) || (validoCima && validoDireita) || (validoDireita && validoNordeste) then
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
todosOsDisparosPossiveis Disparo{posicaoDisparo = (x,y),direcaoDisparo = _,tipoDisparo = _,tempoDisparo = _,donoDisparo = n} Cima 
    = [Disparo{posicaoDisparo = (x,y),direcaoDisparo = Noroeste,tipoDisparo = Bazuca,tempoDisparo = Nothing,donoDisparo = n}
      ,Disparo{posicaoDisparo = (x,y),direcaoDisparo = Nordeste,tipoDisparo = Bazuca,tempoDisparo = Nothing,donoDisparo = n}  
      ,Disparo{posicaoDisparo = (x,y),direcaoDisparo = Norte,tipoDisparo = Bazuca,tempoDisparo = Nothing,donoDisparo = n}]
todosOsDisparosPossiveis Disparo{posicaoDisparo = (x,y),direcaoDisparo = _,tipoDisparo = arma,tempoDisparo = tempo,donoDisparo = n} Lados 
    = case arma of
        Dinamite -> [Disparo{posicaoDisparo = (x,y),direcaoDisparo = Noroeste,tipoDisparo = arma,tempoDisparo = tempo,donoDisparo = n}
                    ,Disparo{posicaoDisparo = (x,y),direcaoDisparo = Nordeste,tipoDisparo = arma,tempoDisparo = tempo,donoDisparo = n}]
        Bazuca -> [Disparo{posicaoDisparo = (x,y),direcaoDisparo = Oeste,tipoDisparo = arma,tempoDisparo = tempo,donoDisparo = n}
                    ,Disparo{posicaoDisparo = (x,y),direcaoDisparo = Este,tipoDisparo = arma,tempoDisparo = tempo,donoDisparo = n}]
todosOsDisparosPossiveis Disparo{posicaoDisparo = (x,y),direcaoDisparo = _,tipoDisparo = arma,tempoDisparo = tempo,donoDisparo = n} Baixo 
    = [Disparo{posicaoDisparo = (x,y),direcaoDisparo = Sudoeste,tipoDisparo = arma,tempoDisparo = tempo,donoDisparo = n}
        ,Disparo{posicaoDisparo = (x,y),direcaoDisparo = Sudeste,tipoDisparo = arma,tempoDisparo = tempo,donoDisparo = n}]

associaJogada :: DirecaoDestruicao -> Int -> [Danos] -> [(Danos,Jogada)]
associaJogada _ _ [] = []
associaJogada Cima n ([]:t) = associaJogada Cima (n+1) t 
associaJogada Cima n (h:t) = (h,Dispara Bazuca dirCima):associaJogada Cima (n+1) t 
    where  dirCima = case n of 
                    0 -> Noroeste
                    1 -> Nordeste
                    _ -> Norte
associaJogada Lados n ([]:t) = associaJogada Lados (n+1) t 
associaJogada Lados n (h:t)  = (h,Dispara arma dir):associaJogada Lados (n+1) t 
    where (arma,dir) = case n of
                        0 -> (Dinamite,Noroeste)
                        1 -> (Dinamite,Nordeste)
                        2 -> (Bazuca,Oeste)
                        _ -> (Bazuca,Este)


devolveTodosOsDanos :: NumMinhoca -> [Objeto] -> Estado -> DirecaoDestruicao -> ([(Danos,Jogada)],Int)
devolveTodosOsDanos n l estado@Estado{mapaEstado=mapa,minhocasEstado=mE} dD = ordenaDanos (associaJogada dD 0 (map (\h -> funcaoDevolveDanosFinais (Left h) estado) l)) terrenosTerra
    where terrenosTerra = fAux (procuraTerrenos mapa Terra) (encontraIndiceLista n mE)
          fAux :: [Posicao] -> Maybe Minhoca -> [Posicao]
          fAux _ Nothing = []
          fAux _ (Just Minhoca{posicaoMinhoca=Nothing}) = []
          fAux _ (Just Minhoca{vidaMinhoca=Morta})  = []
          fAux lpos (Just Minhoca{posicaoMinhoca=Just (x,_)})  = case dD of
                                                                Cima -> filter(\(i,_) -> x>i) lpos
                                                                _ -> lpos
ordenaDanos :: [(Danos,Jogada)] -> [Posicao] -> ([(Danos,Jogada)],Int)
ordenaDanos lD lP = (newSort listaNova , maxDanos)
        where maxDanos = calculaMaxDanos listaNova 0 
              listaNova = zip lD (map (\h -> danosParaInt h lP) lD)
danosParaInt :: (Danos,Jogada) -> [Posicao] -> Int
danosParaInt ([],_) _ = 0
danosParaInt (((pos,_):t),k) lista 
    | elem pos lista = 1 + danosParaInt (t,k) lista
    | otherwise = danosParaInt (t,k) lista
calculaMaxDanos :: [((Danos,Jogada),Int)] -> Int -> Int
calculaMaxDanos [] n = n
calculaMaxDanos ((_,nDanos):t) n = calculaMaxDanos t (max nDanos n)
newSort :: [((Danos,Jogada),Int)] -> [(Danos,Jogada)]
newSort [] = []
newSort ((d,n):t) = newSort[x | x@(_,i)<- t , i>n] ++ [d] ++ newSort[x | x@(_,i) <- t , i<=n]

funcaoDevolveDanosFinais :: Either Objeto Danos -> Estado -> Danos
funcaoDevolveDanosFinais (Left ob) estado = funcaoDevolveDanosFinais (avancaObjeto estado 0 ob) estado
funcaoDevolveDanosFinais(Right d) _ = d

calculaDanosPossiveisObjeto :: [Posicao] -> NumMinhoca -> Estado -> TipoArma -> DirecaoDestruicao -> (([([(Danos,Jogada)],Posicao)],Int), NumMinhoca)
calculaDanosPossiveisObjeto [] n _ _ _= (([],0),n)
calculaDanosPossiveisObjeto l n e ob dD = case ob of
                                    Bazuca -> (ordenar(map (\pos -> (devolveTodosOsDanos n (todosOsDisparosPossiveis Disparo{posicaoDisparo = pos ,direcaoDisparo = Norte
                                            ,tipoDisparo = Bazuca,tempoDisparo = Nothing,donoDisparo = n} dD) e dD,pos)) l) , n)
                                    Dinamite -> (ordenar(map (\pos -> (devolveTodosOsDanos n (todosOsDisparosPossiveis Disparo{posicaoDisparo = pos ,direcaoDisparo = Norte
                                            ,tipoDisparo = Dinamite,tempoDisparo = Just 4,donoDisparo = n} dD) e dD,pos)) l) , n)
                                    _ -> (([],0),n)
ordenar :: [(([(Danos,Jogada)],Int),Posicao)] -> ([([(Danos,Jogada)],Posicao)],Int)
ordenar [] = ([],0)
ordenar lista = (novoSort lista,maxDmg lista 0)
maxDmg :: [(([(Danos,Jogada)],Int),Posicao)] -> Int -> Int
maxDmg [] i = i
maxDmg (((_,n),_):t) i = maxDmg t (max n i)
novoSort :: [(([(Danos,Jogada)],Int),Posicao)]-> [([(Danos,Jogada)],Posicao)]
novoSort [] = []
novoSort (((lD,n),pos):t) = novoSort[x | x@((_,i),_) <- t , i>n] ++ [(lD,pos)] ++ novoSort[x | x@((_,i),_) <- t , i<=n]


todosObjetos :: DirecaoDestruicao -> Estado -> NumMinhoca -> [Posicao] -> [(([([(Danos,Jogada)],Posicao)],Int),NumMinhoca)]
todosObjetos dD estado@(Estado{minhocasEstado=lMe,mapaEstado=m,objetosEstado=_}) n posLivres
    = case dD of 
        Cima -> if temDisparoBazuca then 
                    [calculaDanosPossiveisObjeto posicoesLivresFinal n estado Bazuca dD]
                else []
        _ -> if temDisparoDinamite || temDisparoBazuca then
                    if temDisparoDinamite && temDisparoBazuca then
                        (calculaDanosPossiveisObjeto posicoesLivresFinal n estado Dinamite dD)
                            :[calculaDanosPossiveisObjeto posicoesLivresFinal n estado Bazuca dD]
                    else if temDisparoDinamite then 
                             [calculaDanosPossiveisObjeto posicoesLivresFinal n estado Dinamite dD]
                         else [calculaDanosPossiveisObjeto posicoesLivresFinal n estado Bazuca dD]
             else []
    where temDisparoBazuca = temMunicao minhoca Bazuca 
          temDisparoDinamite = temMunicao minhoca Dinamite
          (_,u) = dimensaoMatriz m
          maxDist = 5*log(fromIntegral(div u 2))
          novoPosLivres = filter(\c -> ePosicaoEstadoLivre c estado) posLivres
          posicoesLivresFinal = posLivresMinhoca minhoca novoPosLivres maxDist dD
          minhoca = encontraIndiceLista1 n lMe
posLivresMinhoca :: Minhoca -> [Posicao] -> Float -> DirecaoDestruicao -> [Posicao]
posLivresMinhoca Minhoca{posicaoMinhoca=Just (x,y),vidaMinhoca= Viva _} lista maxDist dD
    = case dD of
        Cima -> filter (\(p1,p2) -> fromIntegral(x-p1)<maxDist && fromIntegral(abs(y-p2))<maxDist && x>=p1) lista
        _ -> filter (\(p1,p2) -> fromIntegral(abs(x-p1))<maxDist && fromIntegral(abs(y-p2))<maxDist) lista
posLivresMinhoca _ _ _ _= []

-------------------------------------------------------------------------------------------------------------------------------------------------------------------
-------------------------------------------Funcoes que dado todos os danos possiveis calcula os que causam mais estragos e ordena a lista--------------------------
-------------------------------------------------------------------------------------------------------------------------------------------------------------------
calculaEstragos :: Estado -> NumMinhoca-> DirecaoDestruicao -> [([([(Danos,Jogada)],Posicao)],NumMinhoca)]
calculaEstragos estado@Estado{mapaEstado =mapa} n dD
        = ordenaListaFinal $ alteraLista $ todosObjetos dD estado n $ procuraTerrenos mapa Ar

alteraLista :: [(([([(Danos,Jogada)],Posicao)],Int),NumMinhoca)] -> [([([(Danos,Jogada)],Posicao)],NumMinhoca,Int)]
alteraLista [] = []
alteraLista (((l,i),n):t) = (l,n,i):alteraLista t
ordenaListaFinal :: [([([(Danos,Jogada)],Posicao)],NumMinhoca,Int)] -> [([([(Danos,Jogada)],Posicao)],NumMinhoca)]
ordenaListaFinal [] = []
ordenaListaFinal ((lDanosP,n,k):xs) = ordenaListaFinal [x1 | x1@(_,_,i)<-xs , i>=k] ++ [(lDanosP,n)] ++ ordenaListaFinal [x1 | x1@(_,_,i)<-xs,i<k]



mapaEnorme :: Estado
mapaEnorme = Estado
    { mapaEstado =
        [[Ar,Terra,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Terra,Terra,Ar,Ar,Ar,Ar,Terra,Ar,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Ar,Ar,Ar,Terra,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Terra,Terra,Ar,Ar,Ar,Ar,Terra,Ar,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Ar,Ar]
        ,[Terra,Ar,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Ar,Ar,Terra,Terra,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Terra,Terra,Ar,Terra,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Terra,Terra,Ar,Ar,Ar,Ar,Terra,Ar,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Ar,Ar]
        ,[Terra,Terra,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Terra,Terra,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Terra,Terra,Terra,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar]
        ,[Terra,Terra,Terra,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Terra,Terra,Terra,Ar,Ar,Ar,Ar,Ar,Ar,Ar]
        ,[Ar,Terra,Terra,Terra,Terra,Ar,Ar,Ar,Ar,Ar,Ar,Terra,Terra,Ar,Ar,Terra,Terra,Terra,Terra,Terra,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar]
        ,[Ar,Ar,Ar,Ar,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Ar,Ar,Terra,Terra,Terra,Terra,Terra,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar]
        ,[Ar,Ar,Ar,Ar,Ar,Ar,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Terra,Terra,Terra,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar]
        ,[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Terra,Terra,Terra,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Terra,Terra,Terra,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar]
        ,[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Terra,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Terra,Terra,Ar,Ar,Ar,Ar,Terra,Ar,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Ar,Ar]
        ,[Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Terra,Terra,Terra,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Terra,Terra,Terra,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],
        [Ar,Terra,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Terra,Terra,Ar,Ar,Ar,Ar,Terra,Ar,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Ar,Ar,Ar,Terra,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Terra,Terra,Ar,Ar,Ar,Ar,Terra,Ar,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Ar,Ar]
        ,[Terra,Ar,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Ar,Ar,Terra,Terra,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Terra,Terra,Ar,Terra,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Terra,Terra,Ar,Ar,Ar,Ar,Terra,Ar,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Ar,Ar]
        ,[Terra,Terra,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Terra,Terra,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Terra,Terra,Terra,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar]
        ,[Terra,Terra,Terra,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Terra,Terra,Terra,Ar,Ar,Ar,Ar,Ar,Ar,Ar]
        ,[Ar,Terra,Terra,Terra,Terra,Ar,Ar,Ar,Ar,Ar,Ar,Terra,Terra,Ar,Ar,Terra,Terra,Terra,Terra,Terra,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar]
        ,[Ar,Ar,Ar,Ar,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Ar,Ar,Terra,Terra,Terra,Terra,Terra,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar]
        ,[Ar,Ar,Ar,Ar,Ar,Ar,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Terra,Terra,Terra,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar]
        ,[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Terra,Terra,Terra,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Terra,Terra,Terra,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar]
        ,[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Terra,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Terra,Terra,Ar,Ar,Ar,Ar,Terra,Ar,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Ar,Ar]
        ,[Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Terra,Terra,Terra,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Terra,Terra,Terra,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],
        [Ar,Terra,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Terra,Terra,Ar,Ar,Ar,Ar,Terra,Ar,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Ar,Ar,Ar,Terra,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Terra,Terra,Ar,Ar,Ar,Ar,Terra,Ar,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Ar,Ar]
        ,[Terra,Ar,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Ar,Ar,Terra,Terra,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Terra,Terra,Ar,Terra,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Terra,Terra,Ar,Ar,Ar,Ar,Terra,Ar,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Ar,Ar]
        ,[Terra,Terra,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Terra,Terra,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Terra,Terra,Terra,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar]
        ,[Terra,Terra,Terra,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Terra,Terra,Terra,Ar,Ar,Ar,Ar,Ar,Ar,Ar]
        ,[Ar,Terra,Terra,Terra,Terra,Ar,Ar,Ar,Ar,Ar,Ar,Terra,Terra,Ar,Ar,Terra,Terra,Terra,Terra,Terra,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar]
        ,[Ar,Ar,Ar,Ar,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Ar,Ar,Terra,Terra,Terra,Terra,Terra,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar]
        ,[Ar,Ar,Ar,Ar,Ar,Ar,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Terra,Terra,Terra,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar]
        ,[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Terra,Terra,Terra,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Terra,Terra,Terra,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar]
        ,[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Terra,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Terra,Terra,Ar,Ar,Ar,Ar,Terra,Ar,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Ar,Ar]
        ,[Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Terra,Terra,Terra,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Terra,Terra,Terra,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar]
        ]
    , objetosEstado =
        []
    , minhocasEstado =
        [Minhoca {posicaoMinhoca = Just (4,8), vidaMinhoca = Viva 100, jetpackMinhoca = 100, escavadoraMinhoca = 1, bazucaMinhoca = 0, minaMinhoca = 1, dinamiteMinhoca = 0}
        ,Minhoca {posicaoMinhoca = Just (2,2), vidaMinhoca = Viva 100, jetpackMinhoca = 100, escavadoraMinhoca = 1, bazucaMinhoca = 0, minaMinhoca = 1, dinamiteMinhoca = 0}
        ,Minhoca {posicaoMinhoca = Just (8,0), vidaMinhoca = Viva 100, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 0, minaMinhoca = 1, dinamiteMinhoca = 0}
        ]
    }

minhoca0 :: Minhoca
minhoca0 = Minhoca {posicaoMinhoca = Just (4,8), vidaMinhoca = Viva 100, jetpackMinhoca = 100, escavadoraMinhoca = 1, bazucaMinhoca = 0, minaMinhoca = 1, dinamiteMinhoca = 0}
        
minhoca1 :: Minhoca
minhoca1 = Minhoca {posicaoMinhoca = Just (2,2), vidaMinhoca = Viva 100, jetpackMinhoca = 100, escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 1}
minhoca2 :: Minhoca
minhoca2 = Minhoca {posicaoMinhoca = Just (8,0), vidaMinhoca = Viva 100, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 0, minaMinhoca = 1, dinamiteMinhoca = 0}
        
listaminhocas :: [Minhoca]
listaminhocas = [Minhoca {posicaoMinhoca = Just (4,8), vidaMinhoca = Viva 100, jetpackMinhoca = 100, escavadoraMinhoca = 1, bazucaMinhoca = 0, minaMinhoca = 1, dinamiteMinhoca = 0}
        ,Minhoca {posicaoMinhoca = Just (2,2), vidaMinhoca = Viva 100, jetpackMinhoca = 100, escavadoraMinhoca = 1, bazucaMinhoca = 0, minaMinhoca = 1, dinamiteMinhoca = 0}
        ,Minhoca {posicaoMinhoca = Just (8,0), vidaMinhoca = Viva 100, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 0, minaMinhoca = 1, dinamiteMinhoca = 0}
        ]
listaminhocas2 :: [Minhoca]
listaminhocas2 = [Minhoca {posicaoMinhoca = Just (8,0), vidaMinhoca = Viva 100, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 0, minaMinhoca = 1, dinamiteMinhoca = 0}
        ,Minhoca {posicaoMinhoca = Just (4,8), vidaMinhoca = Viva 100, jetpackMinhoca = 100, escavadoraMinhoca = 1, bazucaMinhoca = 0, minaMinhoca = 1, dinamiteMinhoca = 0}
        ,Minhoca {posicaoMinhoca = Just (2,2), vidaMinhoca = Viva 100, jetpackMinhoca = 100, escavadoraMinhoca = 1, bazucaMinhoca = 0, minaMinhoca = 1, dinamiteMinhoca = 0}
        ]