{-|
Module      : Tarefa4
Description : Implementar uma tática de jogo.

Módulo para a realização da Tarefa 4 de LI1\/LP1 em 2025\/26.
-}
module Tarefa4 where

import Data.Either

import Labs2025
import Tarefa2
import Tarefa3
import Tarefa0_2025(eTerrenoDestrutivel)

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
    | temDisparo =  if null(procuraTerrenosTerra mapa) then 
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
    False = if podeDestruirMinhoca estado then
                indicacoes (minhocaSaiMapa mE obE mapa)
            else (0,Move Norte)
funcaoAvancaMinhocas estado@Estado{minhocasEstado= mE , objetosEstado = obE , mapaEstado = mapa} 
    True= undefined
   
indicacoes :: [(NumMinhoca,Jogada,Bool)] -> (NumMinhoca,Jogada)
indicacoes e = undefined

minhocaSaiMapa :: [Minhoca] -> [Objeto] -> Mapa -> [(NumMinhoca,Jogada,Bool)]
minhocaSaiMapa [] _ _ = [(0,Move Norte,False)]
minhocaSaiMapa _ _ [] = [(0,Move Norte,False)]
minhocaSaiMapa (h:t) lOb mapa =  undefined

podeDestruirMinhoca :: Estado -> Bool
podeDestruirMinhoca estado@Estado{minhocasEstado= mE , objetosEstado = obE , mapaEstado = mapa}  
    = undefined
--------------------------------------------------------------------------------------------------------------------------------------------------------------------
---------------------------------------------------------------Encontrar todos os Terrenos Terra------------------------------------------------------------------
-----------------------------------------------------------------------------------------------------------------------------------------------------------------
procuraTerrenosTerra :: Mapa -> [Posicao]
procuraTerrenosTerra [] = []
procuraTerrenosTerra m = funcaoTerrenoTerra m  $ calculaPosicoes $ dimensaoMatriz m
funcaoTerrenoTerra :: Mapa -> [Posicao] -> [Posicao]
funcaoTerrenoTerra _ [] = []
funcaoTerrenoTerra mapa l
    = filter (\terreno -> eTerrenoDestrutivel $ encontraPosicaoMatriz1 terreno mapa ) l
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


