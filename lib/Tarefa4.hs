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

----------------------------------------------------------------------------------------------------------------------------------------------------

---------------------------------------------------------------------------------------------------------------------------------------------------------
-- | Para um número de ticks desde o início da tática, dado um estado, determina a próxima jogada.
jogadaTatica :: Ticks -> Estado -> (NumMinhoca,Jogada)
jogadaTatica _ estado@Estado{minhocasEstado= [] , objetosEstado = obE , mapaEstado = mapa} = (0,Move Norte)
jogadaTatica t estado@Estado{minhocasEstado= mE , objetosEstado = obE , mapaEstado = mapa} 
    | temDisparo = if null(procuraTerrenosTerra mapa) then 
                                funcaoAvancaMinhocas estado temDisparo
                              else destruirTerrenos estado
    | otherwise = funcaoAvancaMinhocas estado temDisparo
                        where temDisparo = temMunicaoMinhocas mE

funcaoAvancaMinhocas :: Estado -> Bool -> (NumMinhoca,Jogada)
funcaoAvancaMinhocas estado
    False = if podeSairMapa estado then
                indicacoes estado
            else (0,Move Norte)
funcaoAvancaMinhocas estado@Estado{minhocasEstado= mE , objetosEstado = obE , mapaEstado = mapa} 
    True= undefined

podeSairMapa :: Estado -> Bool
podeSairMapa Estado{minhocasEstado= [] , objetosEstado = _ , mapaEstado = _} = False
podeSairMapa Estado{minhocasEstado= _ , objetosEstado = _ , mapaEstado = []}  = False
podeSairMapa Estado{minhocasEstado= (h:t) , objetosEstado = obE , mapaEstado = mapa}
    = minhocaSaiMapa h obE mapa && podeSairMapa Estado{minhocasEstado= t , objetosEstado = obE , mapaEstado = mapa}

---------------------------------------------------------------Encontrar todos os Terrenos Terra----------------------------------------------------------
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
-----------------------------------------------------------------------Exemplos------------------------------------------------------------------------
m1 :: Mapa
m1 = [[Terra,Terra,Terra,Terra,Terra],
      [Terra,Terra,Terra,Terra,Terra],
      [Terra,Terra,Ar,Terra,Terra],
      [Terra,Terra,Terra,Terra,Terra],
      [Terra,Terra,Terra,Terra,Terra]]
m2 :: Mapa
m2 = [[Ar,Ar,Ar,Ar,Ar]
    ,[Ar,Ar,Ar,Ar,Ar]
    ,[Ar,Terra,Ar,Ar,Ar]
    ,[Terra,Terra,Terra,Terra,Agua]
    ,[Pedra,Pedra,Pedra,Ar,Agua]]
-------------------------------------------------------------------------------------------------------------------------------------------------------
temMunicaoMinhocas :: [Minhoca] -> Bool
temMunicaoMinhocas l = foldr ((&&).municaoUmaMinhoca) False l

municaoUmaMinhoca :: Minhoca -> Bool
municaoUmaMinhoca Minhoca{jetpackMinhoca = mun1 , bazucaMinhoca = mun2,escavadoraMinhoca=mun3,minaMinhoca=mun4,dinamiteMinhoca=mun5} 
        = mun1 >0 && mun2 > 0 && mun3 >0 && mun4 > 0 && mun5 >0


