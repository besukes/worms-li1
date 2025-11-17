module Main where

import Labs2025
import Tarefa4
import Magic


-----------------------------------------------------------------------Mapas------------------------------------------------------------------------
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

-- | Definir aqui os testes do grupo para a Tarefa 4
testesTarefa4 :: [Estado]
testesTarefa4 = []

dataTarefa4 :: IO TaskData
dataTarefa4 = do
    let ins = testesTarefa4
    outs <- mapM (runTest . tatica) ins
    return $ T4 ins outs

main :: IO ()
main = runFeedback =<< dataTarefa4