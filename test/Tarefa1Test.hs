module Main where

import Labs2025
import Tarefa1
import Magic

m1 :: Minhoca
m1 = Minhoca{posicaoMinhoca = Just (1,1),
 vidaMinhoca = Viva 100 ,
  jetpackMinhoca = 10 , 
  bazucaMinhoca = 10 ,
   escavadoraMinhoca = 10,
    minaMinhoca = 10,
     dinamiteMinhoca = 10}      
m2 :: Minhoca
m2 = Minhoca{posicaoMinhoca = Just (2,3),
 vidaMinhoca = Viva 1,
  jetpackMinhoca = 10 , 
  bazucaMinhoca = 10 ,
   escavadoraMinhoca = 10,
    minaMinhoca = 10,
     dinamiteMinhoca = 10}
m3 :: Minhoca
m3 = Minhoca{posicaoMinhoca = Just (2,3),
 vidaMinhoca = Morta,
  jetpackMinhoca = 10 , 
  bazucaMinhoca = 10 ,
   escavadoraMinhoca = 10,
    minaMinhoca = 10,
     dinamiteMinhoca = 10}
m4 :: Minhoca
m4 = Minhoca{posicaoMinhoca = Nothing,
 vidaMinhoca = Morta,
  jetpackMinhoca = 10 , 
  bazucaMinhoca = 10 ,
   escavadoraMinhoca = 10,
    minaMinhoca = 10,
     dinamiteMinhoca = 10}
m5 :: Minhoca
m5 = Minhoca{posicaoMinhoca = Nothing,
 vidaMinhoca = Viva 100,
  jetpackMinhoca = 10 , 
  bazucaMinhoca = 10 ,
   escavadoraMinhoca = 10,
    minaMinhoca = 10,
     dinamiteMinhoca = 10}
m6 :: Minhoca
m6 = Minhoca{posicaoMinhoca = Nothing,
 vidaMinhoca = Morta,
  jetpackMinhoca = -1 , 
  bazucaMinhoca = 10 ,
   escavadoraMinhoca = 10,
    minaMinhoca = 10,
     dinamiteMinhoca = 10}
m7 :: Minhoca
m7 = Minhoca{posicaoMinhoca = Just (0,0),
 vidaMinhoca = Viva 0,
  jetpackMinhoca = -1 , 
  bazucaMinhoca = 10 ,
   escavadoraMinhoca = 10,
    minaMinhoca = 10,
     dinamiteMinhoca = 10}
estadosArabes :: Estado
estadosArabes = Estado {objetosEstado = 
        [Disparo{posicaoDisparo = (4,1),direcaoDisparo = Norte,tipoDisparo = Bazuca ,tempoDisparo = Nothing, donoDisparo = 0},
         Barril{posicaoBarril=(3,4),explodeBarril = False},Barril{posicaoBarril =(2,4),explodeBarril = False},
         Disparo{posicaoDisparo = (1,2),direcaoDisparo = Este , tipoDisparo = Mina,tempoDisparo = Just 2,donoDisparo =1}] ,
            minhocasEstado = [m1, m2] ,
            mapaEstado = [[Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar],[Terra,Terra,Ar,Agua,Agua],[Pedra,Pedra,Pedra,Agua,Agua]]}
-------------------------------------------------------------------------------------------------------
estadosUnidos :: Estado
estadosUnidos = Estado {objetosEstado = [] , minhocasEstado = [m1,m2] 
 ,mapaEstado = [[Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar],[Terra,Terra,Ar,Agua,Agua],[Pedra,Pedra,Pedra,Agua,Agua]]}

mapaInvalido :: Estado
mapaInvalido = Estado{minhocasEstado = [] ,objetosEstado = [] ,
        mapaEstado = []}

soMinhocas :: Estado
soMinhocas = Estado{minhocasEstado=[m1,m2],
        mapaEstado=[[Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar],[Terra,Terra,Ar,Agua,Agua],[Pedra,Pedra,Pedra,Agua,Agua]],
        objetosEstado = []}
soObjetos :: Estado
soObjetos = Estado{minhocasEstado=[],
        mapaEstado=[[Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar],[Terra,Terra,Ar,Agua,Agua],[Pedra,Pedra,Pedra,Agua,Agua]],
        objetosEstado = [Disparo{posicaoDisparo = (2,0),direcaoDisparo = Norte,tipoDisparo = Bazuca,tempoDisparo = Nothing, donoDisparo = 0},
                Barril{posicaoBarril=(2,0),explodeBarril = False},Barril{posicaoBarril =(2,2),explodeBarril = False}]}

estadosUnidos1 :: Estado
estadosUnidos1 = Estado {
objetosEstado = [Disparo{posicaoDisparo = (2,0),direcaoDisparo = Norte,tipoDisparo = Bazuca,tempoDisparo = Nothing, donoDisparo = 0},
                Barril{posicaoBarril=(2,0),explodeBarril = False},Barril{posicaoBarril =(2,2),explodeBarril = False}] 
, minhocasEstado = [m1,m2] 
,mapaEstado = [[Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar],[Terra,Terra,Terra,Agua,Agua],[Pedra,Pedra,Pedra,Agua,Agua]]}

estadoReal :: Estado
estadoReal =Estado {objetosEstado = 
    [Disparo{posicaoDisparo = (1,1),direcaoDisparo = Norte,tipoDisparo = Bazuca,tempoDisparo = Nothing, donoDisparo = 1},
    Barril{posicaoBarril=(2,0),explodeBarril = False},Barril{posicaoBarril =(2,2),explodeBarril = False},
    Disparo{posicaoDisparo = (3,3),direcaoDisparo = Este , tipoDisparo = Dinamite ,tempoDisparo = Just 2,donoDisparo =0},
    Disparo{posicaoDisparo=(1,1) , direcaoDisparo = Norte , tipoDisparo = Dinamite ,tempoDisparo = Just 1 ,donoDisparo = 1}] ,
            minhocasEstado = [m1, m2] ,
            mapaEstado = [[Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar],[Terra,Terra,Terra,Agua,Agua],[Pedra,Pedra,Pedra,Agua,Agua]]}

estadoPortugues :: Estado
estadoPortugues = Estado {objetosEstado = 
    [Disparo{posicaoDisparo = (1,1),direcaoDisparo = Norte,tipoDisparo = Bazuca,tempoDisparo = Nothing, donoDisparo = 1},
    Barril{posicaoBarril=(2,0),explodeBarril = False},Barril{posicaoBarril =(2,2),explodeBarril = False},
    Disparo{posicaoDisparo = (3,3),direcaoDisparo = Este , tipoDisparo = Dinamite ,tempoDisparo = Just 2,donoDisparo =0},
    Disparo{posicaoDisparo=(4,1) , direcaoDisparo = Norte , tipoDisparo = Dinamite ,tempoDisparo = Just 1 ,donoDisparo = 1}] ,
            minhocasEstado = [m1, m2] ,
            mapaEstado = [[Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar],[Terra,Terra,Terra,Agua,Agua],[Pedra,Pedra,Pedra,Agua,Agua]]}

estado1 :: Estado 
estado1 = Estado {objetosEstado = 
    [Disparo{posicaoDisparo = (1,1),direcaoDisparo = Norte,tipoDisparo = Bazuca,tempoDisparo = Nothing, donoDisparo = 1},
    Barril{posicaoBarril=(2,0),explodeBarril = False},Barril{posicaoBarril =(2,2),explodeBarril = False}],minhocasEstado = [m3, m4] ,
            mapaEstado = [[Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar],[Terra,Terra,Terra,Agua,Agua],[Pedra,Pedra,Pedra,Agua,Agua]]}

estadoDisparoInvalido1 :: Estado
estadoDisparoInvalido1 = Estado {objetosEstado = 
    [Disparo{posicaoDisparo = (1,1),direcaoDisparo = Norte,tipoDisparo = Jetpack,tempoDisparo = Nothing, donoDisparo = 1},
    Barril{posicaoBarril=(2,0),explodeBarril = False},Barril{posicaoBarril =(2,2),explodeBarril = False},
    Disparo{posicaoDisparo = (3,3),direcaoDisparo = Este , tipoDisparo = Dinamite ,tempoDisparo = Just 2,donoDisparo =0},
    Disparo{posicaoDisparo=(4,1) , direcaoDisparo = Norte , tipoDisparo = Dinamite ,tempoDisparo = Just 1 ,donoDisparo = 1}] ,
            minhocasEstado = [m3, m2] ,
            mapaEstado = [[Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar],[Terra,Terra,Terra,Agua,Agua],[Pedra,Pedra,Pedra,Agua,Agua]]}
estadoDisparoInvalido2 :: Estado
estadoDisparoInvalido2 = Estado {objetosEstado = 
    [Disparo{posicaoDisparo = (1,1),direcaoDisparo = Norte,tipoDisparo = Escavadora,tempoDisparo = Nothing, donoDisparo = 1},
    Barril{posicaoBarril=(2,0),explodeBarril = False},Barril{posicaoBarril =(2,2),explodeBarril = False},
    Disparo{posicaoDisparo = (3,3),direcaoDisparo = Este , tipoDisparo = Dinamite ,tempoDisparo = Just 2,donoDisparo =0},
    Disparo{posicaoDisparo=(4,1) , direcaoDisparo = Norte , tipoDisparo = Dinamite ,tempoDisparo = Just 1 ,donoDisparo = 1}] ,
            minhocasEstado = [m3, m2] ,
            mapaEstado = [[Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar],[Terra,Terra,Terra,Agua,Agua],[Pedra,Pedra,Pedra,Agua,Agua]]}

estado6 :: Estado
estado6 = Estado {
objetosEstado = [
                Disparo{posicaoDisparo = (2,0),direcaoDisparo = Norte,tipoDisparo = Bazuca,tempoDisparo = Nothing, donoDisparo = 0},
                Barril{posicaoBarril=(2,0),explodeBarril = False},Barril{posicaoBarril =(2,2),explodeBarril = False}
                ] 
, minhocasEstado = [m5] 
,mapaEstado = [[Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar],[Terra,Terra,Terra,Agua,Agua],[Pedra,Pedra,Pedra,Agua,Agua]]}
estado7 :: Estado
estado7 =Estado {
objetosEstado = [
                Disparo{posicaoDisparo = (2,0),direcaoDisparo = Norte,tipoDisparo = Bazuca,tempoDisparo = Nothing, donoDisparo = 0},
                Barril{posicaoBarril=(2,0),explodeBarril = False},Barril{posicaoBarril =(2,2),explodeBarril = False}
                ] 
, minhocasEstado = [m4] 
,mapaEstado = [[Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar],[Terra,Terra,Terra,Agua,Agua],[Pedra,Pedra,Pedra,Agua,Agua]]}
estadoBazuca :: Estado
estadoBazuca = Estado {
objetosEstado = [Disparo{posicaoDisparo = (3,0),direcaoDisparo = Sul,tipoDisparo = Bazuca,tempoDisparo = Nothing, donoDisparo = 0},
                Barril{posicaoBarril=(2,0),explodeBarril = False},Barril{posicaoBarril =(2,2),explodeBarril = False}] 
, minhocasEstado = [m2] 
,mapaEstado = [[Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar],[Terra,Terra,Terra,Agua,Agua],[Pedra,Pedra,Pedra,Agua,Agua]]}

estadoBazuca2 :: Estado
estadoBazuca2 = Estado {
objetosEstado = [Disparo{posicaoDisparo = (1,0),direcaoDisparo = Noroeste,tipoDisparo = Bazuca,tempoDisparo = Nothing, donoDisparo = 0},
                Disparo{posicaoDisparo = (3,1),direcaoDisparo = Sudoeste,tipoDisparo = Bazuca,tempoDisparo = Nothing, donoDisparo = 1},
                Disparo{posicaoDisparo = (3,0),direcaoDisparo = Oeste,tipoDisparo = Bazuca,tempoDisparo = Nothing, donoDisparo = 2}] 
, minhocasEstado = [m1,m2,m4] 
,mapaEstado = [[Ar,Ar,Ar,Ar,Ar],[Terra,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar],[Terra,Terra,Terra,Agua,Agua],[Pedra,Pedra,Pedra,Agua,Agua]]}

estadoBazuca3 :: Estado
estadoBazuca3 = Estado {
objetosEstado = [Disparo{posicaoDisparo = (3,0),direcaoDisparo = Nordeste,tipoDisparo = Bazuca,tempoDisparo = Nothing, donoDisparo = 0},
                Disparo{posicaoDisparo = (3,0),direcaoDisparo = Sudeste,tipoDisparo = Bazuca,tempoDisparo = Nothing, donoDisparo = 1},
                Disparo{posicaoDisparo = (3,0),direcaoDisparo = Este,tipoDisparo = Bazuca,tempoDisparo = Nothing, donoDisparo = 2}] 
, minhocasEstado = [m1,m2,m4] 
,mapaEstado = [[Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar],[Terra,Terra,Terra,Agua,Agua],[Pedra,Pedra,Pedra,Agua,Agua]]}

estadoBazuca4 :: Estado
estadoBazuca4 = Estado {
objetosEstado = [Disparo{posicaoDisparo = (3,0),direcaoDisparo = Oeste,tipoDisparo = Bazuca,tempoDisparo = Nothing, donoDisparo = 0}] 
, minhocasEstado = [m1,m2,m4] 
,mapaEstado = [[Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar],[Terra,Terra,Terra,Agua,Agua],[Pedra,Pedra,Pedra,Agua,Agua]]}

estadoMunicao1 :: Estado
estadoMunicao1 = Estado {
objetosEstado = [Disparo{posicaoDisparo = (3,0),direcaoDisparo = Oeste,tipoDisparo = Bazuca,tempoDisparo = Nothing, donoDisparo = 0}] 
, minhocasEstado = [m6] 
,mapaEstado = [[Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar],[Terra,Terra,Terra,Agua,Agua],[Pedra,Pedra,Pedra,Agua,Agua]]}

estadoMunicao2 :: Estado
estadoMunicao2 = Estado {
objetosEstado = [Disparo{posicaoDisparo = (3,0),direcaoDisparo = Oeste,tipoDisparo = Bazuca,tempoDisparo = Nothing, donoDisparo = 0}] 
, minhocasEstado = [m7] 
,mapaEstado = [[Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar],[Terra,Terra,Terra,Agua,Agua],[Pedra,Pedra,Pedra,Agua,Agua]]}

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
        [Disparo {posicaoDisparo = (4,4), direcaoDisparo = Norte, tipoDisparo = Dinamite, tempoDisparo = Just 0, donoDisparo = 1}
        ,Disparo {posicaoDisparo = (2,2), direcaoDisparo = Norte, tipoDisparo = Dinamite, tempoDisparo = Just 4, donoDisparo = 0}
        ,Disparo {posicaoDisparo = (2,3), direcaoDisparo = Norte, tipoDisparo = Mina, tempoDisparo = Nothing, donoDisparo = 0}
        ]
    , minhocasEstado =
        [Minhoca {posicaoMinhoca = Nothing, vidaMinhoca = Morta, jetpackMinhoca = 10, escavadoraMinhoca = 10, bazucaMinhoca = 10, minaMinhoca = 10, dinamiteMinhoca = 10},
        Minhoca {posicaoMinhoca = Just (1,1), vidaMinhoca = Viva 59, jetpackMinhoca = 10, escavadoraMinhoca = 10, bazucaMinhoca = 10, minaMinhoca = 10, dinamiteMinhoca = 10}
        ]
    }
estado9 :: Estado
estado9 =Estado
    { mapaEstado =
        [[Ar,Ar,Ar],[Terra,Terra,Terra]]
    , objetosEstado = []
    , minhocasEstado =
        [Minhoca {posicaoMinhoca = Nothing, vidaMinhoca = Morta, jetpackMinhoca = 10, escavadoraMinhoca = 10, bazucaMinhoca = 10, minaMinhoca = 10, dinamiteMinhoca = 10},
        Minhoca {posicaoMinhoca = Just (0,1), vidaMinhoca = Viva 0, jetpackMinhoca = 10, escavadoraMinhoca = 10, bazucaMinhoca = 10, minaMinhoca = 10, dinamiteMinhoca = 10}]
    }

---------------------------------------------------------------------------------------------------------------------------------------
-- | Definir aqui os testes do grupo para a Tarefa 1
testesTarefa1 :: [Estado]
testesTarefa1 = [estadosArabes,estadosUnidos,estadosUnidos1,estadoReal,
                mapaInvalido,estadoPortugues,soMinhocas,soObjetos,estado1,
                estadoDisparoInvalido1,estadoDisparoInvalido2,estado6,estado7,
                estadoBazuca,estadoBazuca2,estadoBazuca3,estadoBazuca4,estadoMunicao1,
                estadoMunicao2,estado8,estado9]

dataTarefa1 :: IO TaskData
dataTarefa1 = do
    let ins = testesTarefa1
    outs <- mapM (runTest . validaEstado) ins
    return $ T1 ins outs

main :: IO ()
main = runFeedback =<< dataTarefa1
