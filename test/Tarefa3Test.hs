module Main where

import Labs2025
import Tarefa3
import Magic

m1 :: Minhoca
m1 = Minhoca{posicaoMinhoca = Just (1,1),
 vidaMinhoca = Viva 59 ,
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
m3 = Minhoca{posicaoMinhoca = Just (3,3),
 vidaMinhoca = Viva 100,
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
m5 = Minhoca{posicaoMinhoca = Just (4,3),
 vidaMinhoca = Viva 100,
  jetpackMinhoca = 10 , 
  bazucaMinhoca = 10 ,
   escavadoraMinhoca = 10,
    minaMinhoca = 10,
     dinamiteMinhoca = 10}
m6 :: Minhoca
m6 = Minhoca{posicaoMinhoca = Nothing,
 vidaMinhoca = Morta,
  jetpackMinhoca = 10 , 
  bazucaMinhoca = 10 ,
   escavadoraMinhoca = 10,
    minaMinhoca = 10,
     dinamiteMinhoca = 10}
-----------------------------------------------------------------------------------------------
estadosArabes :: Estado
estadosArabes = Estado {objetosEstado = 
        [Disparo{posicaoDisparo = (4,1),direcaoDisparo = Norte,tipoDisparo = Bazuca ,tempoDisparo = Nothing, donoDisparo = 0},
         Barril{posicaoBarril=(3,4),explodeBarril = False},Barril{posicaoBarril =(2,4),explodeBarril = False},
         Disparo{posicaoDisparo = (1,2),direcaoDisparo = Este , tipoDisparo = Mina,tempoDisparo = Just 2,donoDisparo =1}] ,
            minhocasEstado = [m1, m2] ,
            mapaEstado = [[Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar],[Terra,Terra,Ar,Agua,Agua],[Pedra,Pedra,Pedra,Agua,Agua]]}
-------------------------------------------------------------------------------------------------------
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
        objetosEstado = [Barril{posicaoBarril=(2,0),explodeBarril = False},Barril{posicaoBarril =(2,2),explodeBarril = False}]}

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
objetosEstado = [Disparo{posicaoDisparo = (3,0),direcaoDisparo = Nordeste,tipoDisparo = Bazuca,tempoDisparo = Nothing, donoDisparo = 0},
                Disparo{posicaoDisparo = (3,0),direcaoDisparo = Sudeste,tipoDisparo = Bazuca,tempoDisparo = Nothing, donoDisparo = 1},
                Disparo{posicaoDisparo = (3,0),direcaoDisparo = Este,tipoDisparo = Bazuca,tempoDisparo = Nothing, donoDisparo = 2},
                Barril{posicaoBarril=(2,0),explodeBarril = False},Barril{posicaoBarril =(2,2),explodeBarril = False}] 
, minhocasEstado = [m1,m2,m4] 
,mapaEstado = [[Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar],[Terra,Terra,Terra,Agua,Agua],[Pedra,Pedra,Pedra,Agua,Agua]]}

estadoMina :: Estado
estadoMina = Estado {
objetosEstado = [Disparo{posicaoDisparo = (2,0),direcaoDisparo = Nordeste,tipoDisparo = Mina,tempoDisparo = Nothing, donoDisparo = 0},
                Disparo{posicaoDisparo = (2,1),direcaoDisparo = Sudeste,tipoDisparo = Mina,tempoDisparo = Just 1, donoDisparo = 1},
                Disparo{posicaoDisparo = (2,2),direcaoDisparo = Este,tipoDisparo = Mina,tempoDisparo = Just 2, donoDisparo = 2}] 
, minhocasEstado = [m1,m2,m4] 
,mapaEstado = [[Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar],[Terra,Terra,Terra,Agua,Agua],[Pedra,Pedra,Pedra,Agua,Agua]]}
estadoMina2 :: Estado
estadoMina2 = Estado {
objetosEstado = [Disparo{posicaoDisparo = (1,0),direcaoDisparo = Nordeste,tipoDisparo = Mina,tempoDisparo = Nothing, donoDisparo = 1},
                Disparo{posicaoDisparo = (1,3),direcaoDisparo = Nordeste,tipoDisparo = Mina,tempoDisparo = Nothing, donoDisparo = 0}]
, minhocasEstado = [m1,m2] 
,mapaEstado = [[Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar],[Terra,Terra,Terra,Agua,Agua],[Pedra,Pedra,Pedra,Agua,Agua]]}

estadoMina3 :: Estado
estadoMina3 = Estado {
objetosEstado = [Disparo{posicaoDisparo = (1,4),direcaoDisparo = Nordeste,tipoDisparo = Mina,tempoDisparo = Nothing, donoDisparo = 0}]
, minhocasEstado = [m1,m2,m4] 
,mapaEstado = [[Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar],[Ar,Terra,Ar,Ar,Ar],[Terra,Terra,Terra,Terra,Agua],[Pedra,Pedra,Pedra,Agua,Agua]]}

estadoNovo :: Estado
estadoNovo = Estado {objetosEstado = [Disparo{posicaoDisparo = (1,4),direcaoDisparo = Nordeste,tipoDisparo = Bazuca,tempoDisparo = Nothing, donoDisparo = 0},
                                Disparo{posicaoDisparo = (1,3),direcaoDisparo = Nordeste,tipoDisparo = Bazuca,tempoDisparo = Nothing, donoDisparo = 1},
                                Disparo{posicaoDisparo = (1,2),direcaoDisparo = Nordeste,tipoDisparo = Dinamite,tempoDisparo = Just 4, donoDisparo = 1}]
        , minhocasEstado = [m1,m2,m4] 
        ,mapaEstado = [[Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar],[Ar,Terra,Ar,Ar,Ar],[Terra,Terra,Terra,Terra,Agua],[Pedra,Pedra,Pedra,Agua,Agua]]}
estadoNovo2 :: Estado
estadoNovo2 = Estado {objetosEstado =[Disparo{posicaoDisparo = (0,3),direcaoDisparo = Norte,tipoDisparo = Mina,tempoDisparo = Nothing, donoDisparo = 0},
                                Disparo{posicaoDisparo = (0,1),direcaoDisparo = Norte,tipoDisparo = Dinamite,tempoDisparo = Just 4, donoDisparo = 0}]
        , minhocasEstado = [m1,m2,m4] 
        ,mapaEstado = [[Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar],[Ar,Terra,Ar,Ar,Ar],[Terra,Terra,Terra,Terra,Agua],[Pedra,Pedra,Pedra,Agua,Agua]]}
estadoTeste :: Estado
estadoTeste =Estado
    { mapaEstado =
        [[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar]
        ,[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar]
        ,[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar]
        ,[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar]
        ,[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar]
        ,[Ar,Ar,Agua,Pedra,Pedra,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar]
        ,[Ar,Agua,Agua,Ar,Ar,Pedra,Ar,Ar,Ar,Pedra,Pedra,Ar,Pedra,Ar,Ar,Ar,Ar,Ar,Ar,Ar]
        ,[Agua,Agua,Agua,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar]
        ,[Agua,Agua,Agua,Agua,Agua,Agua,Agua,Agua,Pedra,Pedra,Pedra,Pedra,Pedra,Ar,Ar,Ar,Ar,Ar,Ar,Ar]
        ,[Agua,Agua,Agua,Agua,Agua,Agua,Agua,Agua,Agua,Agua,Agua,Agua,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar]
        ]
    , objetosEstado =
        [
        Disparo {posicaoDisparo = (1,3), direcaoDisparo = Sudeste, tipoDisparo = Dinamite, tempoDisparo = Just 0, donoDisparo = 0},
        Disparo{posicaoDisparo = (9,6),direcaoDisparo = Norte,tipoDisparo = Mina,tempoDisparo = Just 2, donoDisparo = 0},
        Disparo{posicaoDisparo = (0,0),direcaoDisparo = Sul,tipoDisparo = Dinamite,tempoDisparo = Just 1, donoDisparo = 1}
        ]
    , minhocasEstado =
        [Minhoca {posicaoMinhoca = Just (6,8), vidaMinhoca = Viva 80, jetpackMinhoca = 1, 
        escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 62},m6
        ]
    }
estadoTeste2 :: Estado
estadoTeste2 = Estado{objetosEstado =[Disparo{posicaoDisparo = (0,3),direcaoDisparo = Norte,tipoDisparo = Mina,tempoDisparo = Just 2, donoDisparo = 0},
                                Barril{posicaoBarril=(1,2),explodeBarril = True},
                                Disparo{posicaoDisparo = (4,4),direcaoDisparo = Norte,tipoDisparo = Mina,tempoDisparo = Just 0, donoDisparo = 1},
                                Disparo{posicaoDisparo = (2,1),direcaoDisparo = Oeste,tipoDisparo = Bazuca,tempoDisparo = Nothing, donoDisparo = 0}]
        , minhocasEstado = [m5,m6] 
        ,mapaEstado = [[Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar],[Ar,Terra,Ar,Ar,Ar],[Terra,Terra,Terra,Terra,Agua],[Pedra,Pedra,Pedra,Ar,Agua]]}
estadoTeste3 :: Estado
estadoTeste3 = Estado{objetosEstado =[Disparo{posicaoDisparo = (2,2),direcaoDisparo = Norte,
                                tipoDisparo = Dinamite,tempoDisparo = Just 0, donoDisparo = 0}]
        , minhocasEstado = [m4] 
        ,mapaEstado = [[Terra,Terra,Terra,Terra,Terra],
                      [Terra,Terra,Terra,Terra,Terra],
                      [Terra,Terra,Ar,Terra,Terra],
                      [Terra,Terra,Terra,Terra,Terra],
                      [Terra,Terra,Terra,Terra,Terra]]}
estadoTeste4 :: Estado
estadoTeste4 = Estado{objetosEstado = [Disparo{posicaoDisparo = (4,4),direcaoDisparo = Norte,
                                tipoDisparo = Dinamite,tempoDisparo = Just 0, donoDisparo = 1},
                                Disparo{posicaoDisparo = (2,2),direcaoDisparo = Norte,
                                tipoDisparo = Dinamite,tempoDisparo = Just 4, donoDisparo = 0},
                                Disparo{posicaoDisparo = (1,2),direcaoDisparo = Norte,
                                tipoDisparo = Mina,tempoDisparo = Nothing, donoDisparo = 0}]
        , minhocasEstado = [m4,m1] 
        ,mapaEstado = [[Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar],[Ar,Terra,Ar,Ar,Ar],[Terra,Terra,Terra,Terra,Agua],[Pedra,Pedra,Pedra,Ar,Agua]]}
estadoTeste5 :: Estado
estadoTeste5 = Estado{objetosEstado = [Disparo{posicaoDisparo = (4,4),direcaoDisparo = Norte,
                                tipoDisparo = Dinamite,tempoDisparo = Just 0, donoDisparo = 0},
                                Disparo{posicaoDisparo = (4,3),direcaoDisparo = Norte,
                                tipoDisparo = Dinamite,tempoDisparo = Just 0, donoDisparo = 1},
                                Disparo{posicaoDisparo = (2,2),direcaoDisparo = Norte,
                                tipoDisparo = Mina,tempoDisparo = Nothing, donoDisparo = 0}]
        , minhocasEstado = [m1,m3] 
        ,mapaEstado = [[Ar,Ar,Ar,Ar,Ar],
                        [Ar,Ar,Ar,Ar,Ar],
                        [Ar,Terra,Ar,Ar,Ar],
                        [Terra,Terra,Terra,Ar,Agua],
                        [Pedra,Pedra,Pedra,Ar,Agua]]}
--------------------------------------------------------------------------------------------------------------
{-O estadoTeste7 e o estadoTeste8 sao literalmente os mesmos estados apenas com as minhocas trocadas em indice , 
e é esperado um caso diferente nas duas , oque não faz sentido-}
estadoTeste7 :: Estado
estadoTeste7 = Estado{objetosEstado = []
        , minhocasEstado = [Minhoca {posicaoMinhoca = Just (2,4), vidaMinhoca = Viva 100, jetpackMinhoca = 1, 
        escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 62},
                           Minhoca {posicaoMinhoca = Just (3,4), vidaMinhoca = Viva 100, jetpackMinhoca = 1, 
        escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 62}] 
        ,mapaEstado = [[Ar,Ar,Ar,Ar,Ar],
                        [Ar,Ar,Ar,Ar,Ar],
                        [Ar,Terra,Ar,Ar,Ar],
                        [Terra,Terra,Terra,Ar,Ar],
                        [Pedra,Pedra,Pedra,Ar,Agua]]}
estadoTeste8 :: Estado
estadoTeste8 = Estado{objetosEstado = []
        , minhocasEstado = [Minhoca {posicaoMinhoca = Just (3,4), vidaMinhoca = Viva 100, jetpackMinhoca = 1, 
        escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 62},
                           Minhoca {posicaoMinhoca = Just (2,4), vidaMinhoca = Viva 100, jetpackMinhoca = 1, 
        escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 62}] 
        ,mapaEstado = [[Ar,Ar,Ar,Ar,Ar],
                        [Ar,Ar,Ar,Ar,Ar],
                        [Ar,Terra,Ar,Ar,Ar],
                        [Terra,Terra,Terra,Ar,Ar],
                        [Pedra,Pedra,Pedra,Ar,Agua]]}
--------------------------------------------------------------------------------------------------------
estadoTeste10 :: Estado
estadoTeste10 = Estado{objetosEstado = []
        , minhocasEstado = [m3,m2] 
        ,mapaEstado = [[Ar,Ar,Ar,Ar,Ar],
                        [Ar,Ar,Ar,Ar,Ar],
                        [Ar,Terra,Ar,Ar,Ar],
                        [Terra,Terra,Terra,Ar,Ar],
                        [Pedra,Pedra,Pedra,Terra,Agua]]}
estadoTeste11 :: Estado
estadoTeste11 = Estado{objetosEstado = []
        , minhocasEstado = [Minhoca {posicaoMinhoca = Just (1,4), vidaMinhoca = Viva 0, jetpackMinhoca = 1, 
        escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 62},
                           Minhoca {posicaoMinhoca = Just (2,4), vidaMinhoca = Viva 1, jetpackMinhoca = 1, 
        escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 62},
                           Minhoca {posicaoMinhoca = Just (3,4), vidaMinhoca = Viva 1, jetpackMinhoca = 1, 
        escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 62}] 
        ,mapaEstado = [[Ar,Ar,Ar,Ar,Ar],
                        [Ar,Ar,Ar,Ar,Ar],
                        [Ar,Terra,Ar,Ar,Ar],
                        [Terra,Terra,Terra,Ar,Ar],
                        [Pedra,Pedra,Pedra,Ar,Agua]]}
estado12 :: Estado
estado12 =Estado
    { mapaEstado =
        [[Ar,Ar,Ar],[Terra,Terra,Terra]]
    , objetosEstado = [Disparo{posicaoDisparo = (0,1),direcaoDisparo = Norte,
                                tipoDisparo = Mina,tempoDisparo = Nothing, donoDisparo = 1}]
    , minhocasEstado = [Minhoca {posicaoMinhoca = Just (0,2), vidaMinhoca = Morta, 
                                jetpackMinhoca = 10, escavadoraMinhoca = 10, bazucaMinhoca = 10, minaMinhoca = 10, dinamiteMinhoca = 10},m4]}
estado13 :: Estado
estado13 =Estado
    { mapaEstado =
        [[Ar,Agua,Ar],[Terra,Terra,Terra]]
    , objetosEstado = [Barril{posicaoBarril=(0,1),explodeBarril = False}]
    , minhocasEstado = []}
estadoTeste12 :: Estado
estadoTeste12 = Estado{objetosEstado = []
        , minhocasEstado = [Minhoca {posicaoMinhoca = Just (2,0), vidaMinhoca = Viva 1, jetpackMinhoca = 1, 
        escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 62},
                           Minhoca {posicaoMinhoca = Just (1,0), vidaMinhoca = Viva 1, jetpackMinhoca = 1, 
        escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 62}] 
        ,mapaEstado = [[Ar,Ar,Ar,Ar,Ar],
                        [Ar,Ar,Ar,Ar,Ar],
                        [Ar,Terra,Ar,Ar,Ar],
                        [Terra,Terra,Terra,Ar,Ar],
                        [Pedra,Pedra,Pedra,Ar,Agua]]}
estado1 :: Estado 
estado1 = Estado {objetosEstado = 
    [Disparo{posicaoDisparo = (1,1),direcaoDisparo = Sul,tipoDisparo = Bazuca,tempoDisparo = Nothing, donoDisparo = 1},
    Disparo{posicaoDisparo = (1,2),direcaoDisparo = Este,tipoDisparo = Dinamite,tempoDisparo = Just 3, donoDisparo = 0},
    Disparo{posicaoDisparo = (0,2),direcaoDisparo = Sudoeste,tipoDisparo = Dinamite,tempoDisparo = Just 2, donoDisparo = 1},
    Barril{posicaoBarril=(2,0),explodeBarril = False},Barril{posicaoBarril =(2,2),explodeBarril = False}],
                minhocasEstado = [m1, m4] ,
                mapaEstado = [[Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar],[Terra,Terra,Terra,Agua,Agua],[Pedra,Pedra,Pedra,Agua,Agua]]}
estado2 :: Estado 
estado2 = Estado {objetosEstado = 
    [Disparo{posicaoDisparo = (3,2),direcaoDisparo = Sul,tipoDisparo = Bazuca,tempoDisparo = Nothing, donoDisparo = 1},
    Disparo{posicaoDisparo = (1,2),direcaoDisparo = Norte,tipoDisparo = Dinamite,tempoDisparo = Just 1, donoDisparo = 0},
    Disparo{posicaoDisparo = (3,3),direcaoDisparo = Sul,tipoDisparo = Dinamite,tempoDisparo = Just 1, donoDisparo = 1},
    Barril{posicaoBarril=(2,0),explodeBarril = False},Barril{posicaoBarril =(3,4),explodeBarril = True}],
                minhocasEstado = [m1, m4] ,
                mapaEstado = [[Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar],[Terra,Terra,Terra,Agua,Agua],[Pedra,Pedra,Pedra,Agua,Agua]]}
estado3 :: Estado 
estado3 = Estado {objetosEstado = 
    [Disparo{posicaoDisparo = (4,4),direcaoDisparo = Sul,tipoDisparo = Mina,tempoDisparo = Nothing, donoDisparo = 1},
    Disparo{posicaoDisparo = (4,3),direcaoDisparo = Norte,tipoDisparo = Mina,tempoDisparo = Just 1, donoDisparo = 0},
    Disparo{posicaoDisparo = (1,4),direcaoDisparo = Nordeste,tipoDisparo = Dinamite,tempoDisparo = Just 1, donoDisparo = 1},
    Barril{posicaoBarril=(2,0),explodeBarril = False},Barril{posicaoBarril =(3,4),explodeBarril = False}],
                minhocasEstado = [m1, m4] ,
                mapaEstado = [[Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar],[Terra,Terra,Terra,Agua,Agua],[Pedra,Pedra,Pedra,Agua,Agua]]}
estado4 :: Estado
estado4 = Estado {objetosEstado = 
    [Disparo{posicaoDisparo = (3,4),direcaoDisparo = Norte,tipoDisparo = Dinamite,tempoDisparo = Just 0, donoDisparo = 0}],
                minhocasEstado = [ Minhoca {posicaoMinhoca = Just (3,1), vidaMinhoca = Viva 10, jetpackMinhoca = 1, 
        escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 1}] ,
                mapaEstado = [[Ar,Ar,Ar,Ar,Ar],
                             [Ar,Ar,Ar,Ar,Ar],
                             [Ar,Ar,Ar,Ar,Ar],
                             [Ar,Ar,Terra,Agua,Agua],
                             [Pedra,Pedra,Pedra,Agua,Agua]]}
-- | Definir aqui os testes do grupo para a Tarefa 3

testesTarefa3 :: [Estado]
testesTarefa3 = [Estado {mapaEstado = [[Ar,Ar,Ar],[Ar,Ar,Ar],[Pedra,Pedra,Pedra]], 
    objetosEstado = [Disparo {posicaoDisparo = (1,2), direcaoDisparo = Norte, 
                tipoDisparo = Mina, tempoDisparo = Nothing, donoDisparo = 0}], 
    minhocasEstado = [Minhoca {posicaoMinhoca = Just (1,2), vidaMinhoca = Viva 100, 
        jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, 
        dinamiteMinhoca = 1},Minhoca {posicaoMinhoca = Just (0,0), vidaMinhoca = Viva 100, 
        jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, 
        dinamiteMinhoca = 1}]}]
-- testesTarefa3 = [Estado {mapaEstado = [[Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar],[Ar,Terra,Ar,Ar,Ar],[Terra,Terra,Terra,Ar,Ar],[Pedra,Pedra,Pedra,Ar,Agua]], objetosEstado = [], minhocasEstado = [Minhoca {posicaoMinhoca = Just (2,4), vidaMinhoca = Viva 0, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 62},Minhoca {posicaoMinhoca = Just (3,4), vidaMinhoca = Viva 0, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 62}]},Estado {mapaEstado = [[Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar],[Terra,Terra,Terra,Agua,Agua],[Pedra,Pedra,Pedra,Agua,Agua]], objetosEstado = [Disparo {posicaoDisparo = (1,0), direcaoDisparo = Nordeste, tipoDisparo = Mina, tempoDisparo = Nothing, donoDisparo = 1},Disparo {posicaoDisparo = (1,3), direcaoDisparo = Nordeste, tipoDisparo = Mina, tempoDisparo = Nothing, donoDisparo = 0}], minhocasEstado = [Minhoca {posicaoMinhoca = Just (1,1), vidaMinhoca = Viva 100, jetpackMinhoca = 10, escavadoraMinhoca = 10, bazucaMinhoca = 10, minaMinhoca = 10, dinamiteMinhoca = 10},Minhoca {posicaoMinhoca = Just (2,3), vidaMinhoca = Viva 1, jetpackMinhoca = 10, escavadoraMinhoca = 10, bazucaMinhoca = 10, minaMinhoca = 10, dinamiteMinhoca = 10}]},Estado {mapaEstado = [[Terra,Terra,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Terra,Terra,Pedra,Pedra,Pedra,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Terra,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Pedra,Terra,Ar,Ar,Ar,Ar,Ar],[Terra,Terra,Terra,Terra,Terra,Terra,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar]], objetosEstado = [Disparo {posicaoDisparo = (2,1), direcaoDisparo = Este, tipoDisparo = Bazuca, tempoDisparo = Nothing, donoDisparo = 0},Barril {posicaoBarril = (2,2), explodeBarril = True},Barril {posicaoBarril = (2,3), explodeBarril = False}], minhocasEstado = [Minhoca {posicaoMinhoca = Just (3,2), vidaMinhoca = Viva 20, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 1}]},Estado {mapaEstado = [[Terra,Terra],[Terra,Ar]], objetosEstado = [Disparo {posicaoDisparo = (1,0), direcaoDisparo = Oeste, tipoDisparo = Bazuca, tempoDisparo = Nothing, donoDisparo = 0}], minhocasEstado = [Minhoca {posicaoMinhoca = Nothing, vidaMinhoca = Morta, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 1}]},Estado {mapaEstado = [[Ar,Ar],[Ar,Ar]], objetosEstado = [Disparo {posicaoDisparo = (0,0), direcaoDisparo = Noroeste, tipoDisparo = Dinamite, tempoDisparo = Just 3, donoDisparo = 0}], minhocasEstado = [Minhoca {posicaoMinhoca = Nothing, vidaMinhoca = Morta, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 1}]},Estado {mapaEstado = [[Ar,Ar],[Ar,Ar]], objetosEstado = [Disparo {posicaoDisparo = (1,0), direcaoDisparo = Norte, tipoDisparo = Mina, tempoDisparo = Nothing, donoDisparo = 0}], minhocasEstado = [Minhoca {posicaoMinhoca = Nothing, vidaMinhoca = Morta, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 1}]},Estado {mapaEstado = [[Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar],[Ar,Pedra,Pedra,Ar],[Terra,Terra,Terra,Terra]], objetosEstado = [Disparo {posicaoDisparo = (1,1), direcaoDisparo = Norte, tipoDisparo = Mina, tempoDisparo = Nothing, donoDisparo = 0}], minhocasEstado = [Minhoca {posicaoMinhoca = Just (0,1), vidaMinhoca = Viva 100, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 1},Minhoca {posicaoMinhoca = Just (1,2), vidaMinhoca = Viva 100, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 1}]},Estado {mapaEstado = [[Ar,Ar,Ar],[Ar,Ar,Ar],[Pedra,Pedra,Pedra]], objetosEstado = [Disparo {posicaoDisparo = (1,2), direcaoDisparo = Norte, tipoDisparo = Mina, tempoDisparo = Nothing, donoDisparo = 0}], minhocasEstado = [Minhoca {posicaoMinhoca = Just (1,2), vidaMinhoca = Viva 100, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 1},Minhoca {posicaoMinhoca = Just (0,0), vidaMinhoca = Viva 100, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 1}]},Estado {mapaEstado = [[Ar,Ar,Ar],[Ar,Ar,Ar],[Ar,Ar,Ar],[Pedra,Pedra,Pedra]], objetosEstado = [Disparo {posicaoDisparo = (2,2), direcaoDisparo = Norte, tipoDisparo = Mina, tempoDisparo = Nothing, donoDisparo = 0}], minhocasEstado = [Minhoca {posicaoMinhoca = Just (2,1), vidaMinhoca = Viva 50, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 1},Minhoca {posicaoMinhoca = Just (0,0), vidaMinhoca = Viva 90, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 1}]},Estado {mapaEstado = [[Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar],[Terra,Terra,Terra,Terra],[Pedra,Pedra,Pedra,Pedra]], objetosEstado = [Disparo {posicaoDisparo = (1,2), direcaoDisparo = Este, tipoDisparo = Bazuca, tempoDisparo = Nothing, donoDisparo = 0},Barril {posicaoBarril = (1,2), explodeBarril = False}], minhocasEstado = [Minhoca {posicaoMinhoca = Just (1,0), vidaMinhoca = Viva 100, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 1}]},Estado {mapaEstado = [[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra],[Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra]], objetosEstado = [], minhocasEstado = [Minhoca {posicaoMinhoca = Just (6,2), vidaMinhoca = Viva 100, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 1}]},Estado {mapaEstado = [[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Terra,Terra,Terra,Agua,Terra,Terra,Terra,Terra,Terra,Terra],[Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra]], objetosEstado = [], minhocasEstado = [Minhoca {posicaoMinhoca = Just (7,3), vidaMinhoca = Viva 100, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 1}]},Estado {mapaEstado = [[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra],[Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra]], objetosEstado = [], minhocasEstado = [Minhoca {posicaoMinhoca = Just (0,5), vidaMinhoca = Viva 100, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 1}]},Estado {mapaEstado = [[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Pedra,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra],[Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra]], objetosEstado = [], minhocasEstado = [Minhoca {posicaoMinhoca = Just (0,5), vidaMinhoca = Viva 100, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 1}]},Estado {mapaEstado = [[Ar]], objetosEstado = [], minhocasEstado = [Minhoca {posicaoMinhoca = Just (0,0), vidaMinhoca = Viva 100, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 1}]},Estado {mapaEstado = [[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra],[Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra]], objetosEstado = [Barril {posicaoBarril = (6,2), explodeBarril = False}], minhocasEstado = []},Estado {mapaEstado = [[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra],[Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra]], objetosEstado = [Barril {posicaoBarril = (7,2), explodeBarril = False}], minhocasEstado = []},Estado {mapaEstado = [[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra],[Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra]], objetosEstado = [Disparo {posicaoDisparo = (6,2), direcaoDisparo = Nordeste, tipoDisparo = Bazuca, tempoDisparo = Nothing, donoDisparo = 0}], minhocasEstado = [Minhoca {posicaoMinhoca = Just (5,3), vidaMinhoca = Viva 100, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 1}]},Estado {mapaEstado = [[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra],[Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra]], objetosEstado = [Disparo {posicaoDisparo = (6,2), direcaoDisparo = Nordeste, tipoDisparo = Bazuca, tempoDisparo = Nothing, donoDisparo = 0}], minhocasEstado = [Minhoca {posicaoMinhoca = Just (4,3), vidaMinhoca = Viva 100, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 1}]},Estado {mapaEstado = [[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra],[Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra]], objetosEstado = [Disparo {posicaoDisparo = (0,9), direcaoDisparo = Este, tipoDisparo = Bazuca, tempoDisparo = Nothing, donoDisparo = 0}], minhocasEstado = [Minhoca {posicaoMinhoca = Just (7,3), vidaMinhoca = Viva 100, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 1}]},Estado {mapaEstado = [[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra],[Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra]], objetosEstado = [Disparo {posicaoDisparo = (7,2), direcaoDisparo = Este, tipoDisparo = Mina, tempoDisparo = Just 3, donoDisparo = 0}], minhocasEstado = []},Estado {mapaEstado = [[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra],[Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra]], objetosEstado = [Disparo {posicaoDisparo = (4,2), direcaoDisparo = Norte, tipoDisparo = Dinamite, tempoDisparo = Just 3, donoDisparo = 0}], minhocasEstado = []},Estado {mapaEstado = [[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra],[Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra]], objetosEstado = [Disparo {posicaoDisparo = (4,2), direcaoDisparo = Sul, tipoDisparo = Dinamite, tempoDisparo = Just 3, donoDisparo = 0}], minhocasEstado = []},Estado {mapaEstado = [[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra],[Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra]], objetosEstado = [Disparo {posicaoDisparo = (4,2), direcaoDisparo = Este, tipoDisparo = Dinamite, tempoDisparo = Just 3, donoDisparo = 0}], minhocasEstado = []},Estado {mapaEstado = [[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra],[Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra]], objetosEstado = [Disparo {posicaoDisparo = (4,2), direcaoDisparo = Nordeste, tipoDisparo = Dinamite, tempoDisparo = Just 3, donoDisparo = 0}], minhocasEstado = []},Estado {mapaEstado = [[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra],[Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra]], objetosEstado = [Disparo {posicaoDisparo = (4,2), direcaoDisparo = Sudeste, tipoDisparo = Dinamite, tempoDisparo = Just 3, donoDisparo = 0}], minhocasEstado = []},Estado {mapaEstado = [[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra],[Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra]], objetosEstado = [Disparo {posicaoDisparo = (4,2), direcaoDisparo = Oeste, tipoDisparo = Dinamite, tempoDisparo = Just 3, donoDisparo = 0}], minhocasEstado = []},Estado {mapaEstado = [[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra],[Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra]], objetosEstado = [Disparo {posicaoDisparo = (4,2), direcaoDisparo = Noroeste, tipoDisparo = Dinamite, tempoDisparo = Just 3, donoDisparo = 0}], minhocasEstado = []},Estado {mapaEstado = [[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra],[Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra]], objetosEstado = [Disparo {posicaoDisparo = (4,2), direcaoDisparo = Sudoeste, tipoDisparo = Dinamite, tempoDisparo = Just 3, donoDisparo = 0}], minhocasEstado = []},Estado {mapaEstado = [[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Terra,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra],[Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra]], objetosEstado = [Disparo {posicaoDisparo = (2,2), direcaoDisparo = Este, tipoDisparo = Dinamite, tempoDisparo = Just 3, donoDisparo = 0}], minhocasEstado = []},Estado {mapaEstado = [[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra],[Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra]], objetosEstado = [Disparo {posicaoDisparo = (6,2), direcaoDisparo = Norte, tipoDisparo = Dinamite, tempoDisparo = Just 0, donoDisparo = 0}], minhocasEstado = [Minhoca {posicaoMinhoca = Just (7,2), vidaMinhoca = Viva 100, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 1}]},Estado {mapaEstado = [[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra],[Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra]], objetosEstado = [Disparo {posicaoDisparo = (6,2), direcaoDisparo = Norte, tipoDisparo = Mina, tempoDisparo = Just 0, donoDisparo = 0}], minhocasEstado = [Minhoca {posicaoMinhoca = Just (6,2), vidaMinhoca = Viva 100, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 1}]},Estado {mapaEstado = [[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra],[Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra]], objetosEstado = [Barril {posicaoBarril = (6,2), explodeBarril = True}], minhocasEstado = [Minhoca {posicaoMinhoca = Just (6,2), vidaMinhoca = Viva 100, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 1}]},Estado {mapaEstado = [[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra],[Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra]], objetosEstado = [Disparo {posicaoDisparo = (7,9), direcaoDisparo = Este, tipoDisparo = Mina, tempoDisparo = Just 4, donoDisparo = 0}], minhocasEstado = []},Estado {mapaEstado = [[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Terra,Terra,Terra,Agua,Terra,Terra,Terra,Terra,Terra,Terra],[Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra]], objetosEstado = [], minhocasEstado = [Minhoca {posicaoMinhoca = Just (7,3), vidaMinhoca = Morta, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 1}]},Estado {mapaEstado = [[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Terra,Terra,Terra,Agua,Terra,Terra,Terra,Terra,Terra,Terra],[Pedra,Pedra,Pedra,Agua,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra]], objetosEstado = [], minhocasEstado = [Minhoca {posicaoMinhoca = Just (8,3), vidaMinhoca = Morta, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 1}]}]

{- testesTarefa3 :: [Estado]
testesTarefa3 = [estadosArabes,estadosUnidos1,estadoReal,
                mapaInvalido,soMinhocas,soObjetos,estado7,
                estadoBazuca,estadoMina,estadoMina2,estadoMina3,
                estadoNovo,estadoNovo2,estadoTeste,estadoTeste2,estadoTeste3,
                estadoTeste4,estadoTeste5,estadoTeste7,estadoTeste8,
                estadoTeste10,estadoTeste11,estado12,estado13,estado1,estado2,
                estado3,estado4] -}


dataTarefa3 :: IO TaskData
dataTarefa3 = do
    let ins = [testesTarefa3 !! 7]
    outs <- mapM (\(i,estado) -> do
        print estado
        result <- (runTest . avancaEstado) estado
        print i
        return result) (zip [0..] ins)
    return $ T3 ins outs

main :: IO ()
main = runFeedback =<< dataTarefa3