module Main where

import Labs2025
import Tarefa2
import Magic

-- | Definir aqui os testes do grupo para a Tarefa 2
m1 :: Minhoca
m1 = Minhoca{posicaoMinhoca = Just (1,1),
 vidaMinhoca = Viva 100 ,
  jetpackMinhoca = 10 , 
  bazucaMinhoca = 10 ,
   escavadoraMinhoca = 10,
    minaMinhoca = 10,
     dinamiteMinhoca = 10}      
m2 :: Minhoca
m2 = Minhoca{posicaoMinhoca = Just (3,2),
 vidaMinhoca = Viva 1,
  jetpackMinhoca = 10 , 
  bazucaMinhoca = 10 ,
   escavadoraMinhoca = 10,
    minaMinhoca = 10,
     dinamiteMinhoca = 10}
m3 :: Minhoca
m3 = Minhoca{posicaoMinhoca = Just (0,0),
 vidaMinhoca = Viva 1,
  jetpackMinhoca = 10 , 
  bazucaMinhoca = 10 ,
   escavadoraMinhoca = 10,
    minaMinhoca = 10,
     dinamiteMinhoca = 10}
m4 :: Minhoca
m4 = Minhoca{posicaoMinhoca = Just (2,1),
 vidaMinhoca = Viva 1,
  jetpackMinhoca = 10 , 
  bazucaMinhoca = 10 ,
   escavadoraMinhoca = 10,
    minaMinhoca = 10,
     dinamiteMinhoca = 10}
m5 :: Minhoca
m5 = Minhoca{posicaoMinhoca = Just (2,4),
 vidaMinhoca = Viva 1,
  jetpackMinhoca = 10 , 
  bazucaMinhoca = 10 ,
   escavadoraMinhoca = 10,
    minaMinhoca = 10,
     dinamiteMinhoca = 10}
m6 :: Minhoca
m6 = Minhoca{posicaoMinhoca = Just (3,3),
 vidaMinhoca = Morta,
  jetpackMinhoca = 10 , 
  bazucaMinhoca = 10 ,
   escavadoraMinhoca = 10,
    minaMinhoca = 10,
     dinamiteMinhoca = 10}
m7 :: Minhoca
m7 = Minhoca{posicaoMinhoca = Just (0,0),
 vidaMinhoca = Viva 0,
  jetpackMinhoca = 0 , 
  bazucaMinhoca = 10 ,
   escavadoraMinhoca = 10,
    minaMinhoca = 10,
     dinamiteMinhoca = 10}
m8 :: Minhoca
m8 = Minhoca{posicaoMinhoca = Just (1,0),
 vidaMinhoca = Viva 0,
  jetpackMinhoca = 0 , 
  bazucaMinhoca = 10 ,
   escavadoraMinhoca = 10,
    minaMinhoca = 10,
     dinamiteMinhoca = 10}
estadoReal :: Estado
estadoReal =Estado {objetosEstado = 
    [Disparo{posicaoDisparo = (4,0),direcaoDisparo = Norte,tipoDisparo = Bazuca,tempoDisparo = Nothing, donoDisparo = 1},
    Barril{posicaoBarril=(2,0),explodeBarril = False},Barril{posicaoBarril =(2,2),explodeBarril = False}] ,
            minhocasEstado = [m1,m2] ,
            mapaEstado = [[Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar],[Terra,Terra,Ar,Agua,Agua],[Pedra,Pedra,Pedra,Agua,Agua]]}
estado2 :: Estado
estado2 =Estado {objetosEstado = 
    [Barril{posicaoBarril=(3,4),explodeBarril = False},Barril{posicaoBarril =(4,4),explodeBarril = False}] ,
            minhocasEstado = [m1,m2] ,
            mapaEstado = [[Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar],[Terra,Pedra,Ar,Ar,Ar],[Terra,Terra,Ar,Agua,Agua],[Pedra,Pedra,Pedra,Agua,Agua]]}
estado4 :: Estado 
estado4 = Estado {objetosEstado = 
    [Disparo{posicaoDisparo = (4,0),direcaoDisparo = Norte,tipoDisparo = Bazuca,tempoDisparo = Nothing, donoDisparo = 1},
    Barril{posicaoBarril=(2,0),explodeBarril = False},Barril{posicaoBarril =(2,2),explodeBarril = False}] ,
            minhocasEstado = [m3,m2] ,
            mapaEstado = [[Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar],[Terra,Terra,Ar,Agua,Agua],[Pedra,Pedra,Pedra,Agua,Agua]]}
estado5 :: Estado
estado5 = Estado {objetosEstado = 
            [Barril{posicaoBarril=(2,0),explodeBarril = False},Barril{posicaoBarril =(4,4),explodeBarril = False}] ,
            minhocasEstado = [m4,m2] ,
            mapaEstado = [[Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar],[Terra,Terra,Ar,Agua,Agua],[Pedra,Pedra,Pedra,Agua,Agua]]}
estado6 :: Estado
estado6 = Estado {objetosEstado = 
            [Barril{posicaoBarril=(2,0),explodeBarril = False},Barril{posicaoBarril =(4,4),explodeBarril = False}] ,
            minhocasEstado = [] ,
            mapaEstado = [[Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar],[Terra,Terra,Ar,Agua,Agua],[Pedra,Pedra,Pedra,Agua,Agua]]}
estado7 :: Estado
estado7 = Estado {objetosEstado = 
            [Barril{posicaoBarril=(2,0),explodeBarril = False},Barril{posicaoBarril =(4,4),explodeBarril = False}] ,
            minhocasEstado = [m5,m2] ,
            mapaEstado = [[Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar],[Terra,Terra,Ar,Agua,Agua],[Pedra,Pedra,Pedra,Agua,Agua]]}
estado8 :: Estado
estado8 = Estado {objetosEstado = 
            [Barril{posicaoBarril =(4,4),explodeBarril = False}] ,
            minhocasEstado = [m3] ,
            mapaEstado = [[Ar,Ar,Ar,Ar,Ar],[Terra,Ar,Ar,Ar,Ar],[Terra,Ar,Ar,Ar,Ar],[Terra,Terra,Ar,Agua,Agua],[Pedra,Pedra,Pedra,Agua,Agua]]}
estado9 :: Estado
estado9 = Estado {objetosEstado = 
            [Barril{posicaoBarril =(3,4),explodeBarril = False}] ,
            minhocasEstado = [m5,m6] ,
            mapaEstado = [[Ar,Ar,Ar,Ar,Ar],[Terra,Ar,Ar,Ar,Ar],[Terra,Ar,Ar,Ar,Ar],[Terra,Terra,Ar,Agua,Agua],[Pedra,Pedra,Pedra,Agua,Agua]]}
estado10 :: Estado
estado10 = Estado {objetosEstado = [] ,
            minhocasEstado = [m7] ,
            mapaEstado = [[Ar,Ar],[Terra,Terra]]}
estado11 :: Estado
estado11 = Estado {objetosEstado = [] ,
            minhocasEstado = [m8,m7] ,
            mapaEstado = [[Ar,Ar],[Ar,Ar],[Terra,Terra]]}



testesTarefa2 :: [(NumMinhoca,Jogada,Estado)]
testesTarefa2 = [(0,Move Este,Estado {mapaEstado = [[Terra,Terra],[Terra,Terra]], objetosEstado = [], minhocasEstado = [Minhoca {posicaoMinhoca = Nothing, vidaMinhoca = Morta, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 1}]}),(0,Dispara Jetpack Norte,Estado {mapaEstado = [[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra],[Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra]], objetosEstado = [], minhocasEstado = [Minhoca {posicaoMinhoca = Just (7,2), vidaMinhoca = Viva 100, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 1}]}),(0,Dispara Jetpack Nordeste,Estado {mapaEstado = [[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra],[Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra]], objetosEstado = [], minhocasEstado = [Minhoca {posicaoMinhoca = Just (7,2), vidaMinhoca = Viva 100, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 1}]}),(0,Dispara Jetpack Norte,Estado {mapaEstado = [[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra],[Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra]], objetosEstado = [], minhocasEstado = [Minhoca {posicaoMinhoca = Just (4,2), vidaMinhoca = Viva 100, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 1}]}),(0,Dispara Jetpack Norte,Estado {mapaEstado = [[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra],[Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra]], objetosEstado = [], minhocasEstado = [Minhoca {posicaoMinhoca = Just (0,2), vidaMinhoca = Viva 100, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 1}]}),(0,Dispara Jetpack Norte,Estado {mapaEstado = [[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Terra,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra],[Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra]], objetosEstado = [], minhocasEstado = [Minhoca {posicaoMinhoca = Just (7,2), vidaMinhoca = Viva 100, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 1}]}),(0,Dispara Bazuca Nordeste,Estado {mapaEstado = [[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra],[Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra]], objetosEstado = [], minhocasEstado = [Minhoca {posicaoMinhoca = Just (7,2), vidaMinhoca = Viva 100, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 1}]}),(0,Dispara Bazuca Norte,Estado {mapaEstado = [[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra],[Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra]], objetosEstado = [], minhocasEstado = [Minhoca {posicaoMinhoca = Just (0,5), vidaMinhoca = Viva 100, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 1}]}),(0,Dispara Escavadora Norte,Estado {mapaEstado = [[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Terra,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra],[Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra]], objetosEstado = [], minhocasEstado = [Minhoca {posicaoMinhoca = Just (7,2), vidaMinhoca = Viva 100, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 1}]}),(0,Dispara Escavadora Sul,Estado {mapaEstado = [[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra],[Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra]], objetosEstado = [], minhocasEstado = [Minhoca {posicaoMinhoca = Just (7,2), vidaMinhoca = Viva 100, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 1}]}),(0,Dispara Escavadora Sudeste,Estado {mapaEstado = [[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra],[Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra]], objetosEstado = [], minhocasEstado = [Minhoca {posicaoMinhoca = Just (7,2), vidaMinhoca = Viva 100, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 1}]}),(0,Dispara Escavadora Norte,Estado {mapaEstado = [[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra],[Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra]], objetosEstado = [], minhocasEstado = [Minhoca {posicaoMinhoca = Just (7,2), vidaMinhoca = Viva 100, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 1},Minhoca {posicaoMinhoca = Just (6,2), vidaMinhoca = Viva 100, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 1}]}),(0,Dispara Escavadora Este,Estado {mapaEstado = [[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra],[Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra]], objetosEstado = [], minhocasEstado = [Minhoca {posicaoMinhoca = Just (7,2), vidaMinhoca = Viva 100, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 1},Minhoca {posicaoMinhoca = Just (7,3), vidaMinhoca = Viva 100, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 1}]}),(0,Dispara Mina Norte,Estado {mapaEstado = [[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra],[Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra]], objetosEstado = [], minhocasEstado = [Minhoca {posicaoMinhoca = Just (7,2), vidaMinhoca = Viva 100, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 1}]}),(0,Dispara Mina Norte,Estado {mapaEstado = [[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra],[Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra]], objetosEstado = [Barril {posicaoBarril = (7,4), explodeBarril = False},Barril {posicaoBarril = (6,2), explodeBarril = False}], minhocasEstado = [Minhoca {posicaoMinhoca = Just (7,2), vidaMinhoca = Viva 100, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 1}]}),(0,Dispara Dinamite Norte,Estado {mapaEstado = [[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra],[Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra]], objetosEstado = [], minhocasEstado = [Minhoca {posicaoMinhoca = Just (7,2), vidaMinhoca = Viva 100, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 1}]}),(0,Dispara Bazuca Nordeste,Estado {mapaEstado = [[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra],[Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra]], objetosEstado = [Disparo {posicaoDisparo = (6,3), direcaoDisparo = Nordeste, tipoDisparo = Bazuca, tempoDisparo = Nothing, donoDisparo = 0}], minhocasEstado = [Minhoca {posicaoMinhoca = Just (7,2), vidaMinhoca = Viva 100, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 1}]}),(0,Dispara Bazuca Nordeste,Estado {mapaEstado = [[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra],[Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra]], objetosEstado = [], minhocasEstado = [Minhoca {posicaoMinhoca = Just (7,2), vidaMinhoca = Morta, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 1}]}),(0,Move Este,Estado {mapaEstado = [[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra],[Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra]], objetosEstado = [], minhocasEstado = [Minhoca {posicaoMinhoca = Just (7,2), vidaMinhoca = Viva 100, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 1}]}),(0,Move Este,Estado {mapaEstado = [[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Agua,Ar,Ar,Ar,Ar,Ar,Ar],[Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra],[Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra]], objetosEstado = [], minhocasEstado = [Minhoca {posicaoMinhoca = Just (7,2), vidaMinhoca = Viva 100, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 1}]}),(0,Move Norte,Estado {mapaEstado = [[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Terra,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra],[Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra]], objetosEstado = [], minhocasEstado = [Minhoca {posicaoMinhoca = Just (0,5), vidaMinhoca = Viva 100, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 1}]}),(0,Move Norte,Estado {mapaEstado = [[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra],[Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra]], objetosEstado = [], minhocasEstado = [Minhoca {posicaoMinhoca = Just (5,5), vidaMinhoca = Viva 100, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 1}]}),(0,Move Este,Estado {mapaEstado = [[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Terra,Ar,Ar,Ar,Ar,Ar,Ar],[Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra],[Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra]], objetosEstado = [], minhocasEstado = [Minhoca {posicaoMinhoca = Just (7,2), vidaMinhoca = Viva 100, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 1}]}),(0,Move Este,Estado {mapaEstado = [[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra],[Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra]], objetosEstado = [], minhocasEstado = [Minhoca {posicaoMinhoca = Just (7,2), vidaMinhoca = Viva 100, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 1},Minhoca {posicaoMinhoca = Just (7,3), vidaMinhoca = Viva 100, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 1}]}),(0,Dispara Bazuca Norte,Estado {mapaEstado = [[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra],[Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra]], objetosEstado = [], minhocasEstado = [Minhoca {posicaoMinhoca = Just (7,2), vidaMinhoca = Viva 100, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 0, minaMinhoca = 1, dinamiteMinhoca = 1}]}),(3,Dispara Bazuca Norte,Estado {mapaEstado = [[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra],[Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra]], objetosEstado = [], minhocasEstado = [Minhoca {posicaoMinhoca = Just (7,2), vidaMinhoca = Viva 100, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 1}]}),(0,Dispara Escavadora Norte,Estado {mapaEstado = [[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Agua,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra],[Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra]], objetosEstado = [], minhocasEstado = [Minhoca {posicaoMinhoca = Just (7,2), vidaMinhoca = Viva 100, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 1}]}),(0,Dispara Escavadora Norte,Estado {mapaEstado = [[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra],[Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra]], objetosEstado = [], minhocasEstado = [Minhoca {posicaoMinhoca = Just (0,5), vidaMinhoca = Viva 100, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 1}]}),(0,Dispara Mina Norte,Estado {mapaEstado = [[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra],[Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra]], objetosEstado = [], minhocasEstado = [Minhoca {posicaoMinhoca = Just (7,2), vidaMinhoca = Viva 100, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 1},Minhoca {posicaoMinhoca = Just (6,2), vidaMinhoca = Viva 100, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 1}]}),(0,Dispara Dinamite Norte,Estado {mapaEstado = [[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra],[Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra]], objetosEstado = [], minhocasEstado = [Minhoca {posicaoMinhoca = Just (7,2), vidaMinhoca = Viva 100, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 1},Minhoca {posicaoMinhoca = Just (6,2), vidaMinhoca = Viva 100, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 1}]}),(0,Move Este,Estado {mapaEstado = [[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra],[Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra]], objetosEstado = [Barril {posicaoBarril = (7,3), explodeBarril = False}], minhocasEstado = [Minhoca {posicaoMinhoca = Just (7,2), vidaMinhoca = Viva 100, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 1}]}),(0,Move Este,Estado {mapaEstado = [[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra],[Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra]], objetosEstado = [Disparo {posicaoDisparo = (7,3), direcaoDisparo = Norte, tipoDisparo = Bazuca, tempoDisparo = Nothing, donoDisparo = 1}], minhocasEstado = [Minhoca {posicaoMinhoca = Just (7,2), vidaMinhoca = Viva 100, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 1}]}),(0,Dispara Bazuca Norte,Estado {mapaEstado = [[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra],[Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra]], objetosEstado = [Disparo {posicaoDisparo = (6,2), direcaoDisparo = Norte, tipoDisparo = Bazuca, tempoDisparo = Nothing, donoDisparo = 0}], minhocasEstado = [Minhoca {posicaoMinhoca = Just (7,2), vidaMinhoca = Viva 100, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 1}]}),(0,Move Oeste,Estado {mapaEstado = [[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra],[Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra]], objetosEstado = [], minhocasEstado = [Minhoca {posicaoMinhoca = Just (7,0), vidaMinhoca = Viva 100, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 1}]}),(0,Dispara Bazuca Norte,Estado {mapaEstado = [[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Terra,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra],[Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra]], objetosEstado = [], minhocasEstado = [Minhoca {posicaoMinhoca = Just (7,2), vidaMinhoca = Viva 100, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 1}]}),(0,Move Este,Estado {mapaEstado = [[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar],[Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra],[Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra]], objetosEstado = [], minhocasEstado = [Minhoca {posicaoMinhoca = Just (7,2), vidaMinhoca = Morta, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 1}]})]

-- | Definir aqui os testes do grupo para a Tarefa 2
{- testesTarefa2 :: [(NumMinhoca,Jogada,Estado)]
testesTarefa2 = [(0,Dispara Bazuca Norte,estadoReal),(1,Dispara Bazuca Sul,estado4),
    (1,Dispara Jetpack Este ,estadoReal),(1,Dispara Mina Norte,estadoReal),
    (1,Dispara Dinamite Sudeste,estadoReal),(1,Dispara Jetpack Nordeste,estado2),
    (3,Dispara Escavadora Oeste,estadoReal),(0,Dispara Jetpack Norte,estado4),
    (0,Dispara Escavadora Sudoeste,estadoReal),(0,Dispara Escavadora Oeste,estado5),
    (0,Dispara Bazuca Norte,estado4),(0,Dispara Escavadora Sul,estado5),(1,Dispara Escavadora Este,estado5),
    (0,Dispara Mina Oeste,estado4),(0,Dispara Mina Este,estado4),(0,Dispara Dinamite Oeste,estado4),(0,Dispara Bazuca Este,estado6),
    (0,Dispara Jetpack Sul,estado5),(1,Dispara Escavadora Sul,estado5),(1,Dispara Escavadora Norte,estado5),
    (0,Dispara Escavadora Este,estado7),(0,Dispara Bazuca Norte,estado4),(1,Dispara Dinamite Norte,estadoReal),
    (0,Dispara Escavadora Norte,estado8),(-1,Dispara Escavadora Norte,estado8),(0,Move Norte,estado8),(1,Move Este,estadoReal),
    (0,Move Norte,estadoReal),(1,Move Sul,estadoReal),(0,Move Sul,estado7),(1,Move Norte,estado7),(1,Move Sudeste,estadoReal),
    (1,Move Norte,estadoReal),(0,Move Este,estado9),(0,Move Oeste,estado9),(1,Move Sudoeste,estado9),
    (0,Dispara Escavadora Este,estado9),(0,Move Nordeste,estado6),(1,Dispara Bazuca Norte,estado9),(0,Dispara Jetpack Este,estado10),
    (3,Move Norte,estado10),(1,Move Este,estado11)] -}

dataTarefa2 :: IO TaskData
dataTarefa2 = do
    let ins = testesTarefa2
    outs <- mapM (\(i,j,e) -> runTest $ efetuaJogada i j e) ins
    return $ T2 ins outs

main :: IO ()
main = runFeedback =<< dataTarefa2
