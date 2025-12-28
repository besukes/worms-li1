{-|
Module      : Labs2025_1
Description : Tipos de dados do jogo.

Módulo com os tipos de dados que vão ser utilizados para modelar as tarefas do trabalho prático de LI1\/LP1 em 2025\/26.
-}

-- | 
module Labs2025_1
    ( module Labs2025_1
    , module Tarefa0_geral
    ) where

import Tarefa0_geral

data EstadoJogo = Estado{mapaEstado::MapaJogo,
                        objetosEstado :: [Objetos],
                        minhocasEstado:: [Minhocas]
                        }
            deriving (Eq,Ord,Show,Read)
type MapaJogo = Matriz Terrenos
data Terrenos =  Ar
                | Agua
                | Terra
                | Pedra
                | Musgo
                | Lava
                | Neve 
                | Explosao
            deriving (Eq,Ord,Show,Read,Enum) 
data Minhocas = Minhoca {posicaoMinhoca :: Maybe Posicao
                             -- | O estado de saúde da minhoca.
                        , vidaMinhoca :: VidaMinhocas
                            -- | Munições de @Jetpack@.
                        , jetpackMinhoca :: Int
                            -- | Munições de @Escavadora@.
                        , escavadoraMinhoca :: Int
                            -- | Munições de @Bazuca@.
                        , bazucaMinhoca :: Int
                            -- | Munições de @Mina@.
                        , minaMinhoca :: Int
                            -- | Munições de @Dinamite@.
                        , dinamiteMinhoca :: Int
                            -- | Munições de @Laser@.
                        , laserMinhoca :: Int
                            -- | Quantidade de @Poções de Vida@.
                        , pocaoMinhoca :: Int
                            -- | Munições de @NUKE@.
                        , nuke :: Int
                            -- | Indica para qual direção (Esquerda ou Direita) a minhoca está a olhar
                        ,direcaoMinhoca :: Direcao
                            -- | Indica se a minhoca está ou não a arder
                        ,minhocaQueimada :: ArdeMinhoca
                        }
                deriving (Eq,Ord,Show,Read)

data ArdeMinhoca = NaoArde | Arde Int
            deriving (Eq,Ord,Show,Read)

data VidaMinhocas = Viva Int | Morta
                deriving (Eq,Ord,Show,Read)
                
data Objetos = Barril {posicaoBarril :: Posicao
                        ,explodeBarril :: Bool
                      }
               | Drop {posicaoDrop ::Posicao,
                       armaDrop1 :: TipoArma,
                       armaDrop2 :: TipoArma,
                       municaoDrop1 :: Int,
                       municaoDrop2 :: Int,
                       explodeDrop :: Bool}
               | Disparo
                    -- | A posição do disparo no mapa.
                { posicaoDisparo :: Posicao
                    -- | A direção do disparo.
                , direcaoDisparo :: Direcao
                    -- | O tipo de arma do disparo.
                , tipoDisparo :: TipoArma
                    -- | O tempo até o disparo explodir. Opcional porque nem todos os disparos de todas as armas têm um tempo pré-definido para explodir.
                , tempoDisparo :: Maybe Ticks
                    -- | A minhoca que efetuou o disparo.
                , donoDisparo :: NumMinhoca
                }
                    deriving (Eq,Ord,Show,Read)
type Ticks = Int
data TipoArma = Jetpack | Escavadora | Bazuca | Mina | Dinamite | Laser | Nuke | Pocao
             deriving (Eq,Ord,Show,Read,Enum)
type NumMinhoca = Int
type NumObjeto = Int

data Jogadas
    -- | Disparar uma arma numa dada direção.
    = Dispara TipoArma Direcao
    -- | Mover-se numa dada direção.
    | Move Direcao
    deriving (Eq,Ord,Show,Read)

