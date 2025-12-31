{-|
Module      : Labs2025_1
Description : Tipos de dados do jogo.

Módulo com os tipos de dados utilizados para o jogo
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
-- | Um tipo de terreno no mapa
data Terrenos =  -- | Terreno vazio.
                Ar
                -- | Terreno que afoga minhocas.
                | Agua
                -- | Terreno Opaco e destrutível.
                | Terra
                -- | Terreno Opaco e indestrutível.
                | Pedra
                -- | Terreno Opaco que prende as minhocas (caso for destrúido transforma se em terra).
                | Musgo
                -- | Terreno que queima as minhocas.
                | Lava
                -- | Terreno Opaco e destrutível, serve apenas para decoração mas poderia ser uma forma de apagar o fogo caso uma minhoca estivesse a arder
                | Neve 
                -- | Terreno de explosão.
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
-- |
--   -> Guarda o estado da Minhoca , se está ou não a arder na lava
data ArdeMinhoca = NaoArde -- ^ Se não estiver a arder
                | Arde Int -- ^ Se estiver , então tem um Int associado(tempo de 0-3 segundos)
            deriving (Eq,Ord,Show,Read)
-- |

data VidaMinhocas = Viva Int | Morta
                deriving (Eq,Ord,Show,Read)
                
data Objetos = Barril {posicaoBarril :: Posicao
                        ,explodeBarril :: Bool
                      }
               | Drop { -- | A posição do drop no mapa.
                       posicaoDrop ::Posicao,
                        -- | Primeira arma que o Drop tem dentro.
                       armaDrop1 :: TipoArma,
                       -- | Segunda arma que o Drop tem dentro.
                       armaDrop2 :: TipoArma,
                       -- | Munição da primeira arma do Drop.
                       municaoDrop1 :: Int,
                       -- | Munição da segunda arma do Drop.
                       municaoDrop2 :: Int,
                       -- | Bool que verifica se o drop foi atingido por algo ou não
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
-- |
-- -> Diferentes tipos de armas do jogo
data TipoArma = Jetpack -- ^ Faz com que a minhoca possa voar
            | Escavadora -- ^ Destroi terrenos destrutíveis e move-se para esse terreno
            | Bazuca -- ^ Explode e destroi terrenos destrutíveis num raio de 3 unidades
            | Mina -- ^ Explode e destroí terrenos destrutíveis num raio de 2 unidades
            | Dinamite -- ^ Explode e destroí terrenos destrutíveis num raio de 4 unidades
            | Laser -- ^ É capaz de destruir todos os terrenos num só clique e também causa 50 de dano
            | Nuke -- ^ Destroí tudo no Mapa
            | Pocao -- ^ Cura 50 de vida à Minhoca
             deriving (Eq,Ord,Show,Read,Enum)
-- |
type NumMinhoca = Int
type NumObjeto = Int

data Jogadas
    -- | Disparar uma arma numa dada direção.
    = Dispara TipoArma Direcao
    -- | Mover-se numa dada direção.
    | Move Direcao
    deriving (Eq,Ord,Show,Read)

