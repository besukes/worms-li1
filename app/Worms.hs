module Worms where
import Labs2025_1
import Graphics.Gloss (Display,Picture)
import Tarefa3Nova(Danos)
-- | Estado do jogo no Gloss.
data Worms = Worms {estadoWorms :: EstadoJogo,
                    resolucao :: Display,
                    framerate :: Int,
                    imagens :: [Picture],
                    jogador :: Int,
                    tempo :: Float,
                    turno :: Int,
                    -- a tela é para saber se estamos no menu , PVP ou Bots , temos de implementar os bots ASAP --
                    tela :: EstadoTela,
                    -- para saberes a posição do mouse no ecrâ , acho q só uso no hover , para ficar bonito -- (Podemos tirar? se quiseres)
                    posrato :: (Float,Float),
                    jogadasNoTurno :: [Jogadas],
                    listaDanos :: Danos,
                    tipoJogada :: TipoJogada,
                    gifMinhoca :: Int,
                    minhocaJ :: Minhocas,
                    supplyDrop :: Int,
                    randomN :: Int,
                    armaDrop :: Int,
                    volume :: Int,
                    tipoControlos :: TipoControlo,
                    selecaoDesenhar :: TipoSelecao,
                    estadosJogo :: [EstadoJogo],
                    minhocasJogo :: [Minhocas],
                    mapaSelecionado :: Int,
                    numeroMinhocas :: NumMinhoca,
                    teclasAtribuidas :: [([Char],TipoJogada,Bool)],
                    modojogo :: Textojogo,
                    mapaDesbloqueado :: NumMapa,
                    pontosEquipa :: [Pontos],
                    saida :: Bool,
                    botaoPressionado :: Bool,
                    nukeUsada :: (Bool,Int)
                    } 

type Pontos = Int
type NumMapa = Int
data TipoSelecao = T Terrenos | Minhocas
        deriving(Eq,Show)

data Textojogo = PvP | PvE | Teams
        deriving(Eq, Show)

data EstadoTela = MenuInicial | MenuJogo | MenuControlos | MenuCreditos | PVP | Bots | DesenhaMapa | FimJogo | Tteams
        deriving (Eq,Show)

data TipoJogada = AndarJ | BazucaJ | DinamiteJ | MinaJ | LaserJ | NukeJ 
                | JetpackJ | EscavadoraJ | PocaoCura 
        deriving (Eq,Show)
data TipoControlo = TrocarArma | Personalizado
        deriving (Eq,Show)


testado :: Worms -> EstadoJogo
testado (Worms {estadoWorms = estado}) = estado

ilhaFlutuante :: EstadoJogo
ilhaFlutuante = Estado
    { mapaEstado =
        [[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar]
        ,[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar]
        ,[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Agua,Agua,Terra,Terra,Terra,Terra,Terra,Terra]
        ,[Terra,Terra,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Agua,Terra,Terra,Terra,Terra,Terra,Terra,Terra]
        ,[Terra,Terra,Terra,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Agua,Terra,Terra,Terra,Terra,Terra,Terra,Terra]
        ,[Terra,Terra,Ar,Ar,Ar,Ar,Ar,Ar,Terra,Terra,Ar,Ar,Agua,Ar,Terra,Musgo,Musgo,Musgo,Terra,Ar]
        ,[Terra,Terra,Ar,Ar,Ar,Ar,Ar,Terra,Terra,Terra,Ar,Ar,Agua,Ar,Musgo,Musgo,Musgo,Pedra,Ar,Ar]
        ,[Terra,Terra,Ar,Ar,Ar,Ar,Terra,Terra,Terra,Terra,Terra,Ar,Agua,Agua,Ar,Pedra,Pedra,Ar,Ar,Ar]
        ,[Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Ar,Ar,Agua,Ar,Ar,Ar,Ar,Ar,Ar]
        ,[Pedra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Ar,Ar,Agua,Ar,Ar,Ar,Ar,Ar,Ar]
        ,[Pedra,Pedra,Pedra,Terra,Terra,Terra,Terra,Terra,Terra,Pedra,Pedra,Ar,Ar,Agua,Ar,Ar,Ar,Ar,Ar,Ar]
        ,[Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Agua,Agua,Agua,Agua,Agua,Agua,Agua,Agua,Agua]
        ]
    , objetosEstado =
        []
    , minhocasEstado =
        []
    }
mapaVulcao :: EstadoJogo 
mapaVulcao = Estado
    { mapaEstado =
        [[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar]
        ,[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Pedra,Pedra,Ar,Ar,Ar,Ar,Pedra,Pedra,Ar,Ar,Ar,Ar,Ar]
        ,[Ar,Ar,Ar,Ar,Ar,Ar,Pedra,Pedra,Ar,Ar,Ar,Ar,Ar,Pedra,Pedra,Pedra,Ar,Ar,Ar,Ar]
        ,[Ar,Ar,Ar,Ar,Ar,Pedra,Pedra,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Pedra,Pedra,Ar,Ar,Ar,Ar]
        ,[Ar,Ar,Ar,Ar,Pedra,Pedra,Pedra,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Pedra,Pedra,Ar,Ar,Ar]
        ,[Ar,Ar,Ar,Pedra,Pedra,Pedra,Ar,Ar,Ar,Pedra,Ar,Ar,Terra,Terra,Terra,Terra,Pedra,Pedra,Ar,Ar]
        ,[Ar,Ar,Pedra,Pedra,Pedra,Ar,Ar,Pedra,Pedra,Pedra,Ar,Ar,Terra,Terra,Terra,Terra,Pedra,Pedra,Ar,Ar]
        ,[Ar,Ar,Pedra,Pedra,Terra,Terra,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Pedra,Pedra,Ar,Ar,Pedra,Pedra,Ar]
        ,[Ar,Pedra,Terra,Terra,Terra,Terra,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Pedra,Pedra,Pedra]
        ,[Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Lava,Lava,Lava,Lava,Lava,Lava,Lava,Lava,Lava,Lava,Lava,Lava,Pedra]
        ,[Pedra,Pedra,Lava,Lava,Lava,Lava,Lava,Lava,Lava,Lava,Lava,Lava,Lava,Lava,Lava,Lava,Lava,Lava,Lava,Pedra]
        ,[Pedra,Lava,Lava,Lava,Lava,Lava,Lava,Lava,Lava,Lava,Lava,Lava,Lava,Lava,Lava,Lava,Lava,Lava,Lava,Pedra]
        ]
    , objetosEstado =
        []
    , minhocasEstado =
        []
    }
mapaSapo :: EstadoJogo
mapaSapo = Estado
    { mapaEstado =
        [[Ar,Ar,Ar,Ar,Ar,Ar,Terra,Terra,Terra,Ar,Terra,Terra,Terra,Ar,Ar,Ar,Ar,Ar,Ar,Ar]
        ,[Ar,Ar,Ar,Ar,Ar,Ar,Terra,Ar,Terra,Ar,Terra,Ar,Terra,Ar,Ar,Ar,Ar,Ar,Ar,Ar]
        ,[Ar,Ar,Ar,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Ar,Ar,Ar,Ar,Ar,Ar,Ar]
        ,[Ar,Ar,Ar,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar]
        ,[Ar,Terra,Terra,Terra,Terra,Ar,Ar,Ar,Ar,Ar,Ar,Terra,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar]
        ,[Terra,Terra,Terra,Terra,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Terra,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar]
        ,[Terra,Terra,Terra,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Terra,Terra,Ar,Ar,Ar,Ar,Ar,Ar,Ar]
        ,[Terra,Terra,Terra,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Terra,Terra,Terra,Ar,Ar,Pedra,Pedra,Pedra,Pedra]
        ,[Musgo,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Ar,Ar,Pedra,Musgo,Musgo,Pedra]
        ,[Musgo,Musgo,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Agua,Agua,Pedra,Musgo,Musgo,Pedra]
        ,[Musgo,Musgo,Musgo,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Agua,Agua,Agua,Pedra,Pedra,Pedra,Pedra]
        ,[Agua,Agua,Agua,Agua,Agua,Agua,Agua,Agua,Agua,Agua,Agua,Agua,Agua,Agua,Agua,Agua,Agua,Agua,Agua,Agua]
        ]
    , objetosEstado =
        [Barril {posicaoBarril = (5,19), explodeBarril = False}
        ,Barril {posicaoBarril = (6,19), explodeBarril = False}
        ,Barril {posicaoBarril = (1,7), explodeBarril = False}
        ,Barril {posicaoBarril = (1,11), explodeBarril = False}
        ,Barril {posicaoBarril = (6,18), explodeBarril = False}
        ]
    , minhocasEstado =
        []
    }
ilhasFlutuantes2 :: EstadoJogo
ilhasFlutuantes2 = Estado
    { mapaEstado =
        [[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar]
        ,[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar]
        ,[Ar,Ar,Terra,Terra,Terra,Terra,Terra,Terra,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar]
        ,[Ar,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Ar,Ar,Ar,Ar,Terra,Terra,Terra,Terra,Terra,Ar,Ar,Ar]
        ,[Ar,Terra,Terra,Terra,Terra,Pedra,Pedra,Ar,Ar,Ar,Ar,Ar,Terra,Terra,Terra,Terra,Terra,Terra,Ar,Ar]
        ,[Ar,Ar,Pedra,Pedra,Pedra,Pedra,Ar,Ar,Ar,Ar,Ar,Ar,Terra,Terra,Terra,Terra,Terra,Terra,Ar,Ar]
        ,[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Pedra,Pedra,Pedra,Ar,Ar,Ar,Ar]
        ,[Ar,Ar,Ar,Ar,Ar,Ar,Terra,Terra,Terra,Terra,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar]
        ,[Ar,Ar,Ar,Ar,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar]
        ,[Ar,Ar,Ar,Ar,Agua,Agua,Agua,Agua,Agua,Agua,Agua,Agua,Ar,Ar,Ar,Terra,Terra,Terra,Ar,Ar]
        ,[Ar,Ar,Ar,Ar,Agua,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Agua,Ar,Ar,Ar,Pedra,Pedra,Pedra,Ar,Ar]
        ,[Ar,Ar,Ar,Ar,Agua,Ar,Ar,Ar,Ar,Ar,Ar,Agua,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar]
        ]
    , objetosEstado =
        [Barril {posicaoBarril = (8,16), explodeBarril = False}
        ,Barril {posicaoBarril = (1,3), explodeBarril = False}
        ]
    , minhocasEstado =
        []
    }
temploDaRuina :: EstadoJogo
temploDaRuina = Estado
    { mapaEstado =
        [[Ar,Ar,Ar,Terra,Ar,Ar,Ar,Ar,Ar,Musgo,Musgo,Ar,Ar,Ar,Ar,Ar,Terra,Ar,Ar,Ar]
        ,[Ar,Ar,Ar,Terra,Ar,Ar,Ar,Ar,Musgo,Ar,Ar,Musgo,Ar,Ar,Ar,Ar,Terra,Ar,Ar,Ar]
        ,[Agua,Agua,Terra,Terra,Ar,Ar,Ar,Ar,Musgo,Ar,Ar,Musgo,Ar,Ar,Ar,Ar,Terra,Terra,Agua,Agua]
        ,[Agua,Pedra,Pedra,Pedra,Ar,Ar,Ar,Musgo,Musgo,Ar,Ar,Musgo,Musgo,Ar,Ar,Ar,Pedra,Pedra,Pedra,Agua]
        ,[Agua,Ar,Ar,Ar,Ar,Ar,Musgo,Musgo,Ar,Ar,Ar,Ar,Pedra,Pedra,Ar,Ar,Ar,Ar,Ar,Agua]
        ,[Agua,Ar,Ar,Ar,Ar,Pedra,Musgo,Ar,Ar,Terra,Ar,Ar,Ar,Pedra,Pedra,Ar,Ar,Ar,Ar,Agua]
        ,[Agua,Ar,Ar,Ar,Pedra,Pedra,Ar,Ar,Terra,Terra,Ar,Terra,Ar,Ar,Pedra,Pedra,Ar,Ar,Ar,Agua]
        ,[Agua,Ar,Ar,Pedra,Pedra,Ar,Terra,Terra,Terra,Terra,Ar,Terra,Terra,Ar,Ar,Musgo,Musgo,Ar,Ar,Agua]
        ,[Agua,Ar,Pedra,Pedra,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Terra,Terra,Terra,Terra,Terra,Musgo,Musgo,Ar,Agua]
        ,[Agua,Pedra,Pedra,Ar,Ar,Pedra,Pedra,Pedra,Pedra,Pedra,Ar,Ar,Ar,Ar,Ar,Pedra,Ar,Musgo,Pedra,Agua]
        ,[Pedra,Pedra,Ar,Ar,Ar,Ar,Ar,Ar,Terra,Terra,Ar,Ar,Ar,Ar,Terra,Ar,Ar,Ar,Pedra,Pedra]
        ,[Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra]
        ]
    , objetosEstado =
        [Barril {posicaoBarril = (1,17), explodeBarril = False}
        ,Barril {posicaoBarril = (1,2), explodeBarril = False}
        ]
    , minhocasEstado =
        []
    }

mapaHimalaias :: EstadoJogo
mapaHimalaias =Estado
    { mapaEstado =
        [[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar]
        ,[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Neve,Neve,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Neve]
        ,[Neve,Neve,Neve,Neve,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Neve,Neve,Neve,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Neve,Neve,Neve,Ar,Ar,Ar,Ar,Ar,Neve,Neve]
        ,[Pedra,Pedra,Pedra,Pedra,Neve,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Neve,Neve,Neve,Neve,Neve,Ar,Ar,Ar,Ar,Ar,Ar,Pedra,Pedra,Pedra,Pedra,Ar,Ar,Ar,Ar,Pedra,Pedra]
        ,[Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Ar,Ar,Ar,Ar,Ar,Ar,Neve,Pedra,Pedra,Pedra,Neve,Ar,Ar,Ar,Ar,Ar,Ar,Pedra,Pedra,Pedra,Pedra,Pedra,Ar,Ar,Ar,Pedra,Pedra]
        ,[Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Ar,Ar,Ar,Ar,Ar,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Ar,Ar,Ar,Ar,Ar,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Ar,Ar,Ar,Pedra,Pedra]
        ,[Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Ar,Ar,Ar,Ar,Ar,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Ar,Ar,Ar,Ar,Ar,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Ar,Ar,Pedra,Pedra,Pedra]
        ,[Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Ar,Ar,Ar,Ar,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Ar,Ar,Ar,Ar,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Ar,Pedra,Pedra,Pedra]
        ,[Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Ar,Ar,Ar,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Ar,Ar,Ar,Ar,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Ar,Pedra,Pedra,Pedra]
        ,[Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Ar,Ar,Ar,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Ar,Ar,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Ar,Pedra,Pedra,Pedra]
        ,[Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Neve,Neve,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Ar,Neve,Neve,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Ar,Neve,Pedra,Pedra]
        ,[Pedra,Pedra,Pedra,Pedra,Neve,Neve,Neve,Neve,Neve,Neve,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Neve,Neve,Neve,Neve,Pedra,Pedra,Pedra,Pedra,Pedra,Neve,Neve,Neve,Pedra,Pedra]
        ,[Neve,Neve,Neve,Neve,Neve,Neve,Neve,Neve,Neve,Neve,Neve,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Neve,Neve,Neve,Neve,Pedra,Pedra,Pedra,Neve,Neve,Neve,Neve,Neve,Neve]
        ,[Neve,Neve,Neve,Neve,Neve,Neve,Neve,Neve,Neve,Neve,Neve,Neve,Neve,Neve,Neve,Neve,Neve,Neve,Neve,Neve,Neve,Neve,Neve,Neve,Neve,Neve,Neve,Neve,Neve,Neve,Neve,Neve,Neve]
        ,[Agua,Agua,Agua,Agua,Agua,Agua,Agua,Agua,Agua,Agua,Agua,Agua,Agua,Agua,Agua,Agua,Agua,Agua,Agua,Agua,Agua,Agua,Agua,Agua,Agua,Agua,Agua,Agua,Agua,Agua,Agua,Agua,Agua,Agua]
        ,[Agua,Agua,Agua,Agua,Agua,Agua,Agua,Agua,Agua,Agua,Agua,Agua,Agua,Agua,Agua,Agua,Agua,Agua,Agua,Agua,Agua,Agua,Agua,Agua,Agua,Agua,Agua,Agua,Agua,Agua,Agua,Agua,Agua,Agua]]
    , objetosEstado =
        []
    , minhocasEstado =
        []
    }
                       