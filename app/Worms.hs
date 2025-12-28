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
                    estadoDoJogo :: EstadoDecorrer
                    } 
data EstadoDecorrer = Finalizado | ADecorrer
    deriving(Eq,Show)
type Pontos = Int
type NumMapa = Int
data TipoSelecao = Nada | T Terrenos | Minhocas
        deriving(Eq,Show)

data Textojogo = PvP | PvE | Teams
        deriving(Eq, Show)

data EstadoTela = MenuInicial | MenuJogo | MenuControlos | MenuCreditos | PVP | Bots | DesenhaMapa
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
        ,[Terra,Terra,Ar,Ar,Ar,Ar,Ar,Ar,Terra,Terra,Ar,Ar,Agua,Ar,Terra,Terra,Terra,Terra,Terra,Ar]
        ,[Terra,Terra,Ar,Ar,Ar,Ar,Ar,Terra,Terra,Terra,Ar,Ar,Agua,Ar,Terra,Pedra,Pedra,Pedra,Ar,Ar]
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
        ,[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Pedra,Pedra,Ar,Ar,Pedra,Pedra,Pedra,Pedra,Ar,Ar,Ar,Ar,Ar]
        ,[Ar,Ar,Ar,Ar,Ar,Ar,Pedra,Pedra,Ar,Ar,Ar,Ar,Ar,Pedra,Pedra,Pedra,Ar,Ar,Ar,Ar]
        ,[Ar,Ar,Ar,Ar,Ar,Pedra,Pedra,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Pedra,Pedra,Ar,Ar,Ar,Ar]
        ,[Ar,Ar,Ar,Ar,Pedra,Pedra,Pedra,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Pedra,Pedra,Ar,Ar,Ar]
        ,[Ar,Ar,Ar,Pedra,Pedra,Pedra,Ar,Ar,Ar,Ar,Ar,Ar,Terra,Terra,Terra,Terra,Pedra,Pedra,Ar,Ar]
        ,[Ar,Ar,Pedra,Pedra,Pedra,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Terra,Terra,Terra,Terra,Pedra,Pedra,Ar,Ar]
        ,[Ar,Ar,Pedra,Pedra,Terra,Terra,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Terra,Terra,Ar,Ar,Pedra,Pedra,Ar]
        ,[Ar,Pedra,Pedra,Terra,Terra,Terra,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Pedra,Pedra,Pedra]
        ,[Pedra,Pedra,Pedra,Lava,Lava,Lava,Lava,Lava,Lava,Lava,Lava,Lava,Lava,Lava,Lava,Lava,Lava,Lava,Lava,Pedra]
        ,[Pedra,Pedra,Pedra,Lava,Lava,Lava,Lava,Lava,Lava,Lava,Lava,Lava,Lava,Lava,Lava,Lava,Lava,Lava,Lava,Pedra]
        ,[Pedra,Pedra,Pedra,Lava,Lava,Lava,Lava,Lava,Lava,Lava,Lava,Lava,Lava,Lava,Lava,Lava,Lava,Lava,Lava,Pedra]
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
        ,[Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Ar,Ar,Pedra,Terra,Terra,Pedra]
        ,[Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Agua,Agua,Pedra,Terra,Terra,Pedra]
        ,[Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Agua,Agua,Agua,Pedra,Pedra,Pedra,Pedra]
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
        ,[Agua,Ar,Ar,Ar,Ar,Ar,Pedra,Pedra,Ar,Ar,Ar,Ar,Pedra,Pedra,Ar,Ar,Ar,Ar,Ar,Agua]
        ,[Agua,Ar,Ar,Ar,Ar,Pedra,Pedra,Ar,Ar,Terra,Ar,Ar,Ar,Pedra,Pedra,Ar,Ar,Ar,Ar,Agua]
        ,[Agua,Ar,Ar,Ar,Pedra,Pedra,Ar,Ar,Terra,Terra,Ar,Terra,Ar,Ar,Pedra,Pedra,Ar,Ar,Ar,Agua]
        ,[Agua,Ar,Ar,Pedra,Pedra,Ar,Terra,Terra,Terra,Terra,Ar,Terra,Terra,Ar,Ar,Pedra,Pedra,Ar,Ar,Agua]
        ,[Agua,Ar,Pedra,Pedra,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Terra,Terra,Terra,Terra,Terra,Pedra,Pedra,Ar,Agua]
        ,[Agua,Pedra,Pedra,Ar,Ar,Pedra,Pedra,Pedra,Pedra,Pedra,Ar,Ar,Ar,Ar,Ar,Pedra,Ar,Pedra,Pedra,Agua]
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



estadoTeste :: EstadoJogo
estadoTeste = Estado
    { mapaEstado =
        [[Ar,Terra,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Terra,Terra,Ar,Ar,Ar,Ar]
        ,[Terra,Ar,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Ar,Ar]
        ,[Terra,Terra,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Terra,Terra]
        ,[Terra,Terra,Terra,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Terra,Terra,Terra,Terra]
        ,[Ar,Terra,Terra,Terra,Terra,Ar,Ar,Ar,Ar,Ar,Ar,Terra,Terra,Ar,Ar,Terra,Terra,Terra,Pedra,Pedra]
        ,[Ar,Ar,Ar,Ar,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Pedra,Pedra]
        ,[Agua,Agua,Ar,Ar,Ar,Ar,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Ar,Ar,Ar,Pedra,Pedra]
        ,[Pedra,Agua,Agua,Agua,Ar,Ar,Ar,Ar,Ar,Ar,Terra,Terra,Terra,Terra,Terra,Ar,Ar,Pedra,Pedra,Pedra]
        ,[Pedra,Pedra,Pedra,Agua,Agua,Agua,Agua,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Pedra,Pedra,Pedra,Pedra]
        ,[Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Agua,Agua,Agua,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Pedra,Pedra,Pedra,Pedra]
        ]
    , objetosEstado =
        [Barril{posicaoBarril=(4,13),explodeBarril=False} , 
        Disparo{posicaoDisparo = (3,12), direcaoDisparo = Norte, tipoDisparo = Mina, 
                tempoDisparo = Nothing, donoDisparo = 1},
        Disparo{posicaoDisparo= (2,12),direcaoDisparo=Norte,tipoDisparo=Bazuca,tempoDisparo=Nothing,
                donoDisparo=0}]
    , minhocasEstado =
        [Minhoca {posicaoMinhoca = Just (4,5), vidaMinhoca = Viva 100, jetpackMinhoca = 100, escavadoraMinhoca = 1, 
                    bazucaMinhoca = 10, minaMinhoca = 1, dinamiteMinhoca = 10,laserMinhoca=5,pocaoMinhoca=3,nuke=10,
                    direcaoMinhoca=Noroeste,minhocaQueimada=NaoArde
                 },
        Minhoca {posicaoMinhoca = Just (4,7), vidaMinhoca = Viva 100, jetpackMinhoca = 100, escavadoraMinhoca = 1, 
                    bazucaMinhoca = 10, minaMinhoca = 1, dinamiteMinhoca = 10,nuke=0,laserMinhoca=7,pocaoMinhoca=2,
                    direcaoMinhoca=Sudeste,minhocaQueimada=NaoArde
                }
        ]
    }


estado8 :: EstadoJogo
estado8 =Estado
    { mapaEstado =
        [[Ar,Terra,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Terra,Terra,Ar,Ar,Ar,Ar]
        ,[Terra,Ar,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Ar,Ar]
        ,[Terra,Terra,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Terra,Terra]
        ,[Terra,Terra,Terra,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Terra,Terra,Terra,Terra]
        ,[Ar,Terra,Terra,Terra,Terra,Ar,Ar,Ar,Ar,Ar,Ar,Terra,Terra,Ar,Ar,Terra,Terra,Terra,Terra,Terra]
        ,[Ar,Ar,Ar,Ar,Terra,Terra,Terra,Terra,Terra,Terra,Lava,Lava,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra]
        ,[Ar,Ar,Ar,Ar,Ar,Ar,Terra,Terra,Terra,Terra,Terra,Lava,Lava,Terra,Terra,Ar,Ar,Ar,Ar,Ar]
        ,[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Terra,Terra,Terra,Lava,Terra,Ar,Ar,Ar,Ar,Ar]
        ,[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar]
        ,[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar]
        ]
    , objetosEstado =
        []
    , minhocasEstado =
        []
    }
estado9 :: EstadoJogo
estado9 =  Estado
    { mapaEstado =
        [[Terra,Terra,Terra,Terra,Terra]
        ,[Terra,Ar,Ar,Ar,Terra]
        ,[Terra,Terra,Ar,Ar,Terra]
        ,[Terra,Terra,Terra,Terra,Terra]
        ,[Terra,Terra,Terra,Terra,Terra]
        ]
    , objetosEstado =
        []
    , minhocasEstado =
        []
    }                                    