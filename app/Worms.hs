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
                    mapaSelecionado :: NumMapa,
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