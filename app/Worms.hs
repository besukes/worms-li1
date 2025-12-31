{-|
Module      : Worms
Description : Guardar todas as informações do tipo Worms



Este módulo serve como base para guardar os nossos tipos que passam de módulo para módulo, sem que haja interferencia de tipos ou imports

--}
module Worms where
import Labs2025_1
import Graphics.Gloss (Display,Picture)
import Tarefa3Nova(Danos)

-- | Estado do jogo no Gloss.
data Worms = Worms { -- | Estado em que a pessoa vai jogar (é selecionado por ela e troca aquando do começo de um jogo)
                    estadoWorms :: EstadoJogo,
                    -- | Resolução escolhida pelo utilizador , é importante pois assim o utilizador pode jogar em resoluções mais pequenas se tiver um pc com uma resolução baixa
                    resolucao :: Display,
                    -- | FrameRate escolhido pelo utilizador (não afeta o jogo)
                    framerate :: Int,
                    -- | Lista que guarda todos os sprites criados pelos dois autores deste trabalho (Todos os sprites foram criados por nós exceto o fundo dos Menus)
                    imagens :: [Picture],
                    -- | É um int que indica o índice do jogador que está atualmente encarregue de jogar
                    jogador :: Int,
                    -- | Float criado apenas no sentido de criar o efeito de "turnos" e de a movimentação não ser imediata
                    tempo :: Float,
                    -- | Cada jogador tem 3 turnos para jogar , guarda os turnos de um dado jogador
                    turno :: Int,
                    -- | Guarda a tela em que o utilizador está , é um @EstadoTela@
                    tela :: EstadoTela,
                    -- | Guarda a Posição do rato do utilizador de modo a aparecer se ele está ou não em cima de um botão
                    posrato :: (Float,Float),
                    -- | Lista de jogadas que guarda os eventos do utilizador
                    jogadasNoTurno :: [Jogadas],
                    -- | Lista de Danos causada por uma jogada (serve para aparecer na tela os danos causados a cada posição afetada)
                    listaDanos :: Danos,
                    -- | É um @TipoJogada@
                    tipoJogada :: TipoJogada,
                    -- | Int que serve para fins de animação para ser mais claro qual minhoca está atualmente a jogar
                    gifMinhoca :: Int,
                    -- | Minhoca que está atualmente selecionada
                    minhocaJ :: Minhocas,
                    -- | Int que começa em 0 e aumenta à medida que os drops aparecem no mapa (a posição do drop depende deste int)
                    supplyDrop :: Int,
                    -- | Int gerado aleatoriamente no comeco de 0-80 que age como um contador (quando chega a 80 faz aparecer um drop no mapa e reseta para 0)
                    randomN :: Int,
                    -- | Int que guarda o índice de arma que o próximo drop irá deixar
                    armaDrop :: Int,
                    -- | Volume definido pelo usuário (pode aumentar ou diminui-lo)
                    volume :: Int,
                    -- | É um @TipoControlo@
                    tipoControlos :: TipoControlo,
                    -- | É um @TipoSelecao@
                    selecaoDesenhar :: TipoSelecao,
                    -- | Lista de mapas(estados) em que o utilizador pode jogar , possui 6 pré definidos e guarda os mapas que o utilizador crie
                    estadosJogo :: [EstadoJogo],
                    -- | Lista de minhocas pré-definida com munições aleatoriamente geradas e posição que é posteriormente alterada quando se clica para jogar
                    minhocasJogo :: [Minhocas],
                    -- | Este Int seria o índice na lista de estadosJogo que o utilizador tem selecionado no menuJogo(seria o mapa selecionado)
                    mapaSelecionado :: Int,
                    -- | Guarda o número de minhocas que o utilizador tem selecionado no Menu Jogo 
                    numeroMinhocas :: NumMinhoca,
                    -- | Guarda as Teclas Personalizadas do utilizador caso este as altere (vêm com pré-definição caso o utilizador não queira colocar teclas mas não goste de trocar de jogada numa única tecla)
                    teclasAtribuidas :: [([Char],TipoJogada,Bool)],
                    -- | Guarda o modo de jogo que o utilizador tem selecionado no Menu Jogo
                    modojogo :: Textojogo,
                    -- | Guarda o mapa que o utilizador desbloqueou até agora no modo campanha
                    mapaDesbloqueado :: NumMapa,
                    -- | Guarda os pontos de cada equipa durante um jogo
                    pontosEquipa :: [Pontos],
                    -- | Indica se o utilizador quer sair do jogo no botao de Sair
                    saida :: Bool,
                    -- | Indica se o utilizador está a segurar o botaoEsquerdo (é utilizado apenas no modo de Desenhar)
                    botaoPressionado :: Bool,
                    -- | Indica se uma nuke foi usada durante o jogo
                    nukeUsada :: (Bool,Int)
                    } 

type Pontos = Int

type NumMapa = Int

-- |
--   -> Esta data indica se a minhoca está a desenhar um Terreno ou uma Minhoca , na tela de mapa personalizado
data TipoSelecao = T Terrenos | Minhocas
        deriving(Eq,Show)
-- |

-- |
--   -> Indica que modo de jogo tem selecionado
data Textojogo = PvP -- ^ Se estiver com o modo de jogo de PVP selecionado
                | PvE -- ^ Se estiver com o modo de jogo de Bots selecionado
                | Teams -- ^ Se estiver com o modo de jogo de Teams selecionado
        deriving(Eq, Show)
-- |

-- |
--   -> Indica em que parte do jogo o utilizador atualmente se encontra
data EstadoTela = MenuInicial -- ^ Se estiver no Menu Inicial
                |MenuJogo -- ^ Se estiver no menu de selecionar os parâmetros para jogar
                | MenuControlos  -- ^ Se estiver no menu de mudar os controlos
                | MenuCreditos  -- ^ Se estiver no menu créditos
                | PVP  -- ^ Se estiver a jogar no modo free for all
                | Bots  -- ^ Se estiver no modo campanha
                | DesenhaMapa  -- ^ Se estiver a criar o seu pŕoprio estado personalizado
                | FimJogo  -- ^ Se tiver acabado de jogar um jogo
                | Tteams  -- ^ Se estiver no modo TeamVsTeam (2v2)
        deriving (Eq,Show)
-- |


-- |
--   -> Este novo tipo indica a jogada que o utilizador tem selecionada para jogar,i.e, se este mesmo quer disparar com uma certa arma , utilizar um utilitário ou mover-se.
data TipoJogada = AndarJ 
            | BazucaJ 
            | DinamiteJ 
            | MinaJ 
            | LaserJ 
            | NukeJ 
            | JetpackJ 
            | EscavadoraJ 
            | PocaoCura 
        deriving (Eq,Show)
-- |

-- |
--   -> Este novo tipo "data" ajuda nos a saber se a pessoa está atualmente com os controlos default ,ou se personalizou os seus controls

data TipoControlo = TrocarArma | Personalizado
        deriving (Eq,Show)
-- | 

-- Estes são os mapas que nós criamos para o utilizador poder jogar e que fazem parte do modo campanha
-- (Ilha Flutuante,Vulcão Tenebroso,Mapa do Sapo,Ilhas Flutuantes 2,Templo da Ruína, Himalaias(mapa Festivo))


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
        ,[Neve,Neve,Neve,Neve,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Neve,Neve,Neve,Ar,Ar,Ar,Ar,Ar,Ar,Neve,Neve,Neve,Neve,Neve,Ar,Ar,Ar,Ar,Neve,Neve]
        ,[Pedra,Pedra,Pedra,Pedra,Neve,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Neve,Neve,Neve,Neve,Neve,Ar,Ar,Ar,Ar,Neve,Neve,Pedra,Pedra,Pedra,Pedra,Neve,Ar,Ar,Ar,Pedra,Pedra]
        ,[Pedra,Pedra,Pedra,Pedra,Pedra,Neve,Ar,Ar,Ar,Ar,Ar,Ar,Neve,Terra,Terra,Terra,Neve,Ar,Ar,Ar,Ar,Neve,Pedra,Pedra,Ar,Ar,Pedra,Neve,Ar,Ar,Ar,Pedra,Pedra]
        ,[Pedra,Ar,Ar,Pedra,Terra,Neve,Ar,Ar,Ar,Ar,Ar,Pedra,Terra,Terra,Ar,Terra,Terra,Ar,Ar,Ar,Ar,Neve,Pedra,Terra,Terra,Ar,Pedra,Neve,Ar,Ar,Ar,Pedra,Pedra]
        ,[Pedra,Ar,Ar,Ar,Pedra,Terra,Neve,Ar,Ar,Ar,Ar,Pedra,Terra,Ar,Ar,Pedra,Terra,Terra,Ar,Ar,Ar,Neve,Pedra,Ar,Terra,Terra,Terra,Neve,Ar,Ar,Pedra,Pedra,Pedra]
        ,[Pedra,Ar,Ar,Ar,Pedra,Terra,Terra,Ar,Ar,Ar,Pedra,Pedra,Ar,Ar,Ar,Ar,Pedra,Terra,Terra,Ar,Ar,Neve,Pedra,Ar,Ar,Ar,Ar,Neve,Neve,Ar,Pedra,Pedra,Pedra]
        ,[Pedra,Ar,Ar,Ar,Ar,Terra,Terra,Ar,Ar,Pedra,Pedra,Terra,Ar,Ar,Ar,Ar,Pedra,Pedra,Terra,Neve,Neve,Neve,Terra,Ar,Ar,Ar,Ar,Pedra,Terra,Ar,Terra,Terra,Pedra]
        ,[Pedra,Terra,Terra,Terra,Ar,Pedra,Terra,Terra,Terra,Terra,Pedra,Ar,Ar,Ar,Ar,Ar,Ar,Pedra,Terra,Terra,Neve,Terra,Terra,Terra,Ar,Ar,Ar,Pedra,Terra,Terra,Terra,Ar,Pedra]
        ,[Pedra,Terra,Terra,Terra,Ar,Ar,Ar,Terra,Terra,Terra,Ar,Ar,Ar,Ar,Ar,Terra,Terra,Ar,Pedra,Terra,Terra,Ar,Ar,Terra,Terra,Terra,Ar,Ar,Pedra,Terra,Terra,Ar,Pedra]
        ,[Pedra,Ar,Terra,Terra,Ar,Ar,Ar,Ar,Terra,Terra,Ar,Ar,Ar,Terra,Terra,Terra,Ar,Ar,Ar,Terra,Ar,Ar,Ar,Ar,Ar,Terra,Ar,Ar,Ar,Terra,Ar,Ar,Pedra]
        ,[Pedra,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Terra,Ar,Ar,Ar,Terra,Terra,Terra,Terra,Ar,Ar,Ar,Terra,Ar,Ar,Ar,Ar,Terra,Terra,Ar,Ar,Ar,Ar,Ar,Pedra]
        ,[Pedra,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Terra,Terra,Terra,Ar,Terra,Terra,Terra,Terra,Terra,Ar,Terra,Terra,Terra,Terra,Ar,Ar,Terra,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Pedra]
        ,[Pedra,Neve,Neve,Neve,Neve,Neve,Neve,Neve,Neve,Neve,Neve,Neve,Neve,Neve,Neve,Neve,Neve,Neve,Neve,Neve,Neve,Neve,Neve,Neve,Neve,Neve,Neve,Neve,Neve,Neve,Neve,Neve,Pedra]
        ,[Pedra,Agua,Agua,Agua,Agua,Agua,Agua,Agua,Agua,Agua,Agua,Agua,Agua,Agua,Agua,Agua,Agua,Agua,Agua,Agua,Agua,Agua,Agua,Agua,Agua,Agua,Agua,Agua,Agua,Agua,Agua,Agua,Pedra]
        ]
    , objetosEstado =
        []
    , minhocasEstado =
        []
    }
                       