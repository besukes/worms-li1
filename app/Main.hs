{-|
Module      : Main
Description : Centro de Tudo



É o módulo que faz a interação de todos os módulos em um só , serve como módulo onde o playIO chama o 'Eventos' 'Desenhar' 'Worms' e 'Tempo'

--}
module Main where

import Graphics.Gloss
import Graphics.Gloss.Juicy(loadJuicy)


import Desenhar
import Eventos
import Worms
import Tempo
import Control.Monad (when)
import Text.Read
import Graphics.Gloss.Interface.IO.Game (playIO)
import qualified SDL.Mixer as Mix 
import qualified SDL  
import SDL.Mixer (HasVolume(setVolume),playing)
import System.Random(randomRIO)
import Labs2025_1
import GHC.Conc (threadDelay)
import System.Exit(exitSuccess)




fundo :: Color
fundo = black

-- | careegaSomFundo | 
--
-- -> Lista de 'Chunk's com todas as músicas para o ambiente do jogo
carregaSomFundo :: IO [Mix.Chunk]
carregaSomFundo = sequence [Mix.load "app/sons/fundo.wav", Mix.load "app/sons/karliah.wav", Mix.load "app/sons/contour4.wav",
 Mix.load "app/sons/ELEISON.wav", Mix.load "app/sons/11_59.wav", Mix.load "app/sons/KW.wav", Mix.load "app/sons/Kyrie.wav" ]
-- | carregaSomSelecao |
--
-- -> 'Chunk' com o som que é ouvido ao pressionar qualquer botão 
carregaSomSelecao :: IO Mix.Chunk
carregaSomSelecao = Mix.load "app/sons/selecao.wav" :: IO Mix.Chunk
-- | carregaSomInicio |
--
-- -> 'Chunk' com o som que é ouvido ao entrar no modo PVP
carregaSomInicio :: IO Mix.Chunk
carregaSomInicio = Mix.load "app/sons/Inicio.wav" :: IO Mix.Chunk






-- | Função principal que invoca o Gloss para correr o jogo.
-- 
-- == __1º__: 
-- O utilizador é questionado acerca da sua resolução para uma experiência mais fluída , se o utilizador ignorar este espaço ao pressionar a tecla Enter
-- , a resolução introduzida é a base de 1920x1080, além disso é também pedido o framerate que o utilizador preferir 
--
-- == __2º__: 
-- As imagens são carregadas apartir de uma lista de Maybe 'Picture' para eventuais usos de imagens que são chamadas pelo jogo inteiro. 
-- O sistema de som da Lib 'SDL.Mixer' é inicializado com "SDL.initialize [SDL.InitAudio] Mix.openAudio Mix.defaultAudio 256" , é a inicialização default 
-- encontrada na documentação do SDL.Mixer no Hackage , este sistema começa com 8 channels para usar e dá hold em todas as músicas e sound effects para o jogo inteiro
--
-- == __3º__: 
-- É chamado a função 'tocarMusicaAleatoria' com a lista de 'Chunk' 'carregaSomFundo' que agora foi transformada de IO 'Chunk' para 'Chunk' com o nome de 'musicasFundo'
-- e com o Volume pré-definido no Worms (este volume foi definido como 128 pois houve um problema a chamar Mix.setVolume para um 'Chunk' , e como o channel
-- começa em 100% , achamos melhor que ao invés de começar com 40 a ser 100% , que ao menos 128(máximo volume para um 'Chunk') fosse o 100% , e o utilizador 
-- moderasse isso por ele mesmo :) )
-- 
-- Foi também chamado o 'somInicio' e o 'somSelecao' com volumes pré-definidos com 40 e 100 , respetivamente , para induzir o jogador a uma experiência sonora de 
-- melhor qualidade
--
--  == __4º__: 
-- Agora é chamado o PlayIO que é responsável por inicializar o jogo com todos os paramêtros de todas as outras tarefas , e os que foram definidos anteriormente, neste 
-- em especifico acho melhor falar sobre o nosso reageEventos que está aqui concluido .
-- Em primeiro falarei do 'cb' e 'musicaAtiva' , o cb (Channel botão) é uma verificação que previne o SDL de crashar ,( um erro que nos ocorria se houvessem
-- muitos cliques efetuados em botões , o que gerava muitos sons a serem lançados , e com a limitação de 8 channels , simplesmente crashava)
-- este faz 'playing 7' que retorna um boolean que verifica se existe sons no channnel de indice 7 (8º channel e ultimo) , e limita todos os sons quando este está em 'True'
-- . A musicaAtiva só verifica se a musica de fundo (que passa sempre no channel 2) está ativa ou não , se estiver não faz nada , mas se não estiver chama a 
-- função 'tocarMusicaAleatoria' com os mesmos paramêtros. 
--
-- Em próximo caso falarei de todos os 'when' que existem aqui dentro do eventos , estes são verificações para ver se é possível tocar algum som ou até mesmo fechar 
-- o jogo , ele compara o Worms do Estado atual ao do próximo Estado , e se houver uma diferença (entre as escritas) ele ativa Mix.play e o som respetivo
-- usamos aqui o cb referido anteriormente , isto é uma ilusão de quando o utilizador clica no botão , reproduz o som já que o botão em si não pode reproduzir sons
--
--
--
-- -> 
main :: IO ()
main = do putStrLn "Escolhe a resolução desejada para jogar:"
          putStrLn "1) 720x480 (480p)"
          putStrLn "2) 1280x720 (720p)"
          putStrLn "3) 1600x900 (HD)"
          putStrLn "4) 2560x1440 (QHD)"
          putStrLn "5) 3840x2160 (4K)"
          putStrLn ""
          putStrLn "DEFAULT) 1920x1080 (FULL HD)"
          putStr "> "
          res <- getLine
          let janela = case res of
                        "1" -> InWindow "Worms" (720,480) (0,0)
                        "2" -> InWindow "Worms" (1280,720) (0,0)
                        "3" -> InWindow "Worms" (1600,900) (0,0)
                        "4" -> InWindow "Worms" (2560,1440) (0,0)
                        "5" -> InWindow "Worms" (3840,2160) (0,0)
                        _ -> InWindow "Worms" (1920,1080) (0,0)
          putStrLn "Insere o framerate desejado (default: 60): " 
          opcao <- getLine
          let fps :: Int = case readMaybe opcao of
                            Just n -> n
                            Nothing -> 60
          l <- todasAsImagens
          chaveA <- randomRIO (0,80)
          chaveB <- randomRIO (0,7)
          listaDeMinhocas <- cria5Minhocas 5 []
          let listaImagens = maybeToPicture l
          let controlos = [(['1','1'],BazucaJ,False),(['2','2'],DinamiteJ,False),(['T','t'],NukeJ,False),
                          (['3','3'],LaserJ,False),(['4','4'],MinaJ,False),(['R','r'],PocaoCura,False),
                          (['F','f'],JetpackJ,False),(['V','v'],EscavadoraJ,False),(['X','x'],AndarJ,False)]
          let initialState = Worms {estadoWorms = ilhaFlutuante, resolucao = janela, framerate = fps, 
                                   imagens = listaImagens ,jogador = 0 , tempo = 0,turno=2,
                                   tela = MenuInicial , posrato = (0,0),jogadasNoTurno = [],
                                   listaDanos=[],tipoJogada=AndarJ,gifMinhoca=0,
                                   minhocaJ= encontraIndiceLista1 0 listaDeMinhocas,
                                   supplyDrop = 0 , randomN = chaveA,armaDrop = chaveB, volume = 128,
                                   tipoControlos = TrocarArma,selecaoDesenhar=T Ar,
                                   estadosJogo=[ilhaFlutuante,mapaVulcao,mapaSapo,ilhasFlutuantes2,
                                   temploDaRuina,mapaHimalaias],
                                   mapaSelecionado= 0,numeroMinhocas=1,teclasAtribuidas= controlos,
                                   minhocasJogo = listaDeMinhocas , modojogo = PvP,mapaDesbloqueado=0,
                                   pontosEquipa=[0,0,0,0,0], saida = False,botaoPressionado=False,
                                   nukeUsada=(False,0)}
          SDL.initialize [SDL.InitAudio]
          Mix.openAudio Mix.defaultAudio 256

          somSelecao <- carregaSomSelecao
          somInicio <- carregaSomInicio
          musicasFundo <- carregaSomFundo
          

          tocarMusicaAleatoria musicasFundo (volume initialState)
          setVolume 100 somSelecao
          setVolume 40 somInicio
         
          

          playIO janela
                 fundo
                 fps
                 initialState
                 (return . desenha)
                 (\e w -> do let w' = reageEventos e w
                             cb <- playing 7
                             musicaAtiva <- playing 2

                                    
                             when (tela w /= tela w') $ 
                               if not(cb) then
                                   if tela w' == PVP then  
                                      Mix.play somInicio
                                   else Mix.play somSelecao
                                else threadDelay 100000

                             when (modojogo w /= modojogo w') $
                                 if not(cb) then
                                  Mix.play somSelecao
                                  else threadDelay 100000
                             when (mapaSelecionado w /= mapaSelecionado w') $
                                 if not(cb) then
                                  Mix.play somSelecao
                                  else threadDelay 100000
                             when (tipoControlos w /= tipoControlos w') $
                                 if not(cb) then
                                  Mix.play somSelecao
                                  else threadDelay 100000
                             when (teclasAtribuidas w /= teclasAtribuidas w') $
                                 if not(cb) then
                                  Mix.play somSelecao
                                  else threadDelay 100000
                             when (not (musicaAtiva)) $ tocarMusicaAleatoria musicasFundo (volume w)
                             -- aqui , infelizmente , tenho de dar setVolume ao channel , não posso ao Chunk porque tinha de o guardar  
                             when (volume w /= volume w') $ do
                              Mix.setVolume (volume w') (2 :: Mix.Channel)
                             when (saida w /= saida w') $ do
                               exitSuccess
                            

                             return w')
                             
                 (\t w -> return (reageTempo t w))

-- | tocarMusicaAleatoria | 
--
-- -> Função , que em par com 'randomChoice' , randomiza dentro de uma lista de 'Chunk's , a música de fundo do Jogo
tocarMusicaAleatoria :: [Mix.Chunk] -> Int -> IO ()
tocarMusicaAleatoria musicas vol = do
    chunk <- randomChoice musicas
    _ <- Mix.playOn 2 0 chunk 
    Mix.setVolume vol chunk
-- | randomChoice |
--
-- -> Função auxiliar que de uma lista de A, retorna um indice que no minimo é o primeiro valor da lista , e no máximo é o ultimo valor da lista
randomChoice :: [a] -> IO a
randomChoice xs = do
  i <- randomRIO (0, length xs - 1)
  return (xs !! i)
-- | cria5Minhocas |
--
-- -> Função que atribuí munição aleatóriamente(dentro dos limites definidos) para qualquer 'Minhoca' que é criada para o jogo
cria5Minhocas :: Int -> [Minhocas] -> IO [Minhocas]
cria5Minhocas 0 l = return l
cria5Minhocas n l = 
  do mB <- randomRIO(1,6)
     mD <- randomRIO(1,6)
     mJ <- randomRIO(0,10)
     mE <- randomRIO(0,10)
     mL <- randomRIO(0,3)
     mP <- randomRIO(0,2)
     pN :: Int <- randomRIO(18,68) 
     let mN = if pN==67 then 1 else 0
     mM <- randomRIO(0,2)
     cria5Minhocas (n-1) (Minhoca{posicaoMinhoca=Nothing,vidaMinhoca=Viva 100,bazucaMinhoca=mB,dinamiteMinhoca=mD,
     jetpackMinhoca=mJ,escavadoraMinhoca=mE,laserMinhoca=mL,pocaoMinhoca=mP,nuke=mN,minaMinhoca=mM,
     direcaoMinhoca=Este,minhocaQueimada = NaoArde}:l)

-- | maybeToPicture |
--
-- -> Função que recebe todas as imagens definidas em 'todasAsImagens' , se as imagens existirem , desenha , senão retorna blank e faz para a próxima imagem
maybeToPicture :: [Maybe Picture] -> [Picture]
maybeToPicture [] = []
maybeToPicture (h:t) = case h of
                         Just im -> im:maybeToPicture t
                         _ -> Blank:maybeToPicture t
-- | todasAsImages |
--
-- -> Função que recebe todas as imagens que temos nas pasta de imagens , e retorna uma lista com elas todas juntas para aplicar no jogo , funciona em par com a 'maybeToPicture'
todasAsImagens :: IO [Maybe Picture]
todasAsImagens = do iTerra0 <- loadJuicy "app/imagens/Terra.png"
                    iRelva1 <- loadJuicy "app/imagens/Relva.png"
                    iAgua2 <- loadJuicy "app/imagens/Agua.png"
                    iLava3 <- loadJuicy "app/imagens/Lava.png"
                    iPedra4 <- loadJuicy "app/imagens/Pedra.png"
                    iAr5 <- loadJuicy "app/imagens/Ar1.png"
                    iBazucaDisparo6 <- loadJuicy "app/imagens/BazucaEste.png"
                    iDinamite7 <- loadJuicy "app/imagens/Dinamite.png"
                    iMina8 <- loadJuicy "app/imagens/Mina.png"
                    iBarril9 <- loadJuicy "app/imagens/Barril.png"
                    iMinhoca0_10 <- loadJuicy "app/imagens/minhocas/Minhoca0R.png"
                    iMinhoca1_11 <- loadJuicy "app/imagens/minhocas/Minhoca1R.png"
                    iMinhoca2_12 <- loadJuicy "app/imagens/minhocas/Minhoca2R.png"
                    iMinhoca3_13 <- loadJuicy "app/imagens/minhocas/Minhoca3R.png"
                    iMinhoca4_14 <- loadJuicy "app/imagens/minhocas/Minhoca4R.png"
                    iJetpack15 <- loadJuicy "app/imagens/Jetpack.png"
                    iEscavadora16 <- loadJuicy "app/imagens/Escavadora.png"
                    iNuke17 <- loadJuicy "app/imagens/NUKE.png"
                    iFontPvP18 <- loadJuicy "app/imagens/fontes/PVP.png"
                    iFontBots19 <- loadJuicy "app/imagens/fontes/BOTS.png"
                    iFontEscolha20 <- loadJuicy "app/imagens/fontes/ESCOLHA.png"
                    -- o fundo menu é um placeholder , vamos trocar pls--
                    iFundoMenu21 <- loadJuicy "app/imagens/fontes/peakwoken_placeholder.png"
                    iFontMenuInicial22 <- loadJuicy "app/imagens/fontes/wormsteste.png"
                    iFontJogar23 <- loadJuicy "app/imagens/fontes/JOGAR.png"
                    iFontControlos24 <- loadJuicy "app/imagens/fontes/ctrls.png"
                    iFontCreditos25 <- loadJuicy "app/imagens/fontes/CREDITOS.png"
                    iFontBackarrow26 <- loadJuicy "app/imagens/fontes/backarrow.png"
                    iMinhoca0Ar27 <- loadJuicy "app/imagens/minhocas/Minhoca0Ar.png"
                    iMinhoca1Ar28 <- loadJuicy "app/imagens/minhocas/Minhoca1Ar.png"
                    iMinhoca2Ar29 <- loadJuicy "app/imagens/minhocas/Minhoca2Ar.png"
                    iMinhoca3Ar30 <- loadJuicy "app/imagens/minhocas/Minhoca3Ar.png"
                    iMinhoca4Ar31 <- loadJuicy "app/imagens/minhocas/Minhoca4Ar.png"
                    iMinhoca0E32<- loadJuicy "app/imagens/minhocas/Minhoca0L.png"
                    iMinhoca1E33 <- loadJuicy "app/imagens/minhocas/Minhoca1L.png"
                    iMinhoca2E34 <- loadJuicy "app/imagens/minhocas/Minhoca2L.png"
                    iMinhoca3E35 <- loadJuicy "app/imagens/minhocas/Minhoca3L.png"
                    iMinhoca4E36 <- loadJuicy "app/imagens/minhocas/Minhoca4L.png"
                    iExplosao37 <- loadJuicy "app/imagens/Explosao.png"
                    iTiroBazuca38 <- loadJuicy "app/imagens/tiro_bazuca.png"
                    iMinhocaGifR39 <- loadJuicy "app/imagens/minhocas/MinhocabaseR.png"
                    iMinhocaGifL40 <- loadJuicy "app/imagens/minhocas/MinhocabaseL.png"
                    iMinhocaGifAr41 <- loadJuicy "app/imagens/minhocas/MinhocabaseAr.png"
                    iBazuca42 <-loadJuicy "app/imagens/Bazuca.png"
                    iPocao0_43 <-loadJuicy "app/imagens/Vida0R.png"
                    iPocao1_44 <-loadJuicy "app/imagens/Vida1R.png"
                    iPocao2_45 <-loadJuicy "app/imagens/Vida2R.png"
                    iPocao3_46 <-loadJuicy "app/imagens/Vida3R.png"
                    iPocao4_47 <-loadJuicy "app/imagens/Vida4R.png"
                    iBazuca0R_48 <-loadJuicy "app/imagens/Bazuca0.png"
                    iBazuca1R_49 <-loadJuicy "app/imagens/Bazuca1.png"
                    iBazuca2R_50 <-loadJuicy "app/imagens/Bazuca2.png"
                    iBazuca3R_51 <-loadJuicy "app/imagens/Bazuca3.png"
                    iEscavadora0R_52 <-loadJuicy "app/imagens/minhocas/Minhoca0_escavadora.png"
                    iEscavadora1R_53 <-loadJuicy "app/imagens/minhocas/Minhoca1_escavadora.png"
                    iEscavadora2R_54 <-loadJuicy "app/imagens/minhocas/Minhoca2_escavadora.png"
                    iEscavadora3R_55 <-loadJuicy "app/imagens/minhocas/Minhoca3_escavadora.png"
                    iBazucaL56 <- loadJuicy "app/imagens/BazucaL.png"
                    iMinhocaTux0_57 <- loadJuicy "app/imagens/MinhocaNuke0.png"
                    iMinhocaTux1_58 <- loadJuicy "app/imagens/MinhocaNuke1.png"
                    iMinhocaTux2_59 <- loadJuicy "app/imagens/MinhocaNuke2.png"
                    iMinhocaTux3_60 <- loadJuicy "app/imagens/MinhocaNuke3.png"
                    iMinhocaTux4_61 <- loadJuicy "app/imagens/MinhocaNuke4.png"
                    iDeepwoken62 <- loadJuicy "app/imagens/fontes/DeepBack.png"
                    iSE63 <- loadJuicy "app/imagens/fontes/DAdeep.png"
                    iMais64 <- loadJuicy "app/imagens/fontes/mais.png"
                    iMenos65 <- loadJuicy "app/imagens/fontes/menos.png"
                    iDrop66 <- loadJuicy "app/imagens/Drop.png"
                    iMinhocaTuxBase67 <- loadJuicy "app/imagens/MinhocaNukeBase.png"
                    iMinhocaTux0Left_68 <- loadJuicy "app/imagens/MinhocaNuke0L.png"
                    iMinhocaTux1Left_69 <- loadJuicy "app/imagens/MinhocaNuke1L.png"
                    iMinhocaTux2Left_70 <- loadJuicy "app/imagens/MinhocaNuke2L.png"
                    iMinhocaTux3Left_71 <- loadJuicy "app/imagens/MinhocaNuke3L.png"
                    iMinhocaTux4Left_72 <- loadJuicy "app/imagens/MinhocaNuke4L.png"
                    iPocao0Left_73 <- loadJuicy "app/imagens/Vida0L.png"
                    iPocao1Left_74 <- loadJuicy "app/imagens/Vida1L.png"
                    iPocao2Left_75 <- loadJuicy "app/imagens/Vida2L.png"
                    iPocao3Left_76 <- loadJuicy "app/imagens/Vida3L.png"
                    iPocao4Left_77 <- loadJuicy "app/imagens/Vida4L.png"
                    iPvPmenu78 <- loadJuicy "app/imagens/fontes/PVP1.png"
                    iPvEmenu79 <- loadJuicy "app/imagens/fontes/PVE.png"
                    iTeams80 <- loadJuicy "app/imagens/fontes/Teams.png"
                    iBloqueado81 <- loadJuicy "app/imagens/cadeado.png"
                    iMusgo82 <- loadJuicy "app/imagens/Musgo.png"
                    iMenuV83 <- loadJuicy "app/imagens/fontes/Menuvertical.png"
                    iStart84 <- loadJuicy "app/imagens/fontes/Start.png"
                    iSwitchOn85 <- loadJuicy "app/imagens/fontes/SwitchOn.png"
                    iSwitchOff86 <- loadJuicy "app/imagens/fontes/SwitchOff.png"
                    iPersonalizado87 <- loadJuicy "app/imagens/fontes/Personalizado.png"
                    iCima88 <- loadJuicy "app/imagens/fontes/cima.png"
                    iBaixo89 <- loadJuicy "app/imagens/fontes/baixo.png"
                    iDireita90 <- loadJuicy "app/imagens/fontes/direita.png"
                    iEsquerda91 <- loadJuicy "app/imagens/fontes/Esquerda.png"
                    iSair92 <- loadJuicy "app/imagens/fontes/sair.png"
                    iBazucafonte93 <- loadJuicy "app/imagens/fontes/bazuca.png"
                    iMinaFonte94 <- loadJuicy "app/imagens/fontes/mina.png"
                    iDinamitefonte95 <- loadJuicy "app/imagens/fontes/dinamite.png"
                    iEscavadoraFonte96 <- loadJuicy "app/imagens/fontes/escavadora.png"
                    iJetpackFonte97 <- loadJuicy "app/imagens/fontes/jetpack.png"
                    iLaserFonte98 <- loadJuicy "app/imagens/fontes/laser.png"
                    iPocaoFonte99 <- loadJuicy "app/imagens/fontes/cura.png"
                    iNukeFonte100 <- loadJuicy "app/imagens/fontes/nuke.png"
                    iTrocarArma101 <- loadJuicy "app/imagens/fontes/TrocarArma.png"
                    iMorta102 <- loadJuicy "app/imagens/minhocas/MinhocaMorta.png"
                    iNordeste103 <- loadJuicy "app/imagens/fontes/Nordeste.png"
                    iNoroeste104 <-loadJuicy "app/imagens/fontes/Noroeste.png"
                    iSudeste105<- loadJuicy "app/imagens/fontes/Sudeste.png"
                    iSudoeste106<- loadJuicy "app/imagens/fontes/Sudoeste.png"
                    iMinhoca1fonte107 <- loadJuicy "app/imagens/fontes/minhoca1fonte.png"
                    iMinhoca2fonte108 <- loadJuicy "app/imagens/fontes/minhoca2fonte.png"
                    iMinhoca3fonte109 <- loadJuicy "app/imagens/fontes/minhoca3fonte.png"
                    iMinhoca4fonte110 <- loadJuicy "app/imagens/fontes/minhoca4fonte.png"
                    iMinhoca5fonte111 <- loadJuicy "app/imagens/fontes/minhoca5fonte.png"
                    iPocaoCuraBaseR112 <- loadJuicy "app/imagens/VidaBase.png"
                    iPocaoCuraBaseL113 <- loadJuicy "app/imagens/VidaBaseL.png"
                    iPassarAndar114 <- loadJuicy "app/imagens/fontes/andar.png"
                    iTrocarTecla115 <- loadJuicy "app/imagens/fontes/novatecla.png"
                    iImagemvazia116 <- loadJuicy "app"
                    iNeve117 <- loadJuicy "app/imagens/Neve.png"
                    iEscavadoraBaseL118 <- loadJuicy "app/imagens/minhocas/MinhocaBase_escavadoraL.png"
                    iEscavadora4L119 <- loadJuicy "app/imagens/minhocas/Minhoca4_EscavadoraL.png"
                    iEscavadora4R120 <- loadJuicy "app/imagens/minhocas/Minhoca4_Escavadora.png"
                    iEscavadoraBaseR121 <-loadJuicy "app/imagens/minhocas/MinhocaBase_Escavadora.png"
                    iEscavadora0L122 <- loadJuicy "app/imagens/minhocas/Minhoca0_escavadoraL.png"
                    iEscavadora1L123 <- loadJuicy "app/imagens/minhocas/Minhoca1_escavadoraL.png"
                    iEscavadora2L124 <- loadJuicy "app/imagens/minhocas/Minhoca2_escavadoraL.png"
                    iEscavadora3L125 <- loadJuicy "app/imagens/minhocas/Minhoca3_escavadoraL.png"
                    iMinhoca3Teams126 <- loadJuicy "app/imagens/fontes/teamsminhoca3.png"
                    iMinhoca4Teams127 <- loadJuicy "app/imagens/fontes/teamsminhoca4.png"
                    iMinhocaJetpack0_128 <- loadJuicy "app/imagens/minhocas/Minhoca0Jetpack.png"
                    iMinhocaJetpack1_129 <- loadJuicy "app/imagens/minhocas/Minhoca1Jetpack.png"
                    iMinhocaJetpack2_130 <- loadJuicy "app/imagens/minhocas/Minhoca2Jetpack.png"
                    iMinhocaJetpack3_131 <- loadJuicy "app/imagens/minhocas/Minhoca3Jetpack.png"
                    iMinhocaJetpack4_132 <- loadJuicy "app/imagens/minhocas/Minhoca4Jetpack.png"
                    iCreditos133 <- loadJuicy "app/imagens/fontes/créditos.png"
                    return [iTerra0,iRelva1,iAgua2,iLava3,iPedra4,iAr5,iBazucaDisparo6,iDinamite7,
                            iMina8, iBarril9,iMinhoca0_10,iMinhoca1_11,iMinhoca2_12,iMinhoca3_13,iMinhoca4_14,
                            iJetpack15 ,iEscavadora16,iNuke17,iFontPvP18,iFontBots19,iFontEscolha20,iFundoMenu21,
                            iFontMenuInicial22,iFontJogar23,iFontControlos24,iFontCreditos25,iFontBackarrow26,
                            iMinhoca0Ar27,iMinhoca1Ar28,iMinhoca2Ar29,iMinhoca3Ar30,iMinhoca4Ar31,
                            iMinhoca0E32,iMinhoca1E33,iMinhoca2E34,iMinhoca3E35,iMinhoca4E36,iExplosao37,
                            iTiroBazuca38,iMinhocaGifR39,iMinhocaGifL40,iMinhocaGifAr41,iBazuca42,
                            iPocao0_43,iPocao1_44,iPocao2_45,iPocao3_46,iPocao4_47,iBazuca0R_48,
                            iBazuca1R_49,iBazuca2R_50,iBazuca3R_51,iEscavadora0R_52,iEscavadora1R_53,
                            iEscavadora2R_54,iEscavadora3R_55,iBazucaL56,iMinhocaTux0_57,iMinhocaTux1_58,
                            iMinhocaTux2_59,iMinhocaTux3_60,iMinhocaTux4_61,iDeepwoken62,iSE63,iMais64,iMenos65,
                            iDrop66,iMinhocaTuxBase67,iMinhocaTux0Left_68,iMinhocaTux1Left_69,iMinhocaTux2Left_70,
                            iMinhocaTux3Left_71,iMinhocaTux4Left_72,iPocao0Left_73,iPocao1Left_74,iPocao2Left_75,
                            iPocao3Left_76,iPocao4Left_77, iPvPmenu78, iPvEmenu79, iTeams80,iBloqueado81,
                            iMusgo82, iMenuV83, iStart84,iSwitchOn85,iSwitchOff86,iPersonalizado87
                            , iCima88, iBaixo89, iDireita90,iEsquerda91, iSair92, iBazucafonte93, iMinaFonte94
                            , iDinamitefonte95, iEscavadoraFonte96, iJetpackFonte97, iLaserFonte98, iPocaoFonte99
                            , iNukeFonte100,iTrocarArma101,iMorta102,iNordeste103,iNoroeste104,iSudeste105,
                            iSudoeste106,iMinhoca1fonte107,iMinhoca2fonte108,iMinhoca3fonte109,iMinhoca4fonte110,
                            iMinhoca5fonte111,iPocaoCuraBaseR112,iPocaoCuraBaseL113,iPassarAndar114,
                            iTrocarTecla115, iImagemvazia116,iNeve117,iEscavadoraBaseL118,iEscavadora4L119,
                            iEscavadora4R120,iEscavadoraBaseR121,iEscavadora0L122,iEscavadora1L123,
                            iEscavadora2L124,iEscavadora3L125, iMinhoca3Teams126, iMinhoca4Teams127,
                            iMinhocaJetpack0_128,iMinhocaJetpack1_129,iMinhocaJetpack2_130,
                            iMinhocaJetpack3_131,iMinhocaJetpack4_132,iCreditos133]
