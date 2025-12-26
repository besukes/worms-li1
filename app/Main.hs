module Main where

import Graphics.Gloss
import Graphics.Gloss.Juicy(loadJuicy)

import Desenhar
import Eventos
import Worms
import Tempo
import Text.Read


fundo :: Color
fundo = black

-- | Função principal que invoca o Gloss para correr o jogo.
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
          let listaImagens = maybeToPicture l
          let initialState = Worms {estadoWorms = estadoTeste, resolucao = janela, framerate = fps, 
                                   imagens = listaImagens ,jogador = 0 , tempo = 0,turno=2,
                                   tela = MenuInicial , posrato = (0,0),jogadasNoTurno = [],
                                   listaDanos=[],tipoJogada=AndarJ,gifMinhoca=0}
          play janela 
               fundo
               fps
               initialState 
               desenha
               reageEventos 
               reageTempo

maybeToPicture :: [Maybe Picture] -> [Picture]
maybeToPicture [] = []
maybeToPicture (h:t) = case h of
                         Just im -> im:maybeToPicture t
                         _ -> Blank:maybeToPicture t
todasAsImagens :: IO [Maybe Picture]
todasAsImagens = do iTerra <- loadJuicy "app/imagens/Terra.png"
                    iRelva <- loadJuicy "app/imagens/Relva.png"
                    iAgua <- loadJuicy "app/imagens/Agua.png"
                    iLava <- loadJuicy "app/imagens/Lava.png"
                    iPedra <- loadJuicy "app/imagens/Pedra.png"
                    iAr <- loadJuicy "app/imagens/Ar1.png"
                    iBazuca <- loadJuicy "app/imagens/Bazuca.png"
                    iDinamite <- loadJuicy "app/imagens/Dinamite.png"
                    iMina <- loadJuicy "app/imagens/Mina.png"
                    iBarril <- loadJuicy "app/imagens/Barril.png"
                    iMinhoca0 <- loadJuicy "app/imagens/minhocas/Minhoca0R.png"
                    iMinhoca1 <- loadJuicy "app/imagens/minhocas/Minhoca1R.png"
                    iMinhoca2 <- loadJuicy "app/imagens/minhocas/Minhoca2R.png"
                    iMinhoca3 <- loadJuicy "app/imagens/minhocas/Minhoca3R.png"
                    iMinhoca4 <- loadJuicy "app/imagens/minhocas/Minhoca4R.png"
                    iJetpack <- loadJuicy "app/imagens/Jetpack.png"
                    iEscavadora <- loadJuicy "app/imagens/Escavadora.png"
                    iNuke <- loadJuicy "app/imagens/NUKE.png"
                    iFontPvP <- loadJuicy "app/imagens/fontes/PVP.png"
                    iFontBots <- loadJuicy "app/imagens/fontes/BOTS.png"
                    iFontEscolha <- loadJuicy "app/imagens/fontes/ESCOLHA.png"
                    -- o fundo menu é um placeholder , vamos trocar pls--
                    iFundoMenu <- loadJuicy "app/imagens/fontes/peakwoken_placeholder.png"
                    iFontMenuInicial <- loadJuicy "app/imagens/fontes/wormsteste.png"
                    iFontJogar <- loadJuicy "app/imagens/fontes/JOGAR.png"
                    iFontControlos <- loadJuicy "app/imagens/fontes/CONTROLOS.png"
                    iFontCreditos <- loadJuicy "app/imagens/fontes/CREDITOS.png"
                    iFontBackarrow <- loadJuicy "app/imagens/fontes/backarrow.png"
                    iMinhoca0Ar <- loadJuicy "app/imagens/minhocas/Minhoca0Ar.png"
                    iMinhoca1Ar <- loadJuicy "app/imagens/minhocas/Minhoca1Ar.png"
                    iMinhoca2Ar <- loadJuicy "app/imagens/minhocas/Minhoca2Ar.png"
                    iMinhoca3Ar <- loadJuicy "app/imagens/minhocas/Minhoca3Ar.png"
                    iMinhoca4Ar <- loadJuicy "app/imagens/minhocas/Minhoca4Ar.png"
                    iMinhoca0E <- loadJuicy "app/imagens/minhocas/Minhoca0L.png"
                    iMinhoca1E <- loadJuicy "app/imagens/minhocas/Minhoca1L.png"
                    iMinhoca2E <- loadJuicy "app/imagens/minhocas/Minhoca2L.png"
                    iMinhoca3E <- loadJuicy "app/imagens/minhocas/Minhoca3L.png"
                    iMinhoca4E <- loadJuicy "app/imagens/minhocas/Minhoca4L.png"
                    iExplosao <- loadJuicy "app/imagens/Explosao.png"
                    iTiroBazuca <- loadJuicy "app/imagens/tiro_bazuca.png"
                    iMinhocaGifR <- loadJuicy "app/imagens/minhocas/MinhocabaseR.png"
                    iMinhocaGifL <- loadJuicy "app/imagens/minhocas/MinhocabaseL.png"
                    iMinhocaGifAr <- loadJuicy "app/imagens/minhocas/MinhocabaseAr.png"
                    return [iTerra,iRelva,iAgua,iLava,iPedra,iAr,iBazuca,iDinamite,
                            iMina, iBarril,iMinhoca0,iMinhoca1,iMinhoca2,iMinhoca3,iMinhoca4,
                            iJetpack ,iEscavadora,iNuke,iFontPvP,iFontBots,iFontEscolha,iFundoMenu,
                            iFontMenuInicial,iFontJogar,iFontControlos,iFontCreditos,iFontBackarrow,
                            iMinhoca0Ar,iMinhoca1Ar,iMinhoca2Ar,iMinhoca3Ar,iMinhoca4Ar,
                            iMinhoca0E,iMinhoca1E,iMinhoca2E,iMinhoca3E,iMinhoca4E,iExplosao,iTiroBazuca,
                            iMinhocaGifR,iMinhocaGifL,iMinhocaGifAr]
