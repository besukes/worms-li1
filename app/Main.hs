module Main where

import Graphics.Gloss
import Graphics.Gloss.Juicy(loadJuicy)

import Desenhar
import Eventos
import Worms
import Tempo
import Text.Read


fundo :: Color
fundo = dark (dark blue)

-- | Função principal que invoca o Gloss para correr o jogo.
main :: IO ()
main = do putStrLn "Escolhe a resolução desejada para jogar:"
          putStrLn "1) 1280x720 (720p)"
          putStrLn "2) 1600x900 (HD)"
          putStrLn "3) 2560x1440 (QHD)"
          putStrLn "4) 3840x2160 (4K)"
          putStrLn ""
          putStrLn "DEFAULT) 1920x1080 (FULL HD)"
          putStr "> "
          res <- getLine
          let janela = case res of
                        "1" -> InWindow "Worms" (1280,720) (0,0)
                        "2" -> InWindow "Worms" (1600,900) (0,0)
                        "3" -> InWindow "Worms" (2560,1440) (0,0)
                        "4" -> InWindow "Worms" (3840,2160) (0,0)
                        _ -> InWindow "Worms" (1920,1080) (0,0)
          putStrLn "Insere o framerate desejado (default: 60): " 
          opcao <- getLine
          let fps :: Int = case readMaybe opcao of
                            Just n -> n
                            Nothing -> 60
          l <- todasAsImagens
          let listaImagens = maybeToPicture l
          let initialState = Worms {estadoWorms = estadoTeste, resolucao = janela, framerate = fps, 
                                   gravidade = 1,imagens = listaImagens ,jogador = 0
                                   }
          play janela 
               fundo
               1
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
todasAsImagens = do iTerra <- loadJuicy "/home/beto/2025l1g057/app/imagens/Terra.png"
                    iRelva <- loadJuicy "/home/beto/2025l1g057/app/imagens/Relva.png"
                    iAgua <- loadJuicy "/home/beto/2025l1g057/app/imagens/Agua.png"
                    iAguaSuperficie <- loadJuicy "/home/beto/2025l1g057/app/imagens/AguaS.png"
                    iPedra <- loadJuicy "/home/beto/2025l1g057/app/imagens/Pedra.png"
                    iAr <- loadJuicy "/home/beto/2025l1g057/app/imagens/Ar1.png"
                    iBazuca <- loadJuicy "/home/beto/2025l1g057/app/imagens/Bazuca.png"
                    iDinamite <- loadJuicy "/home/beto/2025l1g057/app/imagens/Dinamite.png"
                    iMina <- loadJuicy "/home/beto/2025l1g057/app/imagens/Mina.png"
                    iBarril <- loadJuicy "/home/beto/2025l1g057/app/imagens/Barril.png"
                    iMinhoca0 <- loadJuicy "/home/beto/2025l1g057/app/imagens/minhocas/Minhoca0.png"
                    iMinhoca1 <- loadJuicy "/home/beto/2025l1g057/app/imagens/minhocas/Minhoca1.png"
                    iMinhoca2 <- loadJuicy "/home/beto/2025l1g057/app/imagens/minhocas/Minhoca2.png"
                    iMinhoca3 <- loadJuicy "/home/beto/2025l1g057/app/imagens/minhocas/Minhoca3.png"
                    iMinhoca4 <- loadJuicy "/home/beto/2025l1g057/app/imagens/minhocas/Minhoca4.png"
                    iJetpack <- loadJuicy "/home/beto/2025l1g057/app/imagens/Jetpack.png"
                    iEscavadora <- loadJuicy "/home/beto/2025l1g057/app/imagens/Escavadora.png"
                    iNuke <- loadJuicy "/home/beto/2025l1g057/app/imagens/NUKE.png"
                    return [iTerra,iRelva,iAgua,iAguaSuperficie,iPedra,iAr,iBazuca,iDinamite,iMina,
                            iBarril,iMinhoca0,iMinhoca1,iMinhoca2,iMinhoca3,iMinhoca4,iJetpack,iEscavadora,iNuke]