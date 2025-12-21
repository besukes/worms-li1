module Main where

import Graphics.Gloss
import Graphics.Gloss.Juicy(loadJuicy)

import Desenhar
import Eventos
import Worms
import Tempo
import Text.Read


fundo :: Color
fundo = white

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
          let initialState = Worms {estadoWorms = estado8, resolucao = janela, framerate = fps, 
                                   gravidade = 9.8,imagens = listaImagens
                                   }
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
todasAsImagens = do iTerra <- loadJuicy "/home/beto/2025l1g057/app/imagens/Terra.png"
                    iRelva <- loadJuicy "/home/beto/2025l1g057/app/imagens/Relva.png"
                    iAgua <- loadJuicy "/home/beto/2025l1g057/app/imagens/Agua.png"
                    iPedra <- loadJuicy "/home/beto/2025l1g057/app/imagens/Pedra.png"
                    iAr <- loadJuicy "/home/beto/2025l1g057/app/imagens/Ar.png"
                    iBazuca <- loadJuicy "/home/beto/2025l1g057/app/imagens/Bazuca.png"
                    iDinamite <- loadJuicy "/home/beto/2025l1g057/app/imagens/Dinamite.png"
                    iMina <- loadJuicy "/home/beto/2025l1g057/app/imagens/Mina.png"
                    iBarril <- loadJuicy "/home/beto/2025l1g057/app/imagens/Barril.png"
                    iMinhoca <- loadJuicy "/home/beto/2025l1g057/app/imagens/Minhoca.png"
                    iJetpack <- loadJuicy "/home/beto/2025l1g057/app/imagens/Jetpack.png"
                    iEscavadora <- loadJuicy "/home/beto/2025l1g057/app/imagens/Escavadora.png"
                    return [iTerra,iRelva,iAgua,iPedra,iAr,iBazuca,iDinamite,iMina,
                            iBarril,iMinhoca,iJetpack,iEscavadora]