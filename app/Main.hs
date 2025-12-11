module Main where

import Graphics.Gloss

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
          putStrLn "3) 1920x1080 (FULL HD)"
          putStrLn "4) 2560x1440 (QHD)"
          putStrLn "5) 3840x2160 (4K)"
          putStrLn ""
          putStrLn "0) Fullscreen"
          putStr "> "
          res <- getLine
          let janela = case res of
                        "1" -> InWindow "Worms" (1280,720) (0,0)
                        "2" -> InWindow "Worms" (1600,900) (0,0)
                        "3" -> InWindow "Worms" (1920,1080) (0,0)
                        "4" -> InWindow "Worms" (2560,1440) (0,0)
                        "5" -> InWindow "Worms" (3840,2160) (0,0)
                        _ -> FullScreen
          putStrLn "Insere o framerate desejado (default: 60): " 
          opcao <- getLine
          let fps :: Int = case readMaybe opcao of
                            Just n -> n
                            Nothing -> 60
                            
          let initialState = Worms {estadoWorms = estado8, resolucao = janela, framerate = fps, gravidade = 9.8}
          
          play janela 
               fundo
               fps
               initialState 
               desenha 
               reageEventos 
               reageTempo
