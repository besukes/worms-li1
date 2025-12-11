module Desenhar where

import Graphics.Gloss

import Worms
import Labs2025 (Estado (mapaEstado, minhocasEstado, objetosEstado, Estado))
import Tarefa0_geral ( dimensaoMatriz ) 

desenhalinhas :: Int  -> Float  -> Float  -> Picture
desenhalinhas n largura altura 
  | n <= 0    = Blank
  | otherwise = Pictures $ map mkLine [1 .. n]
  where
    mkLine k = Color black $ Line [(x, altura), (x, -altura)]
      where x = (largura * (fromIntegral k / fromIntegral n)) - (largura / 2)

-- para definir a width e height da janela
desenhacolunas :: Int -> Picture
desenhacolunas n = desenhalinhas n 1620 1080

-- | Função que desenha o estado do jogo no Gloss.
desenha :: Worms -> Picture
desenha (Worms{estadoWorms = Estado{mapaEstado = mapa, minhocasEstado = _, objetosEstado = _}}) = desenhacolunas colunas
  where
    (_, colunas) = dimensaoMatriz mapa
