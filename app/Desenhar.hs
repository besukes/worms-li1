{-# OPTIONS_GHC -Wno-incomplete-patterns #-}
module Desenhar where

import Graphics.Gloss

import Worms
import Labs2025 (Estado (mapaEstado, minhocasEstado, objetosEstado, Estado))
import Tarefa0_geral ( dimensaoMatriz ) 

margemDireita :: Float
margemDireita = 200
margemHUD :: Int
margemHUD = 200


{-desenha as linhas do mapa -}
linhas' :: Int -> Picture
linhas' x = Color black $ Line [(-(fromIntegral x / 2 ), 0), (fromIntegral(x - margemHUD)/2,0)]
{-desenha as colunas do mapa -}
colunas' :: Int -> Picture
colunas' y =  Color black $ Line [(0, fromIntegral y / 2), (0, -(fromIntegral y / 2))]

desenha :: Worms -> Picture
desenha (Worms{estadoWorms = Estado{mapaEstado = mapa, minhocasEstado = _, 
               objetosEstado = _}, resolucao = InWindow _ (x,y) _ 
               }
        ) 
        = Pictures [desenhaHUD (fromIntegral x) (fromIntegral y), 
                    translate (-100) 0 (desenhaMapa (x,y) (posX,posY) (u1,u2) (distY,distX))
                     ]
    where (u1,u2) = dimensaoMatriz mapa
          posX :: Float
          posX = -(fromIntegral (x-margemHUD)/2)
          posY :: Float
          posY = -(fromIntegral y/2)
          distY :: Float
          distY = fromIntegral y / fromIntegral(u1+1)
          distX :: Float
          distX = (fromIntegral x-fromIntegral margemHUD) / fromIntegral(u2+1)
desenhaMapa :: (Int,Int) -> (Float,Float) -> (Int,Int) -> (Float,Float) -> Picture
desenhaMapa (resX,resY) (posX,posY) (linhas,colunas) (distY,distX)
    = Pictures [desenhaLinhas resX posY [0..fromIntegral (linhas+1)] distY,
                desenhaColunas resY posX [0..fromIntegral (colunas+1)] distX]
desenhaLinhas :: Int -> Float -> [Float] -> Float  -> Picture
desenhaLinhas x posInicial l dist
    = Pictures (map (\h -> translate 0 (posInicial + (h*dist)) (linhas' x)) l ) 
desenhaColunas :: Int-> Float -> [Float] -> Float  -> Picture
desenhaColunas y posInicial l dist
    = Pictures (map (\h -> translate (posInicial + (h*dist)) 0 (colunas' y)) l ) 
desenhaHUD :: Float -> Float -> Picture
desenhaHUD larguraTotal alturaTotal = 
    let
       -- pega na metade positiva do ecra e sutrai os pixeis que queremos 
        posicaoCentroX = (larguraTotal-margemDireita) / 2
        -- background do hud , cor e rtngulo
        hudBackground = Color (light (light blue)) (rectangleSolid margemDireita alturaTotal)
    in
        translate posicaoCentroX 0 hudBackground