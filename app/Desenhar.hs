module Desenhar where

import Graphics.Gloss
import Graphics.Gloss.Juicy(loadJuicy)
import Worms
import Labs2025 (Estado (mapaEstado, minhocasEstado, objetosEstado, Estado),Posicao,Terreno,Dimensao)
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
desenha _ = Blank
desenhaMapa :: (Int,Int) -> (Float,Float) -> (Int,Int) -> (Float,Float) -> Picture
desenhaMapa (resX,resY) (posX,posY) (linhas,colunas) (distY,distX)
    = Pictures [desenhaLinhas resX posY [0..fromIntegral (linhas+1)] distY,
                desenhaColunas resY posX [0..fromIntegral (colunas+1)] distX,
                desenhaTerreno (6,9) (distY,distX) (linhas,colunas)]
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

desenhaTerreno :: Posicao -> (Float,Float) -> Dimensao -> Picture
desenhaTerreno (p1,p2) (dLinhas,dColunas) (l,c) 
    | p1>l || p2>c = Blank
    | otherwise =  translate (fromIntegral difX*dColunas + k1*sinalX) 
                             (fromIntegral difY*dLinhas + k2) 
                             (Color black (rectangleSolid dColunas dLinhas))
        where k1 = if even c then 0 else dColunas/2
              k2 = if even l then 0 else dLinhas/2
              difX = p2 - div c 2
              difY = div l 2 - p1
              sinalX = if difX > 0 then 1 else -1