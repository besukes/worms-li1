module Desenhar where

import Graphics.Gloss
import Graphics.Gloss.Juicy(loadJuicy)
import Worms
import Labs2025 (Estado (mapaEstado, minhocasEstado, objetosEstado, Estado),Posicao,
    Dimensao,Mapa,Terreno(Terra,Agua,Pedra),Minhoca,Objeto)
import Tarefa0_geral ( dimensaoMatriz ) 
import Tarefa4(procuraTerrenos)


margemHUD :: Int
margemHUD = 200
{-desenha as linhas do mapa -}
linhas' :: Int -> Picture
linhas' x = Color black $ Line [(-(fromIntegral x / 2 ), 0), (fromIntegral(x - margemHUD)/2,0)]
{-desenha as colunas do mapa -}
colunas' :: Int -> Picture
colunas' y =  Color black $ Line [(0, fromIntegral y / 2), (0, -(fromIntegral y / 2))]



desenha :: Worms -> Picture
desenha (Worms{estadoWorms = estado@Estado{mapaEstado = mapa, minhocasEstado = _, 
               objetosEstado = _}, resolucao = InWindow _ (x,y) _ , imagens = l
               }
        )
        = Pictures [desenhaHUD (fromIntegral x) (fromIntegral y), 
                    translate (-100) 0 (desenhaEstado (x,y) (posX,posY) estado (distY,distX) l)
                   ]
    where posX :: Float
          posX = -(fromIntegral (x-margemHUD)/2)
          posY :: Float
          posY = -(fromIntegral y/2)
          distY :: Float
          distY = fromIntegral y / fromIntegral(u1+1)
          distX :: Float
          distX = (fromIntegral x-fromIntegral margemHUD) / fromIntegral(u2+1)
          (u1,u2) = dimensaoMatriz mapa
desenha _ = Blank


desenhaEstado :: (Int,Int) -> (Float,Float) -> Estado -> (Float,Float) -> [Picture] -> Picture
desenhaEstado (resX,resY) (posX,posY) estado@Estado{mapaEstado=mapa} (distY,distX) l
    = Pictures [desenhaLinhas resX posY [0..fromIntegral (linhas+1)] distY,
                desenhaColunas resY posX [0..fromIntegral (colunas+1)] distX,
                desenhaEstado' estado (distY,distX) (linhas,colunas) l]
        where (linhas,colunas) = dimensaoMatriz mapa
desenhaLinhas :: Int -> Float -> [Float] -> Float  -> Picture
desenhaLinhas x posInicial l dist
    = Pictures (map (\h -> translate 0 (posInicial + (h*dist)) (linhas' x)) l ) 
desenhaColunas :: Int-> Float -> [Float] -> Float  -> Picture
desenhaColunas y posInicial l dist
    = Pictures (map (\h -> translate (posInicial + (h*dist)) 0 (colunas' y)) l ) 


desenhaEstado' :: Estado -> (Float,Float) -> Dimensao -> [Picture] -> Picture
desenhaEstado' (Estado{minhocasEstado=lMe,objetosEstado=lOb,mapaEstado=mapa}) dist dime l
    = Pictures [desenhaMinhocas lMe dist dime l , 
                desenhaObjetos lOb dist dime l , 
                desenhaMapa mapa dist dime l
               ]
desenhaMinhocas :: [Minhoca] -> (Float,Float) -> Dimensao -> [Picture] -> Picture
desenhaMinhocas _ _ _ _ = Blank
desenhaObjetos :: [Objeto] -> (Float,Float) -> Dimensao -> [Picture] -> Picture
desenhaObjetos _ _ _ _ = Blank
desenhaMapa :: Mapa -> (Float,Float) -> Dimensao -> [Picture] -> Picture
desenhaMapa _ _ _ _ = Blank
desenhaPretendido :: Posicao -> (Float,Float) -> Dimensao -> Picture -> Picture
desenhaPretendido (p1,p2) (dLinhas,dColunas) (l,c) imagem
    | p1>l || p2>c = Blank
    | otherwise = translate (fromIntegral difX*dColunas - k1) 
                            (fromIntegral difY*dLinhas + k2) 
                            (Scale (dColunas/80) (dLinhas/80) imagem)
        where k1 = if even c then 0 else dColunas/2
              k2 = if even l then 0 else dLinhas/2
              difX = p2 - div c 2
              difY = div l 2 - p1


desenhaHUD :: Float -> Float -> Picture
desenhaHUD larguraTotal alturaTotal = 
    let
       -- pega na metade positiva do ecra e sutrai os pixeis que queremos 
        posicaoCentroX = (larguraTotal-margemDireita) / 2
        -- background do hud , cor e rtngulo
        hudBackground = Color (light (light blue)) (rectangleSolid margemDireita alturaTotal)
    in
        translate posicaoCentroX 0 hudBackground
            where margemDireita = fromIntegral margemHUD
