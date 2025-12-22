module Desenhar where

import Graphics.Gloss
import Graphics.Gloss.Juicy(loadJuicy)
import Worms
import Labs2025 (Estado (mapaEstado, minhocasEstado, objetosEstado, Estado),Posicao,
    Dimensao,Mapa,Terreno(Terra,Agua,Pedra,Ar),Minhoca(Minhoca,vidaMinhoca,posicaoMinhoca),Objeto,VidaMinhoca(Viva,Morta))
import Tarefa0_geral ( dimensaoMatriz,encontraIndiceLista1,encontraPosicaoMatriz1,ePosicaoValida)
import Tarefa4(procuraTerrenos)


margemHUD :: Int
margemHUD = 200
{-desenha as linhas do mapa -}
linhas' :: Int -> Picture
linhas' x = Color black $ Line [(-(fromIntegral (x-margemHUD) / 2 ), 0), (fromIntegral(x - margemHUD)/2,0)]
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
    = Pictures [desenhaEstado' estado (distY,distX) (linhas,colunas) l,
                desenhaLinhas resX posY [0..fromIntegral (linhas+1)] distY,
                desenhaColunas resY posX [0..fromIntegral (colunas+1)] distX
               ]
        where (linhas,colunas) = dimensaoMatriz mapa
desenhaLinhas :: Int -> Float -> [Float] -> Float  -> Picture
desenhaLinhas x posInicial l dist
    = Pictures (map (\h -> translate 0 (posInicial + (h*dist)) (linhas' x)) l ) 
desenhaColunas :: Int-> Float -> [Float] -> Float  -> Picture
desenhaColunas y posInicial l dist
    = Pictures (map (\h -> translate (posInicial + (h*dist)) 0 (colunas' y)) l ) 


desenhaEstado' :: Estado -> (Float,Float) -> Dimensao -> [Picture] -> Picture
desenhaEstado' (Estado{minhocasEstado=lMe,objetosEstado=lOb,mapaEstado=mapa}) dist dime l
    = Pictures [desenhaMapa mapa dist dime l,
                desenhaMinhocas lMe 0 dist dime l , 
                desenhaObjetos lOb dist dime l
               ]
desenhaMinhocas :: [Minhoca] -> Int -> (Float,Float) -> Dimensao -> [Picture] -> Picture
desenhaMinhocas (Minhoca{posicaoMinhoca=Just pos ,vidaMinhoca=Viva _}:t) n distancias dimensao l 
    = Pictures [desenhaPretendido pos distancias dimensao imagem,desenhaMinhocas t (n+1) distancias dimensao l]
        where imagem = encontraIndiceLista1 (10+n) l
desenhaMinhocas (Minhoca{posicaoMinhoca=Just pos ,vidaMinhoca=Morta}:t) n distancias dimensao l 
    = Pictures [desenhaPretendido pos distancias dimensao imagem,desenhaMinhocas t (n+1) distancias dimensao l]
        where imagem = encontraIndiceLista1 7 l
desenhaMinhocas (Minhoca{posicaoMinhoca=Nothing}:t) n dis d l = desenhaMinhocas t (n+1) dis d l
desenhaMinhocas _ _ _ _  _= Blank

desenhaObjetos :: [Objeto] -> (Float,Float) -> Dimensao -> [Picture] -> Picture
desenhaObjetos _ _ _ _ = Blank

desenhaMapa :: Mapa -> (Float,Float) -> Dimensao -> [Picture] -> Picture
desenhaMapa m dis dime l = Pictures [desenhaTerrenos Ar m dis dime l , desenhaTerrenos Agua m dis dime l,
                                    desenhaTerrenos Pedra m dis dime l , desenhaTerrenos Terra m dis dime  l]

desenhaTerrenos :: Terreno -> Mapa -> (Float,Float) -> Dimensao -> [Picture] -> Picture
desenhaTerrenos terreno mapa dist dime l 
    = case terreno of
        Ar -> Pictures (map (\h -> desenhaPretendido h dist dime (encontraIndiceLista1 5 l)) (procuraTerrenos mapa Ar))
        Terra -> Pictures (map (\h -> desenhaTerras h mapa dist dime l) (procuraTerrenos mapa Terra))
        Agua ->  Pictures (map (\h -> desenhaAguas h mapa dist dime l) (procuraTerrenos mapa Agua))
        Pedra -> Pictures (map (\h -> desenhaPretendido h dist dime (encontraIndiceLista1 4 l)) (procuraTerrenos mapa Pedra))

desenhaTerras :: Posicao -> Mapa -> (Float,Float) -> Dimensao -> [Picture] -> Picture
desenhaTerras (x,y) m dist dime l | ePosicaoValida (x-1,y) dime && encontraPosicaoMatriz1 (x-1,y) m == Ar 
                                        = desenhaPretendido (x,y) dist dime (encontraIndiceLista1 1 l)
                                  | otherwise
                                        = desenhaPretendido (x,y) dist dime (encontraIndiceLista1 0 l)
desenhaAguas :: Posicao -> Mapa -> (Float,Float) -> Dimensao -> [Picture] -> Picture
desenhaAguas (x,y) m dist dime l | ePosicaoValida (x-1,y) dime && encontraPosicaoMatriz1 (x-1,y) m == Agua = desenhaPretendido (x,y) dist dime (encontraIndiceLista1 2 l)
                                 | otherwise = desenhaPretendido (x,y) dist dime (encontraIndiceLista1 3 l)

desenhaPretendido :: Posicao -> (Float,Float) -> Dimensao -> Picture -> Picture
desenhaPretendido (p1,p2) (dLinhas,dColunas) (l,c) imagem
    | p1>l || p2>c || p1<0 || p2<0 = Blank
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
