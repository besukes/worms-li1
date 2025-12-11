{-# OPTIONS_GHC -Wno-incomplete-patterns #-}
module Desenhar where

import Graphics.Gloss

import Worms
import Labs2025 (Estado (mapaEstado, minhocasEstado, objetosEstado, Estado))
import Tarefa0_geral ( dimensaoMatriz ) 
import GHC.Float ( float2Int)

margemDireita :: Float
margemDireita = 200



colunas' :: Int -> Picture
colunas' x = Color black $ Line [(-(fromIntegral x / 2 ), 0), (fromIntegral x/2,0)]
linhas' :: Int -> Picture
linhas' y =  Color black $ Line [(0, fromIntegral y / 2), (0, -(fromIntegral y / 2))]




desenhaColunas :: Int -> Float -> Float -> Picture
desenhaColunas numColunas alturaTotal larguraTotal 
    | numColunas < 0 = Blank 
    | otherwise = Pictures (map desenhaLinhaColuna [0 .. numColunas]) 
  where
    distanciaColuna = larguraTotal / fromIntegral numColunas
    posicaoInicial = -(larguraTotal / 2)
    desenhaLinhaColuna :: Int -> Picture
    desenhaLinhaColuna k = 
        let 
            posX = posicaoInicial + (fromIntegral k * distanciaColuna)
        in
            translate posX 0 (linhas' (round larguraTotal)) 

desenhaLinhas :: Int -> Float -> Float -> Picture
desenhaLinhas numLinhas alturaTotal larguraTotal 
    | numLinhas < 0 = Blank 
    | otherwise = Pictures (map desenhaLinhaLinha [0 .. numLinhas])
  where
    distanciaLinha = alturaTotal / fromIntegral numLinhas
    posicaoInicial = -(alturaTotal / 2)
    desenhaLinhaLinha :: Int -> Picture
    desenhaLinhaLinha k = 
        let 
            posY = posicaoInicial + (fromIntegral k * distanciaLinha)
        in
            translate 0 posY (colunas' (round larguraTotal))


--  HUD 

desenhaHUD :: Float -> Float -> Picture
desenhaHUD larguraTotal alturaTotal = 
    let
       -- pega na metade positiva do ecra e sutrai os pixeis que queremos 
        posicaoCentroX = (larguraTotal / 2) - (margemDireita / 2) 
        -- background do hud , cor e rtngulo
        hudBackground = Color (light (light blue)) (rectangleSolid margemDireita alturaTotal)
    in
        translate posicaoCentroX 0 hudBackground

desenha :: Worms -> Picture
desenha (Worms{estadoWorms = Estado{mapaEstado = mapa, minhocasEstado = _, objetosEstado = _}, resolucao = FullScreen}) = 
    pictures[]
desenha (Worms{estadoWorms = Estado{mapaEstado = mapa, minhocasEstado = _, objetosEstado = _}, resolucao = InWindow _ (x,y) _ }) =
  pictures  [
      desenhaHUD larguraTotal alturaTotal, 
      mapaVisual                       
            ]
  where
    (linhas, colunas) = dimensaoMatriz mapa
    larguraTotal :: Float
    larguraTotal = fromIntegral x
    alturaTotal :: Float
    alturaTotal = fromIntegral y
    -- Largura real ocupada pelo mapa
    larguraMapa :: Float
    larguraMapa = larguraTotal - margemDireita
    deslocamentoXMapa :: Float
    deslocamentoXMapa = -(margemDireita / 2)
    -- mapa com linhas e colunas , futuramente imagens de terrenos :)
    mapaVisual :: Picture
    mapaVisual = 
        translate deslocamentoXMapa 0 
            (pictures [
                -- Desenha N+1 colunas dentro da larguraMapa para fazer ilusão de ter todas as colunas , old habits die hard
                desenhaColunas (colunas + 1) alturaTotal larguraMapa, 
                
                -- Desenha N+1 linhas dentro da larguraMapa para fazer ilusão de ter todas as linhas
                desenhaLinhas (linhas + 1) alturaTotal larguraMapa
            ])