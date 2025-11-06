{-|
Module      : Tarefa3
Description : Avançar tempo do jogo.

Módulo para a realização da Tarefa 3 de LI1\/LP1 em 2025\/26.
-}

module Tarefa3 where

import Data.Either

import Labs2025
import Tarefa1(validaEstado)
import Tarefa0_2025(estaNoAr,ePosicaoEstadoLivre,roda45,testaBarril,eTerrenoOpaco)

type Dano = Int
type Danos = [(Posicao,Dano)]

-- | Função principal da Tarefa 3. Avanço o estado do jogo um tick.
avancaEstado :: Estado -> Estado
avancaEstado e@(Estado mapa objetos minhocas) = foldr aplicaDanos e' danoss
    where
    minhocas' = map (uncurry $ avancaMinhoca e) (zip [0..] minhocas)
    (objetos',danoss) = partitionEithers $ map (uncurry $ avancaObjeto e) (zip [0..] objetos)
    e' = Estado mapa objetos' minhocas'
--------------------------------------------------------------------------------------------------

---------------------------------------------------------------------------------------------
-- | Para um dado estado, dado o índice de uma minhoca na lista de minhocas e o estado dessa minhoca, retorna o novo estado da minhoca no próximo tick.
avancaMinhoca :: Estado -> NumMinhoca -> Minhoca -> Minhoca
avancaMinhoca estado@Estado{objetosEstado = _ , minhocasEstado = _ ,mapaEstado = mapa} _ minhoca
    | validaEstado estado = funcaoAvanca minhoca mapa
    | otherwise = minhoca
         where  dim = dimensaoMatriz mapa
                funcaoAvanca :: Minhoca -> Mapa -> Minhoca
                funcaoAvanca minhoca1@Minhoca{posicaoMinhoca = Nothing,vidaMinhoca = Morta} _= minhoca1
                funcaoAvanca minhoca1@Minhoca{posicaoMinhoca = Just (i,j),vidaMinhoca = Viva k
                            ,jetpackMinhoca = m1,escavadoraMinhoca =m2,
                            dinamiteMinhoca =m3 ,minaMinhoca = m4,bazucaMinhoca = m5} m
                    | estaNoAr m (i,j)= if ePosicaoValida (i+1,j) dim 
                                            then Minhoca{posicaoMinhoca = Just (i+1,j),vidaMinhoca = Viva k
                                                        ,jetpackMinhoca = m1,escavadoraMinhoca =m2,
                                                        dinamiteMinhoca =m3 ,minaMinhoca = m4,bazucaMinhoca = m5}
                                        else Minhoca{posicaoMinhoca = Nothing,vidaMinhoca = Morta
                                                            ,jetpackMinhoca = m1,escavadoraMinhoca =m2,
                                                            dinamiteMinhoca =m3 ,minaMinhoca = m4,bazucaMinhoca = m5}
                    | otherwise = minhoca1
                funcaoAvanca minhoca1@Minhoca{posicaoMinhoca = Just (i,j),vidaMinhoca = Morta
                                            ,jetpackMinhoca = m1,escavadoraMinhoca =m2,
                                            dinamiteMinhoca =m3 ,minaMinhoca = m4,bazucaMinhoca = m5} m
                    | estaNoAr m (i,j) = if ePosicaoValida (i+1,j) dim 
                                                then Minhoca{posicaoMinhoca = Just (i+1,j),vidaMinhoca = Morta
                                                        ,jetpackMinhoca = m1,escavadoraMinhoca =m2,
                                                        dinamiteMinhoca =m3 ,minaMinhoca = m4,bazucaMinhoca = m5}
                                        else Minhoca{posicaoMinhoca = Nothing,vidaMinhoca = Morta
                                                    ,jetpackMinhoca = m1,escavadoraMinhoca =m2,
                                                    dinamiteMinhoca =m3 ,minaMinhoca = m4,bazucaMinhoca = m5}
                    | otherwise = minhoca1
                funcaoAvanca _ _ = error "impossible"
---------------------------------------------------------------------------------------------------------------------------
-------------------------------------------------------------------------------------------------------------------------
----------------------------------------------------------------------------------------------------------------
explode :: Objeto  -> Int -> Int -> Int -> Danos
explode Barril{posicaoBarril=(x,y)} n lim diametro
    = ((x,y),10*diametro):explodeAux (x,y) n lim diametro 
explode Disparo{posicaoDisparo=(x,y)} n danos lim 
    = ((x,y),10*n):explodeAux (x,y) n danos lim
explodeAux :: Posicao -> Int -> Int -> Int -> Danos 
explodeAux (x1,y1) indice limite diametro 
    | limite > indice = 
            (pos1,danoCausado1):(pos2,danoCausado1):(pos3,danoCausado1):(pos4,danoCausado1):
            (pos5,danoCausado2):(pos6,danoCausado2):(pos7,danoCausado2):(pos8,danoCausado2):explodeAux (x1,y1) (indice+1) limite (diametro-indice+1)
    | limite == indice = [((x1+indice,y1),danoCausado1),((x1-indice,y1),danoCausado1),((x1,y1-indice),danoCausado1),((x1,y1+indice),danoCausado1)]
    | otherwise = []
         where  danoCausado1 = (diametro-2)*10
                danoCausado2 = (diametro-3)*10
                pos1 = movePosicao Norte (x1,y1)
                pos2 = movePosicao Sul (x1,y1)
                pos3 = movePosicao Este (x1,y1)
                pos4 = movePosicao Oeste (x1,y1)
                pos5 = movePosicao Nordeste (x1,y1)
                pos6 = movePosicao Noroeste (x1,y1)
                pos7 = movePosicao Sudeste (x1,y1)
                pos8 = movePosicao Sudoeste (x1,y1)
--------------------------------------------------------------------------------------------------------------------------
-- | Para um dado estado, dado o índice de um objeto na lista de objetos e o estado desse objeto, retorna o novo estado do objeto no próximo tick ou, caso o objeto expluda, uma lista de posições afetadas com o dano associado.
avancaObjeto :: Estado -> NumObjeto -> Objeto -> Either Objeto Danos
avancaObjeto estado@Estado{objetosEstado = _ , minhocasEstado = _ ,mapaEstado = mapa} _ 
    ob@Disparo{direcaoDisparo=dir,posicaoDisparo=pos,tipoDisparo=arma,tempoDisparo=Nothing,donoDisparo=n}
    | validaEstado estado = case arma of
                            Bazuca-> if ePosicaoEstadoLivre pos estado then 
                                        if ePosicaoValida proxPos dim then 
                                            Left (Disparo{direcaoDisparo=dir,posicaoDisparo=proxPos,tipoDisparo=arma,tempoDisparo=Nothing,donoDisparo=n})
                                        else Right []
                                     else Right(explode ob 1 2 5)
                            Mina->  Left (Disparo{direcaoDisparo=dir,posicaoDisparo=pos,tipoDisparo=arma,tempoDisparo=Just 2,donoDisparo=n})   
                            _ -> error "impossivel"                
    | otherwise = Left ob
                    where proxPos = movePosicao dir pos
                          dim = dimensaoMatriz mapa
avancaObjeto estado@Estado{objetosEstado = lob , minhocasEstado = _ ,mapaEstado = mapa} _ 
    ob@Disparo{direcaoDisparo=dir,posicaoDisparo=pos,tipoDisparo=arma,tempoDisparo=Just k,donoDisparo=n}
    | validaEstado estado = case arma of
                            Dinamite-> if k==0 then Right(explode ob 1 3 7)
                                       else if ePosicaoValida proxPos dim then
                                                if estaNoAr mapa pos && testaBarril proxPos lob && not(eTerrenoOpaco (encontraPosicaoMatriz1 proxPos mapa))
                                                     then Left Disparo{direcaoDisparo=dirNova
                                                                        ,posicaoDisparo=posNova
                                                                        ,tipoDisparo=arma
                                                                        ,tempoDisparo=Just (k-1)
                                                                        ,donoDisparo=n}
                                                else Left Disparo{direcaoDisparo=Norte
                                                                  ,posicaoDisparo=pos
                                                                  ,tipoDisparo=arma
                                                                  ,tempoDisparo=Just (k-1)
                                                                  ,donoDisparo=n}
                                            else Right []
                            Mina->  if k==0 then Right(explode ob 1 1 3)
                                     else if ePosicaoValida proxPos dim then
                                                if estaNoAr mapa pos && testaBarril proxPos lob && not(eTerrenoOpaco (encontraPosicaoMatriz1 proxPos mapa))
                                                     then Left Disparo{direcaoDisparo= Norte
                                                                      ,posicaoDisparo=movePosicao Sul pos
                                                                      ,tipoDisparo=arma
                                                                      ,tempoDisparo=Just (k-1)
                                                                      ,donoDisparo=n}
                                                else Left Disparo{direcaoDisparo=Norte
                                                                  ,posicaoDisparo=pos
                                                                  ,tipoDisparo=arma
                                                                  ,tempoDisparo=Just (k-1)
                                                                  ,donoDisparo=n}
                                            else Right []
                            _ -> error "impossivel"                 
    | otherwise = Left ob
                where (posNova,dirNova) = roda45(pos,dir)
                      proxPos = movePosicao dir pos
                      dim = dimensaoMatriz mapa
avancaObjeto estado@Estado{objetosEstado = _, minhocasEstado = _ ,mapaEstado = mapa} _
    ob@Barril {posicaoBarril=pos,explodeBarril = bool}
    | validaEstado estado = if bool then Right (explode ob 1 2 5)
                            else    if estaNoAr mapa pos then Left Barril{posicaoBarril=pos,explodeBarril=True}
                                    else Left ob 
    | otherwise = Left ob
---------------------------------------------------------------------------------------------------
-- | Para uma lista de posições afetadas por uma explosão, recebe um estado e calcula o novo estado em que esses danos são aplicados.
aplicaDanos :: Danos -> Estado -> Estado
aplicaDanos _ _ = undefined