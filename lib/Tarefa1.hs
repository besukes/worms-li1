{-|
Module      : Tarefa1
Description : Validação de estados.

Módulo para a realização da Tarefa 1 de LI1\/LP1 em 2025\/26.
-}
module Tarefa1 where

import Labs2025(dimensaoMatriz,eMatrizValida,ePosicaoMatrizValida,ePosicaoValida,encontraPosicaoMatriz1,Direcao(Sudeste, Norte, Sul, Nordeste, Noroeste, Este, Oeste, Sudoeste),Posicao,
 Estado(..),Mapa,Minhoca(..),Objeto(Barril, Disparo, posicaoBarril, posicaoDisparo,direcaoDisparo, tempoDisparo, tipoDisparo, donoDisparo),Terreno(Agua),TipoArma(..),
 VidaMinhoca(Morta, Viva) )
import Tarefa0_2025 (ePosicaoEstadoLivre , ePosicaoMapaLivre,eTerrenoOpaco,testaBarril,minhocaTemDisparo)
------------------------------------------------------------------------------
--cabal clean && rm -rf t1-feedback.tix
--cabal run --enable-coverage t1-feedback
{--./runhpc.sh t1-feedback-}
---------------------------------------------------------------------------------------------------------------------------
                
------------------------------------------------fAux _ p = error "Matriz Vazia"-------------------------------------------------------------------------------
-- |validaObjeto|---
--Funcao responsavel por validar a posicao de um dado objeto , como tambem o tipo de arma ,dono de disparo , tempo de disparo e se este for um disparo valido 
--, i.e, se for um disparo do tipo "dinamite" , "bazuca" ou "mina"
-- testa APENAS se a posicao e opaca e se um barril se encontra a ocupar a mesma posicao ( visto que disparos e minhocas podem se intersecionar)
validaObjeto :: [Objeto] -> Estado -> Int -> Bool
validaObjeto [] _ _= True
validaObjeto ((Barril{posicaoBarril = (i,j)}):t) (Estado{mapaEstado = m ,objetosEstado = (h1:t1), minhocasEstado = minhoca}) tm
        = ePosicaoValida (i,j) (dimensaoMatriz m) && ePosicaoEstadoLivre (i,j) estado1 && validaObjeto t estado2 tm
                where estado1 = Estado{mapaEstado = m ,objetosEstado = t1, minhocasEstado = minhoca}
                      estado2 = Estado{mapaEstado = m ,objetosEstado = t1++[h1], minhocasEstado = minhoca}
validaObjeto ((Disparo{posicaoDisparo = (i,j),tipoDisparo = arma,direcaoDisparo = direction ,tempoDisparo = tempo,donoDisparo = indice}):t) 
                (Estado {mapaEstado = m ,objetosEstado = (_:t1) , minhocasEstado = me}) e
        | arma == Escavadora || arma == Jetpack  = False
        | arma == Bazuca = (tempo==Nothing) && posvalida 
                                && (e>indice && indice>=0) && minhocaTemDisparo Bazuca indice t
                                && (not(eTerrenoOpaco(encontraPosicaoMatriz1 (i,j) m )) 
                                ||( not(ePosicaoMatrizValida origem m) || not(eTerrenoOpaco(encontraPosicaoMatriz1 origem m)))) 
                                && validaObjeto t novoEstado e
        | arma == Mina = (tempo == Nothing || (tempo>=Just 0 && tempo <=Just 2)) 
                    && posvalida
                    && testaposicao && (e>indice && indice>=0) && minhocaTemDisparo Mina indice t && validaObjeto t novoEstado e
        | otherwise = (tempo >=Just 0) && (tempo <= Just 4)
                    && posvalida 
                    && testaposicao && (e>indice && indice>=0) && minhocaTemDisparo Dinamite indice t && validaObjeto t novoEstado e
                where origem = roda180((i,j),direction)
                      posvalida = ePosicaoValida (i,j) (dimensaoMatriz m)
                      testaposicao = ePosicaoMapaLivre (i,j) m && testaBarril(i,j) t1
                      novoEstado = Estado {mapaEstado = m ,objetosEstado = t1 , minhocasEstado = me}
validaObjeto _ _ _ = error "Impossivel parar aqui"
-- | Funcao que verifica a posicao anterior de um projetil
roda180:: (Posicao,Direcao) -> Posicao
roda180((i,j) , dir)| dir == Norte = (i+1,j)
                    | dir == Sul = (i-1,j) 
                    | dir == Nordeste = (i+1,j-1)
                    | dir == Noroeste = (i+1,j+1)
                    | dir == Este  = (i,j-1)
                    | dir == Oeste  = (i,j+1)
                    | dir == Sudeste = (i-1,j-1)
                    | dir == Sudoeste = (i-1,j+1)
                    | otherwise = error "impossivel"
-------- | Funcao que testa se o mapa esta valido---------------------------------------------------------------------------------
testaMapa :: Mapa -> Bool
testaMapa [] = False
testaMapa (h:t) = eMatrizValida (h:t)
--- | Verifica se as minhocas tem uma posicao e vida concordantes com a posicao das mesmas e se estao numa posicao valida 
validaMinhocas :: [Minhoca] -> Estado -> Bool
validaMinhocas [] _ = True
validaMinhocas ((Minhoca{posicaoMinhoca = Nothing,vidaMinhoca = Viva _}):_) _ = False
validaMinhocas ((Minhoca{posicaoMinhoca = Nothing,vidaMinhoca = Morta,
        jetpackMinhoca = m1, escavadoraMinhoca = m2, bazucaMinhoca = m3, minaMinhoca = m4, dinamiteMinhoca = m5}):t)
        Estado{objetosEstado = obEstado , minhocasEstado = (_:t1) ,mapaEstado = mapa} 
                = (m1 >=0 && m2>=0 && m3 >=0 && m4>=0 && m5>=0) && validaMinhocas t e
                where e = Estado{objetosEstado = obEstado , minhocasEstado = t1 ,mapaEstado = mapa}
validaMinhocas ((Minhoca{posicaoMinhoca = Just (i,j),vidaMinhoca = Viva k,
        jetpackMinhoca = m1, escavadoraMinhoca =m2, bazucaMinhoca =m3, minaMinhoca =m4, dinamiteMinhoca =m5}):t1) 
        Estado{objetosEstado = obEstado , minhocasEstado = (_:t) ,mapaEstado = mapa} 
                = ePosicaoValida(i,j) (dimensaoMatriz mapa) && encontraPosicaoMatriz1(i,j) mapa /= Agua
                && ePosicaoEstadoLivre (i,j) estado && m1 >=0 && m2>=0 && m3 >=0 && m4>=0 && m5>=0
                && (k <= 100) && (k >=0) && validaMinhocas t1 estado
                        where estado = Estado{objetosEstado = obEstado , minhocasEstado = t,mapaEstado = mapa} 
validaMinhocas ((Minhoca{posicaoMinhoca = Just (i,j),
        vidaMinhoca = Morta,jetpackMinhoca = m1, escavadoraMinhoca =m2, bazucaMinhoca =m3, minaMinhoca =m4, dinamiteMinhoca =m5}):k) 
        Estado{objetosEstado = obEstado , minhocasEstado = (_:t1) ,mapaEstado = mapa} 
                = ePosicaoValida (i,j) (dimensaoMatriz mapa) && ePosicaoEstadoLivre (i,j) estado && 
                 m1 >=0 && m2>=0 && m3 >=0 && m4>=0 && m5>=0 && validaMinhocas k estado
                        where estado = Estado{objetosEstado = obEstado , minhocasEstado = t1,mapaEstado = mapa} 
validaMinhocas _ _ = error "Impossivel parar aqui"
--------------------------------------------------------------------------------------------------------------------------------------
-- | Função principal da Tarefa 1. Recebe um estado e retorna se este é válido ou não.
validaEstado :: Estado -> Bool
validaEstado Estado{objetosEstado=[] , minhocasEstado = [] , mapaEstado = m} 
        =testaMapa m
validaEstado estado@Estado{objetosEstado = [],minhocasEstado = lMinhoca , mapaEstado =m}
        = testaMapa m && validaMinhocas lMinhoca estado
validaEstado estado@Estado{objetosEstado = lObjeto,minhocasEstado = [] , mapaEstado =m} 
        = testaMapa m 
        && validaObjeto lObjeto estado 0
validaEstado estado@(Estado{objetosEstado = lObjetos, minhocasEstado = lMinhoca ,mapaEstado = m})
        = testaMapa m 
        && validaObjeto lObjetos estado (length lMinhoca)
        && validaMinhocas lMinhoca estado