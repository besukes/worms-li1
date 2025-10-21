
{-|
Module      : Tarefa1
Description : Validação de estados.

Módulo para a realização da Tarefa 1 de LI1\/LP1 em 2025\/26.
-}
module Tarefa1 where

import Labs2025
import Tarefa0_2025 (ePosicaoEstadoLivre , ePosicaoMapaLivre,eTerrenoOpaco)
import Tarefa0_geral(encontraPosicaoMatriz1)


estadosUnidos :: Estado
estadosUnidos = Estado {objetosEstado = [] , minhocasEstado = [] ,mapaEstado = [[Ar,Ar,Ar],[Terra,Pedra,Terra]]}
-----------------------------------------------------------------------------------------------------------------------
quickSrt :: Ord b =>[(a,b)] -> [(a,b)]
quickSrt [] = []
quickSrt [(a,b)] = [(a,b)]
quickSrt ((a,b):(e,es):t) | b>=es = (e,es):quickSrt((a,b):t)
                          | otherwise = (a,b):quickSrt((e,es):t)
---------------------------------------------------------------------------------------------------------------------------
testaMapa :: Mapa -> Bool
testaMapa [] = False
testaMapa (h:t) | eMatrizValida (h:t) = True
                | otherwise = False
---------------------------------------------------------------------------------------------------------------------------------
validaObjeto :: Objeto -> Estado -> Bool
validaObjeto (Barril {posicaoBarril = (i,j)}) Estado {mapaEstado = m ,objetosEstado = b , minhocasEstado = l} 
        = ePosicaoValida (i,j) (dimensaoMatriz m) && ePosicaoEstadoLivre (i,j) estado
                where estado = Estado {mapaEstado = m ,objetosEstado = b , minhocasEstado = l}
validaObjeto (Disparo {posicaoDisparo =(i,j),tipoDisparo = k,direcaoDisparo = direction ,tempoDisparo = tempo}) Estado {mapaEstado = m ,objetosEstado = b , minhocasEstado = l}
        | k == Escavadora || k == Jetpack = False
        | k == Bazuca  = tempo==Nothing 
                    && not (eTerrenoOpaco(encontraPosicaoMatriz1 (i,j) m)) 
                    && not (eTerrenoOpaco(encontraPosicaoMatriz1 (roda180((i,j),direction)) m))
        | k==Mina = (tempo == Nothing || (tempo>=Just 0 && tempo <=Just 2)) 
                    && ePosicaoValida (i,j) (dimensaoMatriz m) 
                    && ePosicaoEstadoLivre (i,j) estado
        | otherwise = tempo >=Just 0 && tempo<= Just 4 
                    && ePosicaoValida (i,j) (dimensaoMatriz m) 
                    && ePosicaoEstadoLivre (i,j) estado
                where estado = Estado {mapaEstado = m ,objetosEstado = b , minhocasEstado = l}
validaListaObjeto :: [Objeto] -> Estado -> Bool
validaListaObjeto [] _ = True
validaListaObjeto (h:t) e = validaObjeto h e && validaListaObjeto t e 

validaDisparo :: [Minhoca] -> [Objeto] -> Bool
validaDisparo [] (Disparo{}:_) = False
validaDisparo [] (Barril{}:t) = validaDisparo [] t
validaDisparo _ [] = True
validaDisparo (h:t) (Barril{}:t1) = validaDisparo (h:t) t1
validaDisparo (h:t) ((Disparo{ posicaoDisparo , direcaoDisparo ,tipoDisparo = arma , tempoDisparo , donoDisparo= indice}):t2)
        | verificaIndice (length (h:t) -1) lista && arma == Dinamite = fAux (quickSrt(fParaPar lista))
        | verificaIndice (length (h:t) -1) lista && arma == Mina = fAux (quickSrt(fParaPar lista))
        | verificaIndice (length (h:t) -1) lista && arma == Bazuca = fAux (quickSrt(fParaPar lista))
        | otherwise = False
   where lista = (Disparo{ posicaoDisparo , direcaoDisparo ,tipoDisparo = arma , tempoDisparo , donoDisparo= indice}):t2
         verificaIndice :: Int -> [Objeto] -> Bool
         verificaIndice 0 [_] = True
         verificaIndice _ [] = True
         verificaIndice o (Barril{}:t5) = verificaIndice o t5
         verificaIndice tamanho ((Disparo{donoDisparo = k}):p) = tamanho > k && verificaIndice tamanho p
         fParaPar :: [Objeto] -> [(TipoArma,NumMinhoca)]
         fParaPar [] = []
         fParaPar((Barril{}:t6)) = fParaPar t6
         fParaPar ((Disparo{donoDisparo= indice1 , tipoDisparo = arma1}):t3) = (arma1,indice1):fParaPar t3
         fAux :: [(TipoArma,NumMinhoca)] -> Bool
         fAux [] = True
         fAux [(_,_)] = True
         fAux ((x,y):(x1,y1):t1) | y==y1 && x==x1 = False
                                 | otherwise = fAux((x1,y1):t1)

roda180:: (Posicao,Direcao) -> Posicao
roda180((i,j) , dir)| dir == Norte = (i,j-1)
                    | dir == Sul = (i,j+1) 
                    | dir == Nordeste = (i-1,j-1)
                    | dir == Noroeste = (i+1,j-1)
                    | dir == Este  = (i-1,j)
                    | dir == Oeste  = (i+1,j)
                    | dir == Sudeste = (i-1,j+1)
                    | otherwise =  (i+1,j+1)

--------------------------------------------------------------------------------------------------------------------------------------------

validaMinhocas :: [Minhoca] -> Estado -> Bool
validaMinhocas [] _ = False
validaMinhocas ((Minhoca{posicaoMinhoca = Nothing,vidaMinhoca = Viva _}):_) _ = False
validaMinhocas ((Minhoca{posicaoMinhoca = Nothing,vidaMinhoca = Morta}):_) _ = True
validaMinhocas ((Minhoca{posicaoMinhoca = Just (i,j),vidaMinhoca = Viva k}):_) Estado{objetosEstado = obEstado , minhocasEstado = mEstado ,mapaEstado = mapa} 
                | encontraPosicaoMatriz1(i,j) mapa == Agua = False
                | otherwise = ePosicaoValida(i,j) (dimensaoMatriz mapa) && ePosicaoEstadoLivre (i,j) estado && (k <= 100) && k >0
        where estado = Estado{objetosEstado = obEstado , minhocasEstado = mEstado,mapaEstado = mapa} 
validaMinhocas ((Minhoca{posicaoMinhoca = Just (i,j),vidaMinhoca = Morta}):_) Estado{objetosEstado = _ , minhocasEstado = _ ,mapaEstado = mapa} 
                | encontraPosicaoMatriz1 (i,j) mapa == Agua = True
                | otherwise = False

validaMunicaoMinhocas :: [Minhoca] -> Bool
validaMunicaoMinhocas [] = True
validaMunicaoMinhocas ((Minhoca {jetpackMinhoca = m1, escavadoraMinhoca =m2, bazucaMinhoca =m3, minaMinhoca =m4, dinamiteMinhoca =m5}):t) 
        = m1 >=0 && m2>=0 && m3 >=0 && m4>=0 && m5>=0 && validaMunicaoMinhocas t
--------------------------------------------------------------------------------------------------------------------------------------
-- | Função principal da Tarefa 1. Recebe um estado e retorna se este é válido ou não.
validaEstado :: Estado -> Bool
validaEstado Estado{objetosEstado=[] , minhocasEstado = [] , mapaEstado = m} 
        =testaMapa m
validaEstado Estado{objetosEstado = [],minhocasEstado = lMinhoca , mapaEstado =m}
                = testaMapa m && validaMinhocas lMinhoca Estado{objetosEstado = [],minhocasEstado = lMinhoca , mapaEstado =m}
validaEstado Estado{objetosEstado = lObjeto,minhocasEstado = [] , mapaEstado =m} 
        = testaMapa m 
        && validaListaObjeto lObjeto Estado{objetosEstado = lObjeto,minhocasEstado = [] , mapaEstado =m} 
        && validaDisparo [] lObjeto
validaEstado Estado{objetosEstado = lObjetos, minhocasEstado = lMinhoca ,mapaEstado = m} = testaMapa m 
                        && validaListaObjeto lObjetos estado 
                        && validaMinhocas lMinhoca estado
                        && validaDisparo lMinhoca lObjetos
                        && validaMunicaoMinhocas lMinhoca
            where estado = Estado{objetosEstado = lObjetos , minhocasEstado = lMinhoca ,mapaEstado = m}


