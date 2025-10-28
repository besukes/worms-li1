
{-|
Module      : Tarefa1
Description : Validação de estados.

Módulo para a realização da Tarefa 1 de LI1\/LP1 em 2025\/26.
-}
module Tarefa1 where

import Labs2025
    ( dimensaoMatriz,
      eMatrizValida,
      ePosicaoMatrizValida,
      ePosicaoValida,
      encontraPosicaoMatriz1,
      Direcao(Sudeste, Norte, Sul, Nordeste, Noroeste, Este, Oeste),
      Posicao,
      Estado(..),
      Mapa,
      Minhoca(..),
      NumMinhoca,
      Objeto(Barril, Disparo, posicaoBarril, posicaoDisparo,
             direcaoDisparo, tempoDisparo, tipoDisparo, donoDisparo),
      Terreno(Agua),
      TipoArma(..),
      VidaMinhoca(Morta, Viva) )
import Tarefa0_2025 (ePosicaoEstadoLivre , ePosicaoMapaLivre,eTerrenoOpaco,testaBarril)

------------------------------------------------------------------------------
--cabal clean && rm -rf t1-feedback.tix
--cabal run --enable-coverage t1-feedback
{--./runhpc.sh t1-feedback-}

quickSrt :: Ord b => [(a,b)] -> [(a,b)]
quickSrt [] = []
quickSrt [(a,b)] = [(a,b)]
quickSrt ((a,b):xs) = quickSrt [(j,k)|(j,k)<-xs, k<b] ++ [(a,b)] ++ quickSrt[(j,k)|(j,k)<-xs , k>=b]

---------------------------------------------------------------------------------------------------------------------------
testaMapa :: Mapa -> Bool
testaMapa [] = False
testaMapa (h:t) = eMatrizValida (h:t)
                
------------------------------------------------fAux _ p = error "Matriz Vazia"-------------------------------------------------------------------------------
-- |validaObjeto|---
--Funcao responsavel por validar a posicao de um dado objeto , como tambem o tipo de arma e tempo de disparo se este for um disparo valido 
--, i.e, se for um disparo do tipo "dinamite" , "bazuca" ou "mina"
-- testa APENAS se a posicao e opaca e se um barril se encontra a ocupar a mesma posicao ( visto que disparos e minhocas podem se intersecionar)
-- |validaListaObjeto|--
-- funcao intermediaria que valida cada objeto tendo em conta a sua posicao e o terreno em que se encontra
----- tem em atencao o facto de nao comparar o mesmo objeto a si mesmo
validaObjeto :: Objeto -> Estado -> Bool
validaObjeto (Barril {posicaoBarril = (i,j)}) Estado {mapaEstado = m ,objetosEstado = b , minhocasEstado = l} 
        = ePosicaoValida (i,j) (dimensaoMatriz m) && ePosicaoEstadoLivre (i,j) estado
                where estado = Estado {mapaEstado = m ,objetosEstado = b , minhocasEstado = l}
validaObjeto (Disparo {posicaoDisparo =(i,j),tipoDisparo = k,direcaoDisparo = direction ,tempoDisparo = tempo}) Estado {mapaEstado = m ,objetosEstado = b , minhocasEstado = _}
        | k == Escavadora || k == Jetpack  = False
        | k == Bazuca  = tempo==Nothing && posvalida
                        && (not(eTerrenoOpaco(encontraPosicaoMatriz1 (i,j) m))
                        || (ePosicaoMatrizValida origem m && not (eTerrenoOpaco(encontraPosicaoMatriz1 origem m))))
        | k==Mina = (tempo == Nothing || (tempo>=Just 0 && tempo <=Just 2)) 
                    && posvalida
                    && testaposicao
        | otherwise = tempo >=Just 0 && tempo<= Just 4 
                    && posvalida
                    && testaposicao
                where 
                      origem = roda180((i,j),direction)
                      posvalida = ePosicaoValida (i,j) (dimensaoMatriz m)
                      testaposicao = ePosicaoMapaLivre(i,j) m && testaBarril(i,j) b
validaListaObjeto :: [Objeto] -> Estado -> Bool
validaListaObjeto [] _ = True
validaListaObjeto (h:t) Estado {mapaEstado = m,objetosEstado = (h1:t1), minhocasEstado = l}
        = validaObjeto h estado && validaListaObjeto t estado1 
        where estado = Estado {mapaEstado = m ,objetosEstado = t1 , minhocasEstado = l}
              estado1 =  Estado {mapaEstado = m ,objetosEstado = t1++[h1] , minhocasEstado = l}
validaListaObjeto _ _ = error "Invalido"

-- |validaDisparo| funcao responsavel por verificar se todos os disparos tem indices de minhocas validos
-- utiliza funcoes definidas localmente que verificam se o indice encontra se concordante com o n de minhocas
-- transforma todos os tipo de armas e os dono dos disparos em uma lista de pares e verifica se para o mesmo dono de disparo existe armas iguais
validaDisparo :: [Minhoca] -> [Objeto] -> Bool
validaDisparo [] (Disparo{}:_) = False
validaDisparo l (Barril{}:t) = validaDisparo l t
validaDisparo _ [] = True
validaDisparo l lista@((Disparo{ posicaoDisparo = _ , direcaoDisparo = _,tipoDisparo = arma , tempoDisparo = _ , donoDisparo= _}):_)
        | verificaIndice (length l) lista && arma == Dinamite = fAux (quickSrt(fParaPar lista))
        | verificaIndice (length l) lista && arma == Mina = fAux (quickSrt(fParaPar lista))
        | verificaIndice (length l) lista && arma == Bazuca = fAux (quickSrt(fParaPar lista))
        | otherwise = False
   where
         verificaIndice :: Int -> [Objeto] -> Bool
         verificaIndice 0 [_] = True
         verificaIndice _ [] = True
         verificaIndice u (Barril{}:t5) = verificaIndice u t5
         verificaIndice tamanho ((Disparo{donoDisparo = k}):p) = (tamanho > k && k>=0) && verificaIndice tamanho p
         fParaPar :: [Objeto] -> [(TipoArma,NumMinhoca)]
         fParaPar [] = []
         fParaPar((Barril{}:t6)) = fParaPar t6
         fParaPar ((Disparo{donoDisparo= indice1 , tipoDisparo = arma1}):t3) = (arma1,indice1):fParaPar t3
         fAux :: [(TipoArma,NumMinhoca)] -> Bool
         fAux [] = True
         fAux [(_,_)] = True
         fAux ((x,y):t67) | y== snd(head t67) && x== fst(head t67)= False
                          | otherwise = fAux t67

-- | Funcao que verifica a posicao anterior de um projetil
roda180:: (Posicao,Direcao) -> Posicao
roda180((i,j) , dir)| dir == Norte = (i+1,j)
                    | dir == Sul = (i-1,j) 
                    | dir == Nordeste = (i+1,j-1)
                    | dir == Noroeste = (i+1,j+1)
                    | dir == Este  = (i,j-1)
                    | dir == Oeste  = (i,j+1)
                    | dir == Sudeste = (i-1,j-1)
                    | otherwise = (i-1,j+1)

--------------------------------------------------------------------------------------------------------------------------------------------

--- | Verifica se as minhocas tem uma posicao e vida concordantes com a posicao das mesmas e se estao numa posicao valida 
validaMinhocas :: [Minhoca] -> Estado -> Bool
validaMinhocas [] _ = True
validaMinhocas ((Minhoca{posicaoMinhoca = Nothing,vidaMinhoca = Viva _}):_) _ = False
validaMinhocas ((Minhoca{posicaoMinhoca = Nothing,vidaMinhoca = Morta}):t) e = validaMinhocas t e
validaMinhocas ((Minhoca{posicaoMinhoca = Just (i,j),vidaMinhoca = Viva k}):t1) Estado{objetosEstado = obEstado , minhocasEstado = (_:t) ,mapaEstado = mapa} 
                = ePosicaoValida(i,j) (dimensaoMatriz mapa) && encontraPosicaoMatriz1(i,j) mapa /= Agua
                && ePosicaoEstadoLivre (i,j) estado 
                && (k <= 100) && k >0 && validaMinhocas t1 estado
        where estado = Estado{objetosEstado = obEstado , minhocasEstado = t,mapaEstado = mapa} 
validaMinhocas ((Minhoca{posicaoMinhoca = Just (i,j),vidaMinhoca = Morta}):k) Estado{objetosEstado = obEstado , minhocasEstado = (_:t1) ,mapaEstado = mapa} 
                = ePosicaoValida (i,j) (dimensaoMatriz mapa) && ePosicaoEstadoLivre (i,j) estado && validaMinhocas k estado
        where estado = Estado{objetosEstado = obEstado , minhocasEstado = t1,mapaEstado = mapa} 
validaMinhocas _ _ = error "Invalido"

--- | Valida se todas as Minhocas possuem municoes validas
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
        && validaMunicaoMinhocas lMinhoca
validaEstado Estado{objetosEstado = lObjeto,minhocasEstado = [] , mapaEstado =m} 
        = testaMapa m 
        && validaListaObjeto lObjeto Estado{objetosEstado = lObjeto,minhocasEstado = [] , mapaEstado =m} 
        && validaDisparo [] lObjeto
validaEstado estado@Estado{objetosEstado = lObjetos, minhocasEstado = lMinhoca ,mapaEstado = m} 
        = testaMapa m 
        && validaListaObjeto lObjetos estado 
        && validaMinhocas lMinhoca estado
        && validaDisparo lMinhoca lObjetos
        && validaMunicaoMinhocas lMinhoca


