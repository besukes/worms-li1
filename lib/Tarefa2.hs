{-|
Module      : Tarefa2
Description : Efetuar jogadas.

Módulo para a realização da Tarefa 2 de LI1\/LP1 em 2025\/26.
-}
module Tarefa2 where

import Labs2025
import Tarefa1(validaEstado)
import Tarefa0_2025(eTerrenoDestrutivel,destroiPosicao,encontraQuantidadeArmaMinhoca,eTerrenoOpaco,testaMinhoca,testaBarril,ePosicaoEstadoLivre,adicionaObjeto)


testaMinhocasObjetos :: NumMinhoca -> Jogada -> Maybe Minhoca -> [Objeto] -> Bool
testaMinhocasObjetos _ _ Nothing _ = False
testaMinhocasObjetos _ _ (Just (Minhoca{vidaMinhoca=Morta})) _ = False
testaMinhocasObjetos n (Dispara  arma  _) (Just minhoca@(Minhoca{vidaMinhoca=Viva _})) listaObjetos
    = encontraQuantidadeArmaMinhoca arma minhoca > 0 && ftestaObjeto n arma listaObjetos
        where ftestaObjeto :: NumMinhoca -> TipoArma -> [Objeto] -> Bool
              ftestaObjeto _ _ [] = True
              ftestaObjeto n1 arma1 (Barril{}:t) = ftestaObjeto n1 arma1 t
              ftestaObjeto n1 arma1 ((Disparo{tipoDisparo=tipo , donoDisparo=indice}):t)
                    | n1==indice && arma1 == tipo = False
                    | otherwise = ftestaObjeto n1 arma1 t
testaMinhocasObjetos _ _ _ _ = error "impossivel"

testarJogada :: NumMinhoca -> Jogada -> Estado -> Estado
testarJogada iM jogada@(Dispara  arma  dir) estado@Estado{objetosEstado = objetos,minhocasEstado = minhocas , mapaEstado = mapa}
    | verificacao = case arma of
                    Jetpack -> Estado{objetosEstado = objetos ,minhocasEstado = funcaoJetpack iM minhocas, mapaEstado = mapa}
---------------------------------------------------------------------------------------------------------------------------------------------
                    Escavadora -> funcaoEscavadora iM minhocas
---------------------------------------------------------------------------------------------------------------------------------
                    Dinamite -> if not bool1 then Estado{objetosEstado =objetos
                                                    ,minhocasEstado = atualizaIndiceLista iM (Minhoca{vidaMinhoca = Viva k ,posicaoMinhoca = Just (i,j)
                                                    ,jetpackMinhoca = m1,escavadoraMinhoca =m2, dinamiteMinhoca =m3-1 ,minaMinhoca = m4,bazucaMinhoca = m5}) minhocas
                                                    , mapaEstado = mapa}
                                else if bool2
                                        then adicionaObjeto (Disparo{posicaoDisparo = movePosicao dir (i,j),tempoDisparo = Just 4
                                                            ,tipoDisparo = Mina,direcaoDisparo = dir , donoDisparo =iM}) 
                                                    (Estado{objetosEstado =objetos
                                                    ,minhocasEstado = atualizaIndiceLista iM (Minhoca{vidaMinhoca = Viva k ,posicaoMinhoca = Just (i,j)
                                                                                        ,jetpackMinhoca = m1,escavadoraMinhoca =m2,
                                                                                    dinamiteMinhoca =m3-1 ,minaMinhoca = m4,bazucaMinhoca = m5}) minhocas
                                                    , mapaEstado = mapa})
                                    else adicionaObjeto (Disparo{posicaoDisparo = (i,j),tempoDisparo = Just 4
                                                            ,tipoDisparo = Mina,direcaoDisparo = dir , donoDisparo =iM}) 
                                                    (Estado{objetosEstado =objetos
                                                    ,minhocasEstado = atualizaIndiceLista iM (Minhoca{vidaMinhoca = Viva k ,posicaoMinhoca = Just (i,j)
                                                                                        ,jetpackMinhoca = m1,escavadoraMinhoca =m2,
                                                                                    dinamiteMinhoca =m3-1 ,minaMinhoca = m4,bazucaMinhoca = m5}) minhocas
                                                    , mapaEstado = mapa})
------------------------------------------------------------------------------------------------------------------------------------
                    Mina -> if not bool1 then Estado{objetosEstado =objetos
                                                    ,minhocasEstado = atualizaIndiceLista iM (Minhoca{vidaMinhoca = Viva k ,posicaoMinhoca = Just(i,j)
                                                    ,jetpackMinhoca = m1,escavadoraMinhoca =m2, dinamiteMinhoca =m3 ,minaMinhoca = m4-1,bazucaMinhoca = m5}) minhocas
                                                    , mapaEstado = mapa}
                            else if bool2
                                    then adicionaObjeto (Disparo{posicaoDisparo = movePosicao dir (i,j),tempoDisparo = Nothing
                                                            ,tipoDisparo = Mina,direcaoDisparo = dir , donoDisparo =iM}) 
                                                    (Estado{objetosEstado =objetos
                                                    ,minhocasEstado = atualizaIndiceLista iM (Minhoca{vidaMinhoca = Viva k ,posicaoMinhoca = Just(i,j)
                                                                                        ,jetpackMinhoca = m1,escavadoraMinhoca =m2,
                                                                                    dinamiteMinhoca =m3 ,minaMinhoca = m4-1,bazucaMinhoca = m5}) minhocas
                                                    , mapaEstado = mapa})
                                 else adicionaObjeto (Disparo{posicaoDisparo = (i,j),tempoDisparo = Nothing
                                                            ,tipoDisparo = Mina,direcaoDisparo = dir , donoDisparo =iM}) 
                                                    (Estado{objetosEstado =objetos
                                                    ,minhocasEstado = atualizaIndiceLista iM (Minhoca{vidaMinhoca = Viva k ,posicaoMinhoca = Just (i,j)
                                                                                        ,jetpackMinhoca = m1,escavadoraMinhoca =m2,
                                                                                    dinamiteMinhoca =m3 ,minaMinhoca = m4-1,bazucaMinhoca = m5}) minhocas
                                                    , mapaEstado = mapa})
-----------------------------------------------------------------------------------------------------------------------------------------------
                    Bazuca ->   if bool1 then
                                    adicionaObjeto (Disparo{posicaoDisparo = movePosicao dir (i,j),tempoDisparo = Nothing
                                                            ,tipoDisparo = Bazuca,direcaoDisparo = dir , donoDisparo =iM}) 
                                                    (Estado{objetosEstado =objetos
                                                    ,minhocasEstado = atualizaIndiceLista iM (Minhoca{vidaMinhoca = Viva k ,posicaoMinhoca = Just (i,j)
                                                                                        ,jetpackMinhoca = m1,escavadoraMinhoca =m2,
                                                                                    dinamiteMinhoca =m3 ,minaMinhoca = m4,bazucaMinhoca = m5-1}) minhocas
                                                    , mapaEstado = mapa})
                                else Estado{objetosEstado =objetos
                                        ,minhocasEstado = atualizaIndiceLista iM (Minhoca{vidaMinhoca = Viva k ,posicaoMinhoca = Just (i,j)
                                        ,jetpackMinhoca = m1,escavadoraMinhoca =m2, dinamiteMinhoca =m3 ,minaMinhoca = m4,bazucaMinhoca = m5-1}) minhocas
                                        , mapaEstado = mapa}
-------------------------------------------------------------------------------------------------------------------------------
    | otherwise = estado
            where verificacao = testaMinhocasObjetos iM jogada (encontraIndiceLista iM minhocas) objetos
                  Just Minhoca{vidaMinhoca = Viva k ,posicaoMinhoca = Just (i,j) 
                                        ,jetpackMinhoca = m1,escavadoraMinhoca =m2,dinamiteMinhoca =m3 
                                        ,minaMinhoca = m4,bazucaMinhoca = m5} 
                                        = encontraIndiceLista iM minhocas
                  dimensao = dimensaoMatriz mapa
                  bool1 = ePosicaoValida (movePosicao dir (i,j)) dimensao
                  bool2 = ePosicaoEstadoLivre (movePosicao dir (i,j)) estado
                  funcaoJetpack :: NumMinhoca->[Minhoca] -> [Minhoca]
                  funcaoJetpack _ []  = []
                  funcaoJetpack n l
                    | not bool1
                        = atualizaIndiceLista n (Minhoca{vidaMinhoca = Morta ,posicaoMinhoca = Nothing
                                                ,jetpackMinhoca = m1-1,escavadoraMinhoca =m2,
                                                dinamiteMinhoca =m3 ,minaMinhoca = m4,bazucaMinhoca = m5}) l
                    | otherwise=    if bool2
                                        then atualizaIndiceLista n (Minhoca{vidaMinhoca = Viva k,posicaoMinhoca = Just (movePosicao dir (i,j))
                                                                    ,jetpackMinhoca = m1-1,escavadoraMinhoca =m2,
                                                                    dinamiteMinhoca =m3 ,minaMinhoca = m4,bazucaMinhoca = m5}) l
                                    else atualizaIndiceLista n (Minhoca{vidaMinhoca = Viva k,posicaoMinhoca = Just (i,j)
                                                                    ,jetpackMinhoca = m1-1,escavadoraMinhoca =m2,
                                                                    dinamiteMinhoca =m3 ,minaMinhoca = m4,bazucaMinhoca = m5}) l
                  funcaoEscavadora :: NumMinhoca -> [Minhoca] -> Estado
                  funcaoEscavadora _ []  = estado
                  funcaoEscavadora n minhocasLista
                        | bool1 && eTerrenoDestrutivel(encontraPosicaoMatriz1(movePosicao dir (i,j)) mapa)
                            = Estado{objetosEstado = 
                                        objetos 
                                    ,minhocasEstado = 
                                        atualizaIndiceLista n (Minhoca{vidaMinhoca = Viva k ,posicaoMinhoca = Just (movePosicao dir (i,j))
                                                            ,jetpackMinhoca = m1,escavadoraMinhoca =m2-1
                                                            ,dinamiteMinhoca =m3 ,minaMinhoca = m4,bazucaMinhoca = m5}) minhocasLista
                                    , mapaEstado = destroiPosicao(movePosicao dir(i,j))mapa}
                        | otherwise = estado

testarJogada _ _ _ = error "impossivel"

-- | Função principal da Tarefa 2. Recebe o índice de uma minhoca na lista de minhocas, uma jogada, um estado e retorna um novo estado em que essa minhoca efetuou essa jogada.
efetuaJogada :: NumMinhoca -> Jogada -> Estado -> Estado
efetuaJogada _ _ estado@Estado{objetosEstado = _ ,minhocasEstado = [], mapaEstado = _} = estado
efetuaJogada n jogada@(Dispara _ _) estado@Estado{objetosEstado = _ ,minhocasEstado = me, mapaEstado = _}
    | length me > n && validaEstado estado = testarJogada n jogada estado
    | otherwise = estado
efetuaJogada _ _ e = e


