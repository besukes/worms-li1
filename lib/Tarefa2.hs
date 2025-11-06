{-|
Module      : Tarefa2
Description : Efetuar jogadas.

Módulo para a realização da Tarefa 2 de LI1\/LP1 em 2025\/26.
-}
module Tarefa2 where

import Labs2025
import Tarefa1(validaEstado)
import Tarefa0_2025(eTerrenoDestrutivel,destroiPosicao,encontraQuantidadeArmaMinhoca,ePosicaoEstadoLivre,adicionaObjeto,estaNoAr,testaBarril)

{-- | testaMinhocasObjetos | responsável por testar se para um tipo de arma a minhoca tem munição suficiente 
 e ,se para o mesmo número de minhoca ,já existe um disparo desse tipo na lista de objetos pertencente à mesma--}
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

{-- | aplicaJogada | é uma funcao que para uma dada minhoca , um tipo de arma e numero de minhoca (anteriormente verificados),
segue uma serie de condições e aplica a devida jogada --}
aplicaJogada :: NumMinhoca -> Jogada -> Estado -> Estado
aplicaJogada iM jogada@(Dispara  arma  dir) estado@Estado{objetosEstado = objetos,minhocasEstado = minhocas , mapaEstado = mapa}
    | verificacao = case arma of
        Jetpack -> Estado{objetosEstado = objetos ,minhocasEstado = funcaoJetpack iM minhocas, mapaEstado = mapa}
---------------------------------------------------------------------------------------------------------------------------------------------
        Escavadora -> funcaoEscavadora iM minhocas
---------------------------------------------------------------------------------------------------------------------------------
        Dinamite -> if not eposvalida then Estado{objetosEstado =objetos
                                            ,minhocasEstado = atualizaIndiceLista iM (Minhoca{vidaMinhoca = Viva k ,posicaoMinhoca = Just (i,j)
                                    ,jetpackMinhoca = m1,escavadoraMinhoca =m2, dinamiteMinhoca =m3-1 ,minaMinhoca = m4,bazucaMinhoca = m5}) minhocas
                                            ,mapaEstado = mapa}
                                else if poslivre
                                        then adicionaObjeto (Disparo{posicaoDisparo = movePosicao dir (i,j),tempoDisparo = Just 4
                                                        ,tipoDisparo = Dinamite,direcaoDisparo = dir , donoDisparo =iM}) 
                                                    (Estado{objetosEstado =objetos
                                                    ,minhocasEstado = atualizaIndiceLista iM (Minhoca{vidaMinhoca = Viva k ,posicaoMinhoca = Just (i,j)
                                                                                        ,jetpackMinhoca = m1,escavadoraMinhoca =m2,
                                                                                    dinamiteMinhoca =m3-1 ,minaMinhoca = m4,bazucaMinhoca = m5}) minhocas
                                                    , mapaEstado = mapa})
                                    else adicionaObjeto (Disparo{posicaoDisparo = (i,j),tempoDisparo = Just 4
                                                            ,tipoDisparo = Dinamite,direcaoDisparo = dir , donoDisparo =iM}) 
                                                    (Estado{objetosEstado =objetos
                                                    ,minhocasEstado = atualizaIndiceLista iM (Minhoca{vidaMinhoca = Viva k ,posicaoMinhoca = Just (i,j)
                                                                                        ,jetpackMinhoca = m1,escavadoraMinhoca =m2,
                                                                                    dinamiteMinhoca =m3-1 ,minaMinhoca = m4,bazucaMinhoca = m5}) minhocas
                                                    , mapaEstado = mapa})
------------------------------------------------------------------------------------------------------------------------------------
        Mina -> if not eposvalida then Estado{objetosEstado =objetos
                                        ,minhocasEstado = atualizaIndiceLista iM (Minhoca{vidaMinhoca = Viva k ,posicaoMinhoca = Just(i,j)
                                 ,jetpackMinhoca = m1,escavadoraMinhoca =m2, dinamiteMinhoca =m3 ,minaMinhoca = m4-1,bazucaMinhoca = m5}) minhocas
                                        ,mapaEstado = mapa}
                            else if poslivre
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
        Bazuca ->   if eposvalida then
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
                {--Apesar do haskell considerar a "Just Minhoca" de cima como "Patterns unmatched"
                é feita a devida verificao da minhoca ANTES desta ser usada , pelo que só é calculada a Minhoca caso esta possua posicao
                e esteja viva...--}
                  dimensao = dimensaoMatriz mapa
                  eposvalida = ePosicaoValida (movePosicao dir (i,j)) dimensao
                  poslivre = ePosicaoEstadoLivre (movePosicao dir (i,j)) estado
                  naoNaAgua = encontraPosicaoMatriz1 (movePosicao dir(i,j)) mapa /= Agua
                  funcaoJetpack :: NumMinhoca->[Minhoca] -> [Minhoca]
                  funcaoJetpack n l
                    | not eposvalida
                        = atualizaIndiceLista n (Minhoca{vidaMinhoca = Morta ,posicaoMinhoca = Nothing
                                                ,jetpackMinhoca = m1-1,escavadoraMinhoca =m2,
                                                dinamiteMinhoca =m3 ,minaMinhoca = m4,bazucaMinhoca = m5}) l
                    | otherwise=    if poslivre 
                                        then if naoNaAgua then atualizaIndiceLista n (Minhoca{vidaMinhoca = Viva k,posicaoMinhoca = Just (movePosicao dir (i,j))
                                                                    ,jetpackMinhoca = m1-1,escavadoraMinhoca =m2,
                                                                    dinamiteMinhoca =m3 ,minaMinhoca = m4,bazucaMinhoca = m5}) l
                                             else atualizaIndiceLista n (Minhoca{vidaMinhoca = Morta,posicaoMinhoca = Just (movePosicao dir(i,j))
                                                                    ,jetpackMinhoca = m1-1,escavadoraMinhoca =m2,
                                                                    dinamiteMinhoca =m3 ,minaMinhoca = m4,bazucaMinhoca = m5}) l
                                    else atualizaIndiceLista n (Minhoca{vidaMinhoca = Viva k,posicaoMinhoca = Just (i,j)
                                                                    ,jetpackMinhoca = m1-1,escavadoraMinhoca =m2,
                                                                    dinamiteMinhoca =m3 ,minaMinhoca = m4,bazucaMinhoca = m5}) l
                  funcaoEscavadora :: NumMinhoca -> [Minhoca] -> Estado
                  funcaoEscavadora n minhocasLista
                        | eposvalida
                            = if not(estaNoAr mapa (i,j)) || not(testaBarril (i+1,j) objetos)
                                then if eTerrenoDestrutivel(encontraPosicaoMatriz1(movePosicao dir (i,j)) mapa)
                                     then Estado{objetosEstado = objetos 
                                            ,minhocasEstado = 
                                            atualizaIndiceLista n (Minhoca{vidaMinhoca = Viva k ,posicaoMinhoca = Just (movePosicao dir (i,j))
                                            ,jetpackMinhoca = m1,escavadoraMinhoca =m2-1
                                            ,dinamiteMinhoca =m3 ,minaMinhoca = m4,bazucaMinhoca = m5}) minhocasLista
                                    , mapaEstado = destroiPosicao(movePosicao dir(i,j))mapa}
                                    else if poslivre then 
                                            if naoNaAgua then
                                                Estado{objetosEstado = objetos 
                                                    ,minhocasEstado = 
                                                atualizaIndiceLista n (Minhoca{vidaMinhoca = Viva k ,posicaoMinhoca = Just (movePosicao dir (i,j))
                                                ,jetpackMinhoca = m1,escavadoraMinhoca =m2-1
                                                ,dinamiteMinhoca =m3 ,minaMinhoca = m4,bazucaMinhoca = m5}) minhocasLista
                                                    , mapaEstado = mapa}
                                            else
                                                 Estado{objetosEstado = objetos 
                                                    ,minhocasEstado = 
                                                atualizaIndiceLista n (Minhoca{vidaMinhoca = Morta ,posicaoMinhoca = Just (movePosicao dir (i,j))
                                                ,jetpackMinhoca = m1,escavadoraMinhoca =m2-1
                                                ,dinamiteMinhoca =m3 ,minaMinhoca = m4,bazucaMinhoca = m5}) minhocasLista
                                                    , mapaEstado = mapa}
                                        else Estado{objetosEstado = objetos 
                                        ,minhocasEstado = 
                                     atualizaIndiceLista n (Minhoca{vidaMinhoca = Viva k ,posicaoMinhoca = Just (i,j)
                                    ,jetpackMinhoca = m1,escavadoraMinhoca =m2-1
                                    ,dinamiteMinhoca =m3 ,minaMinhoca = m4,bazucaMinhoca = m5}) minhocasLista
                                        , mapaEstado = mapa}
                            else  Estado{objetosEstado = objetos 
                                        ,minhocasEstado = 
                                     atualizaIndiceLista n (Minhoca{vidaMinhoca = Viva k,posicaoMinhoca = Just (i,j)
                                    ,jetpackMinhoca = m1,escavadoraMinhoca =m2-1
                                    ,dinamiteMinhoca =m3 ,minaMinhoca = m4,bazucaMinhoca = m5}) minhocasLista
                                        , mapaEstado = mapa}
                        | otherwise =   if not(estaNoAr mapa (i,j)) || not(testaBarril (i+1,j) objetos)
                                            then Estado{objetosEstado = objetos 
                                                        ,minhocasEstado = atualizaIndiceLista n (Minhoca{vidaMinhoca = Morta,posicaoMinhoca = Nothing
                                                    ,jetpackMinhoca = m1,escavadoraMinhoca =m2-1
                                                    ,dinamiteMinhoca =m3 ,minaMinhoca = m4,bazucaMinhoca = m5}) minhocasLista
                                                        , mapaEstado = mapa}
                                        else Estado{objetosEstado = objetos 
                                                    ,minhocasEstado = 
                                                atualizaIndiceLista n (Minhoca{vidaMinhoca = Viva k,posicaoMinhoca = Just (i,j)
                                                ,jetpackMinhoca = m1,escavadoraMinhoca =m2-1
                                                ,dinamiteMinhoca =m3 ,minaMinhoca = m4,bazucaMinhoca = m5}) minhocasLista
                                                    , mapaEstado = mapa}
aplicaJogada _ _ _ = error "impossivel"

existeminhoca ::  Maybe Minhoca -> Bool
existeminhoca Nothing  = False
existeminhoca (Just (Minhoca{vidaMinhoca=Morta})) = False
existeminhoca (Just (Minhoca{vidaMinhoca = Viva _})) = True

efetuarmove :: NumMinhoca -> Jogada -> Estado -> Estado
efetuarmove n (Move dir) estadomover@Estado{objetosEstado =obj,minhocasEstado = minhocas , mapaEstado = mapa}
-- Está no ar , não existe movimento , retorna estado atual
 | estaNoAr mapa (i,j) && testaBarril (i+1,j) obj = estadomover
 -- fora do mapa
 | not inmapa = Estado{objetosEstado = obj , mapaEstado = mapa , minhocasEstado = atualizaIndiceLista n 
    Minhoca{vidaMinhoca = Morta,
    posicaoMinhoca = Nothing,
    jetpackMinhoca = m1,
    escavadoraMinhoca = m2,
    dinamiteMinhoca = m3,
    minaMinhoca = m4,
    bazucaMinhoca = m5} minhocas}
  --Movimenta-se para a água
 | encontraPosicaoMatriz1 chegada mapa == Agua  && verificaPos
  = Estado{objetosEstado = obj , mapaEstado = mapa , minhocasEstado = atualizaIndiceLista n 
    Minhoca{vidaMinhoca = Morta,
    posicaoMinhoca = Just chegada,
    jetpackMinhoca = m1,
    escavadoraMinhoca = m2,
    dinamiteMinhoca = m3,
    minaMinhoca = m4,
    bazucaMinhoca = m5} minhocas}
 -- Válida para maior parte
 | otherwise = if not verificaPos then estadomover
               else Estado{objetosEstado = obj , minhocasEstado = atualizaIndiceLista n 
                            Minhoca{vidaMinhoca = Viva k ,
                            posicaoMinhoca = Just chegada,
                            jetpackMinhoca = m1,
                            escavadoraMinhoca = m2,
                            dinamiteMinhoca = m3,
                            minaMinhoca = m4,
                            bazucaMinhoca = m5} minhocas , 
                          mapaEstado = mapa}
  where chegada = movePosicao dir (i,j) 
        dim = dimensaoMatriz mapa
        inmapa = ePosicaoValida chegada  dim
        verificaPos = ePosicaoEstadoLivre chegada estadomover
        Just Minhoca{vidaMinhoca = Viva k ,posicaoMinhoca = Just (i,j) 
                                        ,jetpackMinhoca = m1,escavadoraMinhoca =m2,dinamiteMinhoca =m3 
                                        ,minaMinhoca = m4,bazucaMinhoca = m5} 
                                        = encontraIndiceLista n minhocas
efetuarmove _ _ _ = error "imposible"
-- | Função principal da Tarefa 2. Recebe o índice de uma minhoca na lista de minhocas, uma jogada, um estado e retorna um novo estado em que essa minhoca efetuou essa jogada.
efetuaJogada :: NumMinhoca -> Jogada -> Estado -> Estado
efetuaJogada _ _ estado@Estado{objetosEstado = _ ,minhocasEstado = [], mapaEstado = _} = estado
efetuaJogada n jogada@(Dispara _ _) estado@Estado{objetosEstado = _ ,minhocasEstado = _, mapaEstado = _}
    |  n>=0 && validaEstado estado = aplicaJogada n jogada estado
    | otherwise = estado
efetuaJogada n move@(Move _) estadomover@Estado{objetosEstado = _ ,minhocasEstado = me, mapaEstado = _}
    | n >= 0 && existeminhoca (encontraIndiceLista n me) && validaEstado estadomover = efetuarmove n move estadomover
    | otherwise = estadomover
{-- o codigo torna se dificil de ler com tantos "ifs" e "elses" mas torna o codigo bem menos extenso
e leva a que nao tenha de se definir varias funcoes que chamam varios elementos (oque podia piorar a perfomance)
pois podemos executar a jogada numa só função que calcula os valores necessários apenas uma vez--}
{--efetivamente dividir o código desta forma tornou a correção de bugs mais eficiente pois os estados
são todos definidos caso-a-caso pelo que é mais fácil detetar o erro (observando o feedback)--}

{--consideramos que a função efetuaJogada demonstrou se eficiente pois , para um Disparo , apenas
percorre a lista das Minhocas 1 veze e a dos objetos 1 + (n^2) vezes , sendo 
n o numero de objetos numa lista, para validar o estado(percorre (n^2) vezes para verificar que nao existe um
barril na mesma posicao de um disparo(que nao seja bazuca) ou para verificar
se para o mesmo tipo de disparo existe outro objeto com o mesmo nome)
 , 2 vezes a lista das Minhocas e 1 vez a lista dos objetos nas funcoes da Tarefa2
(percorre a lista das Minhocas a primeira vez para encontrar a minhoca de indice "n" e depois para alterar
a municao dessa mesma minhoca.
Percorre a lista dos objetos para verificar se o Disparo pode ser efetuado ,i.e, se nao existe
um disparo para a mesma arma com o mesmo indice de minhoca nessa lista)--}

