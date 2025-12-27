{-|
Module      : Tarefa2Nova
Description : Efetuar jogadas.

Módulo para a realização da Tarefa 2 de LI1\/LP1 em 2025\/26.


O codigo torna se dificil de ler com tantos "ifs" e "elses" mas torna o codigo bem menos extenso
e leva a que nao tenha de se definir varias funcoes que chamam varios elementos (oque podia piorar a perfomance)
pois podemos executar a jogada numa só função que calcula os valores necessários apenas uma vez 
efetivamente dividir o código desta forma tornou a correção de bugs mais eficiente pois os estados
são todos definidos caso-a-caso pelo que é mais fácil detetar o erro (observando o feedback)

-}
module Tarefa2Nova where

import Labs2025_1
import Auxiliares(eTerrenoDestrutivel,destroiPosicao,encontraQuantidadeArmaMinhoca,
                    ePosicaoEstadoLivre,adicionaObjeto,estaNoAr,testaBarril,testaMinhoca)

{- | testaMinhocasObjetos | responsável por testar se para um tipo de arma a minhoca tem munição suficiente 
 e ,se para o mesmo número de minhoca ,já existe um disparo desse tipo na lista de objetos pertencente à mesma-}
testaMinhocasObjetos :: NumMinhoca -> Jogadas -> Maybe Minhocas -> [Objetos] -> Bool
testaMinhocasObjetos _ _ Nothing _ = False
testaMinhocasObjetos _ _ (Just (Minhoca{vidaMinhoca=Morta})) _ = False
testaMinhocasObjetos n (Dispara  arma  _) (Just minhoca@(Minhoca{vidaMinhoca=Viva _})) listaObjetos
    = encontraQuantidadeArmaMinhoca arma minhoca > 0 && ftestaObjeto n arma listaObjetos
        where ftestaObjeto :: NumMinhoca -> TipoArma -> [Objetos] -> Bool
              ftestaObjeto _ _ [] = True
              ftestaObjeto n1 arma1 (Barril{}:t) = ftestaObjeto n1 arma1 t
              ftestaObjeto n1 arma1 ((Disparo{tipoDisparo=tipo , donoDisparo=indice}):t)
                    | n1==indice && arma1 == tipo = False
                    | otherwise = ftestaObjeto n1 arma1 t
testaMinhocasObjetos _ _ _ _ = error "impossivel"

nukeArmaPoderosa :: Posicao -> MapaJogo -> MapaJogo
nukeArmaPoderosa (i,j) m 
    = atualizaPosicaoMatriz1 pos1 Ar (atualizaPosicaoMatriz1 pos2 Ar (atualizaPosicaoMatriz1 pos3 Ar m))
    where pos1 = if ePosicaoValida (i,j+1) dim then (i,j+1) else (i,j)
          pos2 = if ePosicaoValida (i,j-1) dim then (i,j-1) else (i,j)
          pos3 = if ePosicaoValida(i+1,j) dim then (i+1,j) else (i,j)
          dim = dimensaoMatriz m

{- | aplicaJogada | é uma funcao que para uma dada minhoca , um tipo de arma e numero de minhoca (anteriormente verificados),
segue uma serie de condições e aplica a devida jogada

== __Justificação do uso de uma minhoca com Patterns Not matched:__

Apesar do haskell considerar a "Just Minhoca" (que se encontra no where desta função) como "Patterns Not matched"
                é feita a devida verificao da minhoca ANTES desta ser usada , pelo que só é calculada a Minhoca caso esta possua posicao
                e esteja viva...
 -}
aplicaJogada :: NumMinhoca -> Jogadas -> EstadoJogo -> EstadoJogo
aplicaJogada iM jogada@(Dispara  arma  dir) estado@Estado{objetosEstado = objetos,minhocasEstado = minhocas , mapaEstado = mapa}
    | verificacao = case arma of
        Jetpack -> Estado{objetosEstado = objetos ,minhocasEstado = funcaoJetpack iM minhocas, 
                          mapaEstado = mapa}
---------------------------------------------------------------------------------------------------------------------------------------------
        Escavadora -> funcaoEscavadora iM minhocas
---------------------------------------------------------------------------------------------------------------------------------
        Dinamite -> if not eposvalida then 
                    Estado{objetosEstado =objetos,minhocasEstado 
                        = atualizaIndiceLista iM (Minhoca{vidaMinhoca = Viva k ,posicaoMinhoca = Just (i,j)
                            ,jetpackMinhoca = m1,escavadoraMinhoca =m2, dinamiteMinhoca =m3-1
                            ,minaMinhoca = m4,bazucaMinhoca = m5,laserMinhoca=m6,nuke=m7
                            ,pocaoMinhoca=m8,direcaoMinhoca=direction}) minhocas
                        ,mapaEstado = mapa}
                    else adicionaObjeto (Disparo{posicaoDisparo = calculaPosObjeto poslivre (i,j) moverPos,tempoDisparo = Just 4
                                                ,tipoDisparo = Dinamite,direcaoDisparo = dir , donoDisparo =iM}) 
                                        (Estado{objetosEstado =objetos
                                                ,minhocasEstado = 
                            atualizaIndiceLista iM (Minhoca{vidaMinhoca = Viva k ,posicaoMinhoca = Just (i,j)
                                ,jetpackMinhoca = m1,escavadoraMinhoca =m2
                                ,dinamiteMinhoca =m3-1 ,minaMinhoca = m4,bazucaMinhoca = m5
                                ,laserMinhoca=m6,nuke=m7,pocaoMinhoca=m8,direcaoMinhoca=direction}) minhocas
                                                , mapaEstado = mapa})
------------------------------------------------------------------------------------------------------------------------------------
        Mina -> if not eposvalida then 
                Estado{objetosEstado =objetos,minhocasEstado = 
                        atualizaIndiceLista iM (Minhoca{vidaMinhoca = Viva k ,posicaoMinhoca = Just(i,j)
                        ,jetpackMinhoca = m1,escavadoraMinhoca =m2, dinamiteMinhoca =m3 ,minaMinhoca = m4-1
                        ,bazucaMinhoca = m5,laserMinhoca=m6,nuke=m7,pocaoMinhoca=m8
                        ,direcaoMinhoca=direction}) minhocas
                    ,mapaEstado = mapa}
                else adicionaObjeto (Disparo{posicaoDisparo = calculaPosObjeto poslivre (i,j) moverPos
                        ,tempoDisparo = Nothing,tipoDisparo = Mina,direcaoDisparo = dir , donoDisparo =iM}) 
                                    (Estado{objetosEstado =objetos,minhocasEstado = atualizaIndiceLista iM (Minhoca{vidaMinhoca = Viva k ,posicaoMinhoca = Just(i,j)
                        ,jetpackMinhoca = m1,escavadoraMinhoca =m2,dinamiteMinhoca =m3 ,minaMinhoca = m4-1
                        ,bazucaMinhoca = m5,laserMinhoca=m6,nuke=m7,pocaoMinhoca=m8
                        ,direcaoMinhoca=direction}) minhocas
                    , mapaEstado = mapa})
-----------------------------------------------------------------------------------------------------------------------------------------------
        Bazuca -> if eposvalida then
                    adicionaObjeto (Disparo{posicaoDisparo = movePosicao dir (i,j),tempoDisparo = Nothing
                        ,tipoDisparo = Bazuca,direcaoDisparo = dir , donoDisparo =iM}) 
                                    (Estado{objetosEstado =objetos,minhocasEstado = 
                    atualizaIndiceLista iM (Minhoca{vidaMinhoca = Viva k ,posicaoMinhoca = Just (i,j)
                        ,jetpackMinhoca = m1,escavadoraMinhoca =m2,dinamiteMinhoca =m3 ,minaMinhoca = m4
                        ,bazucaMinhoca = m5-1,laserMinhoca=m6,nuke=m7,pocaoMinhoca=m8
                        ,direcaoMinhoca=direction}) minhocas
                    , mapaEstado = mapa})
                  else Estado{objetosEstado =objetos,minhocasEstado = 
                        atualizaIndiceLista iM (Minhoca{vidaMinhoca = Viva k ,posicaoMinhoca = Just (i,j)
                        ,jetpackMinhoca = m1,escavadoraMinhoca =m2, dinamiteMinhoca =m3 ,minaMinhoca = m4
                        ,bazucaMinhoca = m5-1,laserMinhoca=m6,nuke=m7,pocaoMinhoca=m8
                        ,direcaoMinhoca=direction}) minhocas
                            ,mapaEstado = mapa}
        Nuke -> adicionaObjeto (Disparo{posicaoDisparo = (0,j),tempoDisparo = Just 5
                        ,tipoDisparo = Nuke,direcaoDisparo = Sul , donoDisparo =iM}) 
                                    (Estado{objetosEstado =objetos,minhocasEstado = 
                    atualizaIndiceLista iM (Minhoca{vidaMinhoca = Viva k ,posicaoMinhoca = Just (i,j)
                        ,jetpackMinhoca = m1,escavadoraMinhoca =m2,dinamiteMinhoca =m3 ,minaMinhoca = m4
                        ,bazucaMinhoca = m5,laserMinhoca=m6,nuke=m7-1,pocaoMinhoca=m8
                        ,direcaoMinhoca=direction}) minhocas
                    , mapaEstado = nukeArmaPoderosa (0,j) mapa})
        Pocao -> if k>=100 then 
                    estado {minhocasEstado = atualizaIndiceLista iM (m {pocaoMinhoca=m8 -1}) minhocas
                            ,mapaEstado = mapa}
                    else  estado {minhocasEstado = atualizaIndiceLista iM (m {pocaoMinhoca=m8 -1
                                ,vidaMinhoca= Viva (min (k+50) 100)}) minhocas
                            ,mapaEstado = mapa}
        Laser -> if encontraPosicaoMatriz1 moverPos mapa == Pedra then 
                    estado {mapaEstado=atualizaPosicaoMatriz moverPos Lava mapa}
                 else estado {mapaEstado=atualizaPosicaoMatriz moverPos Ar mapa}
-------------------------------------------------------------------------------------------------------------------------------
    | otherwise = estado
    where verificacao = testaMinhocasObjetos iM jogada (encontraIndiceLista iM minhocas) objetos
          Just m@Minhoca{vidaMinhoca = Viva k ,posicaoMinhoca = Just (i,j) 
                    ,jetpackMinhoca = m1,escavadoraMinhoca =m2,dinamiteMinhoca =m3 ,minaMinhoca = m4,
                    bazucaMinhoca = m5,laserMinhoca=m6,nuke=m7,pocaoMinhoca=m8,direcaoMinhoca=direction} 
                                        = encontraIndiceLista iM minhocas
                
          dimensao = dimensaoMatriz mapa
          moverPos = movePosicao dir (i,j)
          eposvalida = ePosicaoValida moverPos dimensao
          poslivre = ePosicaoEstadoLivre moverPos estado
          naoNaAgua = encontraPosicaoMatriz1 moverPos mapa /= Agua
          funcaoJetpack :: NumMinhoca->[Minhocas] -> [Minhocas]
          funcaoJetpack n l
            | not eposvalida
                = atualizaIndiceLista n (Minhoca{vidaMinhoca = Morta ,posicaoMinhoca = Nothing
                            ,jetpackMinhoca = m1-1,escavadoraMinhoca =m2,dinamiteMinhoca =m3 ,minaMinhoca = m4
                            ,bazucaMinhoca = m5,laserMinhoca=m6,nuke=m7,pocaoMinhoca=m8
                            ,direcaoMinhoca=direction}) l
            | otherwise =  atualizaIndiceLista n (Minhoca{vidaMinhoca = calculaVida naoNaAgua (Viva k)
                        ,posicaoMinhoca = Just (calculaPosObjeto poslivre (i,j) moverPos)
                        ,jetpackMinhoca = m1-1,escavadoraMinhoca =m2,dinamiteMinhoca =m3 ,minaMinhoca = m4
                        ,bazucaMinhoca = m5,laserMinhoca=m6,nuke=m7,pocaoMinhoca=m8,direcaoMinhoca=direction}) l
          funcaoEscavadora :: NumMinhoca -> [Minhocas] -> EstadoJogo
          funcaoEscavadora n minhocasLista
                | eposvalida
                    = if not(ePosicaoEstadoLivre (i+1,j) estado)
                        then if eTerrenoDestrutivel(encontraPosicaoMatriz1 moverPos mapa) then
                            Estado{objetosEstado = objetos ,minhocasEstado = 
                                atualizaIndiceLista n (Minhoca{vidaMinhoca = Viva k ,posicaoMinhoca = Just moverPos
                                ,jetpackMinhoca = m1,escavadoraMinhoca =m2-1,dinamiteMinhoca =m3 
                                ,minaMinhoca = m4,bazucaMinhoca = m5,laserMinhoca=m6,nuke=m7,pocaoMinhoca=m8
                                ,direcaoMinhoca=direction}) minhocasLista
                                    , mapaEstado = destroiPosicao moverPos mapa}
                            else if poslivre then 
                                    if naoNaAgua then
                                        Estado{objetosEstado = objetos ,minhocasEstado = 
                                            atualizaIndiceLista n (Minhoca{vidaMinhoca = Viva k 
                                            ,posicaoMinhoca = Just moverPos,jetpackMinhoca = m1
                                            ,escavadoraMinhoca =m2-1,dinamiteMinhoca =m3 ,minaMinhoca = m4
                                            ,bazucaMinhoca = m5,laserMinhoca=m6,nuke=m7,pocaoMinhoca=m8
                                            ,direcaoMinhoca=direction}) minhocasLista
                                                , mapaEstado = mapa}
                                    else Estado{objetosEstado = objetos ,minhocasEstado = 
                                            atualizaIndiceLista n (Minhoca{vidaMinhoca = Morta ,posicaoMinhoca = Just moverPos
                                                ,jetpackMinhoca = m1,escavadoraMinhoca =m2-1
                                                ,dinamiteMinhoca =m3 ,minaMinhoca = m4,bazucaMinhoca = m5
                                                ,laserMinhoca=m6,nuke=m7,pocaoMinhoca=m8
                                                ,direcaoMinhoca=direction}) minhocasLista
                                                    , mapaEstado = mapa}
                                else Estado{objetosEstado = objetos ,minhocasEstado = 
                                     atualizaIndiceLista n (Minhoca{vidaMinhoca = Viva k ,posicaoMinhoca = Just (i,j)
                                    ,jetpackMinhoca = m1,escavadoraMinhoca =m2-1
                                    ,dinamiteMinhoca =m3 ,minaMinhoca = m4,bazucaMinhoca = m5
                                    ,laserMinhoca=m6,nuke=m7,pocaoMinhoca=m8
                                    ,direcaoMinhoca=direction}) minhocasLista
                                        , mapaEstado = mapa}
                     else Estado{objetosEstado = objetos ,minhocasEstado = 
                            atualizaIndiceLista n (Minhoca{vidaMinhoca = Viva k,posicaoMinhoca = Just (i,j)
                            ,jetpackMinhoca = m1,escavadoraMinhoca =m2-1,dinamiteMinhoca =m3 ,minaMinhoca = m4
                            ,bazucaMinhoca = m5,laserMinhoca=m6,nuke=m7,pocaoMinhoca=m8,direcaoMinhoca=direction}) minhocasLista
                                        , mapaEstado = mapa}
                | otherwise = if not(estaNoAr mapa (i,j)) || not(testaBarril (i+1,j) objetos) then 
                                Estado{objetosEstado = objetos ,minhocasEstado = 
                        atualizaIndiceLista n (Minhoca{vidaMinhoca = Morta,posicaoMinhoca = Nothing
                        ,jetpackMinhoca = m1,escavadoraMinhoca =m2-1,dinamiteMinhoca =m3 ,minaMinhoca = m4
                        ,bazucaMinhoca = m5,laserMinhoca=m6,nuke=m7,pocaoMinhoca=m8
                        ,direcaoMinhoca=direction}) minhocasLista
                                        , mapaEstado = mapa}
                              else Estado{objetosEstado = objetos ,minhocasEstado = 
                        atualizaIndiceLista n (Minhoca{vidaMinhoca = Viva k,posicaoMinhoca = Just (i,j)
                        ,jetpackMinhoca = m1,escavadoraMinhoca =m2-1,dinamiteMinhoca =m3 ,minaMinhoca = m4
                        ,bazucaMinhoca = m5,laserMinhoca=m6,nuke=m7,pocaoMinhoca=m8
                        ,direcaoMinhoca=direction}) minhocasLista
                                            , mapaEstado = mapa}
aplicaJogada _ _ _ = error "impossivel"
{- |calculaPosObjeto| Função que verifica se é possível fazer a movimentação de um objeto para a sua próxima posição, caso contrário permanece na mesma-}
calculaPosObjeto :: Bool -> Posicao -> Posicao -> Posicao
calculaPosObjeto posLivre posAtual proxPos | posLivre = proxPos
                                           | otherwise = posAtual
{- |calculaVida| Função que verifica se uma 'Minhoca' está Viva e se está na água

== __Minhoca Morta:__

Retorna VidaMinhoca = Morta

== __Minhoca Viva Dentro da Água:__

Retorna VidaMinhoca = Morta

== __Minhoca Viva fora da Água:__

Retorna VidaMinhoca = Viva k (sendo k o valor da vida antes de se aplicar a verificação) 
-}
calculaVida :: Bool -> VidaMinhocas -> VidaMinhocas
calculaVida _ Morta = Morta
calculaVida naoNaAgua (Viva k) | naoNaAgua = Viva k
                               | otherwise = Morta
{- | existeminhoca | Função responsável por verificar se existe uma minhoca viva ,
 usado no 'efetuaJogada' como verificação pois uma minhoca morta não se mexe 
-}
existeminhoca ::  Maybe Minhocas -> Bool
existeminhoca Nothing  = False
existeminhoca (Just (Minhoca{vidaMinhoca=Morta})) = False
existeminhoca (Just (Minhoca{vidaMinhoca = Viva _})) = True
{- | efetuarmove| responsável por fazer a movimentação da minhoca , que posteriormente é usado no efetuaJogada , verifica se a minhoca está no ar/água
, se irá se movimentar para água ou 
se irá tentar movimentar para terreno opaco/objeto 

== __Está no 'Ar', Existe um 'Barril' , Existe uma 'Minhoca':__ 
Não existe movimento , retorna estado atual

== __Fora do mapa:__

Retorna estado novo com essa minhoca a ter 'vidaMinhoca' 'Morta' e 'posicaoMinhoca' = Nothing

== __Movimenta-se para a água:__

Retorna estado novo com essa minhoca a ter 'vidaMinhoca' 'Morta' e a sua posição será a posição para onde se moveu

== __Se não se aplica a segunda , a terceira e "Está no 'Ar'":__

Retorna estado novo , com as novas alterações , verifica antes se esta posição não é ocupada por um terreno /opaco/ /'Barril'/ /'Minhoca'/

== __Justificação para o uso de uma minhoca com patterns not matched__:

Pela mesma razão do 'aplicaJogada'
-}
efetuarmove :: NumMinhoca -> Jogadas -> EstadoJogo -> EstadoJogo
efetuarmove n (Move dir) estadomover@Estado{objetosEstado =obj,minhocasEstado = minhocas , mapaEstado = mapa}

 | estaNoAr mapa (i,j) && testaBarril (i+1,j) obj && testaMinhoca (i+1,j) minhocas = estadomover
 | not inmapa = Estado{objetosEstado = obj , mapaEstado = mapa , minhocasEstado = atualizaIndiceLista n 
    Minhoca{vidaMinhoca = Morta,
    posicaoMinhoca = Nothing,
    jetpackMinhoca = m1,
    escavadoraMinhoca = m2,
    dinamiteMinhoca = m3,
    minaMinhoca = m4,
    bazucaMinhoca = m5,
    laserMinhoca=m6,
    nuke=m7,
    pocaoMinhoca=m8,
    direcaoMinhoca=direcao} minhocas}
 | encontraPosicaoMatriz1 chegada mapa == Agua  && verificaPos
  = Estado{objetosEstado = obj , mapaEstado = mapa , minhocasEstado = atualizaIndiceLista n 
    Minhoca{vidaMinhoca = Morta,
    posicaoMinhoca = Just chegada,
    jetpackMinhoca = m1,
    escavadoraMinhoca = m2,
    dinamiteMinhoca = m3,
    minaMinhoca = m4,
    bazucaMinhoca = m5,
    laserMinhoca=m6,
    nuke=m7,
    pocaoMinhoca=m8,
    direcaoMinhoca=direcao} minhocas}
 | otherwise = if not verificaPos then estadomover
               else Estado{objetosEstado = obj , minhocasEstado = atualizaIndiceLista n 
                            Minhoca{vidaMinhoca = Viva k ,
                            posicaoMinhoca = Just chegada,
                            jetpackMinhoca = m1,
                            escavadoraMinhoca = m2,
                            dinamiteMinhoca = m3,
                            minaMinhoca = m4,
                            bazucaMinhoca = m5,
                            laserMinhoca=m6,
                            nuke=m7,
                            pocaoMinhoca=m8,
                            direcaoMinhoca=direcao} minhocas , 
                          mapaEstado = mapa}
  where chegada = movePosicao dir (i,j) 
        dim = dimensaoMatriz mapa
        inmapa = ePosicaoValida chegada  dim
        verificaPos = ePosicaoEstadoLivre chegada estadomover
        Just Minhoca{vidaMinhoca = Viva k ,posicaoMinhoca = Just (i,j) 
            ,jetpackMinhoca = m1,escavadoraMinhoca =m2,dinamiteMinhoca =m3 
            ,minaMinhoca = m4,bazucaMinhoca = m5,laserMinhoca=m6,nuke=m7,pocaoMinhoca=m8,
            direcaoMinhoca=direcao} = encontraIndiceLista n minhocas
efetuarmove _ _ _ = error "impossivel"
-- | Função principal da Tarefa 2. Recebe o índice de uma minhoca na lista de minhocas, uma jogada, um estado e retorna um novo estado em que essa minhoca efetuou essa jogada.
efetuaJogada :: NumMinhoca -> Jogadas -> EstadoJogo -> EstadoJogo
efetuaJogada _ _ estado@Estado{objetosEstado = _ ,minhocasEstado = [], mapaEstado = _} = estado
efetuaJogada n jogada@(Dispara _ _) estado@Estado{objetosEstado = _ ,minhocasEstado = _, mapaEstado = _}
    |  n>=0 = aplicaJogada n jogada estado
    | otherwise = estado
efetuaJogada n move@(Move _) estadomover@Estado{objetosEstado = _ ,minhocasEstado = me, mapaEstado = _}
    | n >= 0 && existeminhoca (encontraIndiceLista n me) = efetuarmove n move estadomover
    | otherwise = estadomover