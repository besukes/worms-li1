{-# OPTIONS_GHC -Wno-incomplete-patterns #-}
{-|
Module      : Tarefa4
Description : Implementar uma tática de jogo.

Módulo para a realização da Tarefa 4 de LI1\/LP1 em 2025\/26.
-}
module Tarefa4 where

import Data.Either ( partitionEithers )

import Labs2025
    ( dimensaoMatriz,
      ePosicaoValida,
      encontraIndiceLista,
      encontraPosicaoMatriz1,
      movePosicao,
      Dimensao,
      Direcao(..),
      Posicao,
      Estado(..),
      Jogada(..),
      Mapa,
      Minhoca(..),
      NumMinhoca,
      NumObjeto,
      Objeto(Disparo, donoDisparo, posicaoDisparo, direcaoDisparo,
             tipoDisparo, tempoDisparo),
      Terreno(Ar, Agua, Terra),
      Ticks,
      TipoArma(..),
      VidaMinhoca(Morta, Viva),
      encontraIndiceLista1 )
import Tarefa1(validaEstado)
import Tarefa2 ( efetuaJogada )
import Tarefa3 ( aplicaDanos, avancaMinhoca, avancaObjeto, Danos )
import Tarefa0_2025(ePosicaoEstadoLivre,removeDaLista)


-- |
--   -> Foi criado no sentido de simplificar o 'algoritmoPosicao' para ele ter em conta movimentações mais específicas 

data PosicaoDestino = ForaDoMapa -- ^ Se for fora do mapa
                    | ParaAgua -- ^ Se for água
                    | Outra -- ^ Se não for nenhuma das acima
            deriving (Show,Eq)
-- |
--    -> Foi criado no sentido de simplificar o 'calculaEstragos' e 'destruirTerrenos' , de modo a indicar que 'Terreno's é que se pretende destruir

data DirecaoDestruicao = Baixo -- ^ Referente a 'Terreno's abaixo da 'Minhoca' selecionada
                    | Lados -- ^ Referente a 'Terreno's nos lados da 'Minhoca' selecionada
                    | Cima  -- ^ Referente a 'Terreno's acima da 'Minhoca' selecionada
            deriving (Show,Eq)
-- |
--   -> Foi criado no sentido de simplificar o 'algoritmoPosicao' , de modo a indicar se a 'Minhoca' deve ou não voltar à 'posicao' inicial e inverter 'Direcao'

data DirecaoMovimento = Esquerda Int | Direita Int
            deriving (Show,Eq)
-- | 
--    -> Foi criado no sentido de deixar mais intuitivo o porquê de ser chamado um 'Float' nas funções

type Estimativa = Float

-- | Função principal da Tarefa 4. Dado um estado retorna uma lista de jogadas, com exatamente 100 jogadas.
tatica :: Estado -> [(NumMinhoca,Jogada)]
tatica e = reverse $ snd $ foldl avancaTatica (e,[]) [0..99]

-- | Aplica uma sequência de jogadas a um estado, avançando o tempo entre jogadas.
avancaTatica :: (Estado,[(NumMinhoca,Jogada)]) -> Ticks -> (Estado,[(NumMinhoca,Jogada)])
avancaTatica (e,js) tick = (avancaJogada j e,j:js)
    where j = jogadaTatica tick e

-- | Aplica uma jogada de uma minhoca a um estado, e avança o tempo.
avancaJogada :: (NumMinhoca,Jogada) -> Estado -> Estado
avancaJogada (i,j) e@(Estado _ objetos minhocas) = foldr aplicaDanos e'' danoss''
    where
    e'@(Estado mapa' objetos' minhocas') = efetuaJogada i j e
    minhocas'' = map (avancaMinhocaJogada e') (zip3 [0..] minhocas minhocas')
    (objetos'',danoss'') = partitionEithers $ map (avancaObjetoJogada (e' { minhocasEstado = minhocas''}) objetos) (zip [0..] objetos')
    e'' = Estado mapa' objetos'' minhocas''

-- | Avança o tempo para o estado de uma minhoca, se não efetuou a última jogada.
avancaMinhocaJogada :: Estado -> (NumMinhoca,Minhoca,Minhoca) -> Minhoca
avancaMinhocaJogada e (i,minhoca,minhoca') = if posicaoMinhoca minhoca == posicaoMinhoca minhoca'
    then avancaMinhoca e i minhoca'
    else minhoca'

-- | Avança o tempo para o estado de um objeto, se não foi criado pela última jogada.
avancaObjetoJogada :: Estado -> [Objeto] -> (NumObjeto,Objeto) -> Either Objeto Danos
avancaObjetoJogada e objetos (i,objeto') = if elem objeto' objetos
    then avancaObjeto e i objeto'
    else Left objeto'

-------------------------------------------------------------------------------------------------------------------------------------------------------------------
-----------------------------------------------------------------Funcao Principal da Tarefa4-----------------------------------------------------------------------
-------------------------------------------------------------------------------------------------------------------------------------------------------------------
-- | Para um número de ticks desde o início da tática, dado um estado, determina a próxima jogada.
jogadaTatica :: Ticks -> Estado -> (NumMinhoca,Jogada)
jogadaTatica t estado@Estado{minhocasEstado= mE , objetosEstado = _ , mapaEstado = mapa}
    | minhocasDisparam && not ( null $ procuraTerrenos mapa Terra) =
            destruirTerrenos lista estado (100-t)
    | otherwise = funcaoAvancaMinhocas mE estado (100-t) 0
                        where minhocasDisparam = temMunicaoMinhocas mE
                              lista = encontraMinhocaPosicaoMaisAcima (zip mE [0..])
--------------------------------------------------------------------------------------------------------------------------------------------------------------------
-------------------------------------------------------------- ««Primeiro Plano da tática»» -------------------------------------------------------------------------
--------------------------------------------------------------------------------------------------------------------------------------------------------------------
{-|destruirTerrenos|
    -> Recebe uma lista de minhocas ordenada pela minhoca mais acima e , para essa mesma lista , procura se a minhoca atual /(a que se encontra mais acima)/ , 
    possui terrenos terra por cima dela e , se esse for o caso , executa o comparaListaDeDanos com o calculaEstragos Cima , funções que serão posteriormente
    explicadas. 
    -> O que a função faz em termos gerais é 


==    __1º__:
         - /Procura terrenos terra acima da minhoca e tenta destrui los/


==    __2º__:
        - /Procura terrenos terra nos lados (mesmo nível) da minhoca e tenta destrui los/


==    __3º__:
     - /Procura terrenos terra por baixo da minhoca ou ao mesmo nível e tenta destrui los/

== __Caso esta tática falhe:__
/__i.e, não consiga destruir terrenos__/ ,
executa a função funcaoAvancaMinhocas , que será posteriormente explicada



== __Caso esteja no final da tática:__
 / __ou seja , ticks<=30__/ , executa o funcaoAvancaMinhocas para tentar tirar o máximo de pontos de vida às minhocas
 enquanto também destroi , muito possivelmente , terrenos terra
-}

destruirTerrenos :: [(Minhoca,NumMinhoca)] -> Estado -> Ticks -> (NumMinhoca,Jogada)
destruirTerrenos [] e@Estado{minhocasEstado=l} t = funcaoAvancaMinhocas l e t 0
destruirTerrenos ((Minhoca{posicaoMinhoca=Nothing},_):t) estado ticks = destruirTerrenos t estado ticks
destruirTerrenos ((Minhoca{vidaMinhoca= Morta},_):t) estado ticks = destruirTerrenos t estado ticks
destruirTerrenos l@((Minhoca{posicaoMinhoca=Just posicao,dinamiteMinhoca=_,bazucaMinhoca=_,vidaMinhoca= Viva _},numMinhoca):t) 
    estado@(Estado{mapaEstado=mapa,minhocasEstado=lista}) ticks
        | ticks<=30 = funcaoAvancaMinhocas lista estado ticks 0
        | null terraAcima  = if not (null listaDanosBaixo) || not (null listaDanosLados) then
                                if null listaDanosLados then 
                                    comparaListaDeDanos l estado ticks listaDanosBaixo Baixo
                                else comparaListaDeDanos l estado ticks listaDanosLados Lados
                            else destruirTerrenos t estado ticks
        | otherwise = comparaListaDeDanos l estado ticks listaDanosCima Cima
                    where terraAcima = existeTerra posicao (procuraTerrenos mapa Terra) Cima
                          listaDanosLados = calculaEstragos estado numMinhoca Lados
                          listaDanosBaixo = calculaEstragos estado numMinhoca Baixo
                          listaDanosCima = calculaEstragos estado numMinhoca Cima
{- |existeTerra| Recebe uma 'Posicao' e um  ['Posicao'] -}
existeTerra :: Posicao -> [Posicao] -> DirecaoDestruicao -> [Posicao]
existeTerra _ [] _ = []
existeTerra (x,y) lista Cima = filter (\(i,j) -> x>i && abs(y-j)<=15) lista
existeTerra (x,y) lista _ = filter (\(i,j) -> x<=i && abs(y-j)<=15) lista


{-|comparaListaDeDanos| 
    -> Função que dado o melhor disparo possível(lista ordenada através da 'calculaEstragos') tenta chegar até à posição do mesmo , ou se já se encontrar
    nessa posição , executa a jogada. 


== __Caso não consiga executar nenhuma das jogadas__:
 /__i.e, não chega às posições pretendidas__/ , executa o 'destruirTerrenos' com as outras 'Minhoca's
-}
comparaListaDeDanos :: [(Minhoca,NumMinhoca)] -> Estado -> Ticks -> [([([(Danos,Jogada)],Posicao)],NumMinhoca)] -> DirecaoDestruicao -> (NumMinhoca,Jogada)
comparaListaDeDanos (_:xs) e t [] _= destruirTerrenos xs e t
comparaListaDeDanos l e t (([],_):t1) dD = comparaListaDeDanos l e t t1 dD
comparaListaDeDanos l e t ((([],_):t1,n):t2) dD = comparaListaDeDanos l e t ((t1,n):t2) dD
comparaListaDeDanos l e t (((([],_):t1,pos):t2,n):t3) dD = comparaListaDeDanos l e t (((t1,pos):t2,n):t3) dD
comparaListaDeDanos l@((m,i):_) e@Estado{mapaEstado=mapa} t ((((_:_,jogada):_,pos):t1,n):t2) dD
        | i == n = if calculaPosicaoMinhoca m == pos then
                        (i,jogada)
                   else if existeCaminho then
                            (i,jogadaMove)
                        else comparaListaDeDanos l e t ((t1,n):t2) dD
        | otherwise = comparaListaDeDanos l e t t2 dD
    where (_,jogadaMove,_) = calculaJogada (i,listaAlgoritmo,existeCaminho) e
          listaAlgoritmo = funcaoChegaNaPosicao i maxDist e [pos] Outra
          maxDist = 7*log(fromIntegral(div u 2))
          (_,u) = dimensaoMatriz mapa
          existeCaminho = not(null listaAlgoritmo) && length listaAlgoritmo < t
-----------------------------------------------------------------------------------------------------------------------------------------------------------------------
---------------------------------------------------------Funcoes que calculam o dano de um certo objeto----------------------------------------------------------------
-----------------------------------------------------------------------------------------------------------------------------------------------------------------------                 
{-|todosOsDisparosPossiveis| 
    -> Função que para uma 'DirecaoDestruicao' e um 'Objeto' devolve a lista de objetos de todos os possíveis disparos nas direções de acordo com
    a 'DirecaoDestruicao'
-}
todosOsDisparosPossiveis :: Objeto -> DirecaoDestruicao -> [Objeto]
todosOsDisparosPossiveis Disparo{posicaoDisparo = (x,y),direcaoDisparo = _,tipoDisparo = _,tempoDisparo = _,donoDisparo = n} Cima 
    = [Disparo{posicaoDisparo = (x,y),direcaoDisparo = Noroeste,tipoDisparo = Bazuca,tempoDisparo = Nothing,donoDisparo = n}
      ,Disparo{posicaoDisparo = (x,y),direcaoDisparo = Nordeste,tipoDisparo = Bazuca,tempoDisparo = Nothing,donoDisparo = n}  
      ,Disparo{posicaoDisparo = (x,y),direcaoDisparo = Norte,tipoDisparo = Bazuca,tempoDisparo = Nothing,donoDisparo = n}]
todosOsDisparosPossiveis Disparo{posicaoDisparo = (x,y),direcaoDisparo = _,tipoDisparo = arma,tempoDisparo = tempo,donoDisparo = n} Lados 
    = case arma of
        Bazuca -> [Disparo{posicaoDisparo = (x,y),direcaoDisparo = Oeste,tipoDisparo = arma,tempoDisparo = tempo,donoDisparo = n}
                ,Disparo{posicaoDisparo = (x,y),direcaoDisparo = Este,tipoDisparo = arma,tempoDisparo = tempo,donoDisparo = n}]
        _ ->      [Disparo{posicaoDisparo = (x,y),direcaoDisparo = Noroeste,tipoDisparo = arma,tempoDisparo = tempo,donoDisparo = n}
                ,Disparo{posicaoDisparo = (x,y),direcaoDisparo = Nordeste,tipoDisparo = arma,tempoDisparo = tempo,donoDisparo = n}]
todosOsDisparosPossiveis Disparo{posicaoDisparo = (x,y),direcaoDisparo = _,tipoDisparo = arma,tempoDisparo = tempo,donoDisparo = n} Baixo 
    = [Disparo{posicaoDisparo = (x,y),direcaoDisparo = Sudoeste,tipoDisparo = arma,tempoDisparo = tempo,donoDisparo = n}
        ,Disparo{posicaoDisparo = (x,y),direcaoDisparo = Sudeste,tipoDisparo = arma,tempoDisparo = tempo,donoDisparo = n}]

{-|associaJogada| 
    -> Função que , antes de a lista de 'Danos' ser ordenada , associa uma jogada a cada 'Danos' , de modo a simplificar o código. 
-}
associaJogada :: DirecaoDestruicao -> Int -> TipoArma -> [Danos] -> [(Danos,Jogada)]
associaJogada _ _ _[] = []
associaJogada Cima n _ ([]:t) = associaJogada Cima (n+1) Bazuca t 
associaJogada Cima n _ (h:t) = (h,Dispara Bazuca dirCima):associaJogada Cima (n+1) Bazuca t 
    where  dirCima = case n of 
                    2 -> Noroeste
                    3 -> Nordeste
                    _ -> Norte
associaJogada Lados n arma ([]:t) = associaJogada Lados (n+1) arma t 
associaJogada Lados n arma (h:t)  = (h,Dispara arma dir):associaJogada Lados (n+1) arma t 
    where dir = case n of
                    0 -> Noroeste
                    1 -> Nordeste
                    2 -> Oeste
                    _ -> Este
associaJogada Baixo n arma ([]:t) = associaJogada Baixo (n+1) arma t 
associaJogada Baixo n arma (h:t)  = (h,Dispara arma dir):associaJogada Baixo (n+1) arma t 
    where dir = case mod n 2 of
                    0 -> Sudoeste
                    _ -> Sudeste

-- | devolveTodosOsDanos| 
-- -> Função que dado uma lista de objetos e uma série de outros parâmetros ordena a lista de 'Danos' provocados pelos mesmos pelo número de 'Terra's que destroem
 --   e associa uma Jogada a cada um (que posteriormente será usada para calcular a jogada final num dado tick)
--
 --   -> /__De modo a tornar a função mais eficiente reduzimos a lista de terrenos terra para um quadrado 15x15 em redor da posição da minhoca__/
--
 --   -/__>|Nota| na tarefa3 colocamos nas guardas um "|| True" de modo a sempre a avancar o objeto,visto que ao retirar a minhoca da lista poderia haver problemas__/
-- /__e o estado dar invalido e nao executar__/
devolveTodosOsDanos :: NumMinhoca -> [Objeto] -> Estado -> DirecaoDestruicao -> TipoArma -> ([(Danos,Jogada)],Int)
devolveTodosOsDanos n l Estado{mapaEstado=mapa,minhocasEstado=mE,objetosEstado=ob} dD ta 
    = ordenaDanos (associaJogada dD i ta (map (\h -> funcaoDevolveDanosFinais (Left h) estado') l)) terrenosTerra
          where terrenosTerra = fAux (procuraTerrenos mapa Terra) (encontraIndiceLista n mE)
                estado' = Estado{mapaEstado=mapa,minhocasEstado=removeDaLista mE n,objetosEstado=ob}
                i = case ta of
                    Bazuca -> 2
                    _ -> 0
                fAux :: [Posicao] -> Maybe Minhoca -> [Posicao]
                fAux _ Nothing = []
                fAux _ (Just Minhoca{posicaoMinhoca=Nothing}) = []
                fAux _ (Just Minhoca{vidaMinhoca=Morta})  = []
                fAux lpos (Just Minhoca{posicaoMinhoca=Just (x,y)})  = case dD of
                                                                Cima -> filter(\(u,j) -> x>=u && abs(x-u) < 15 && abs(y-j) < 15) lpos
                                                                _ -> filter(\(u,j) -> x<=u && abs(x-u) <  15 && abs(y-j) < 15) lpos
{-|funcaoDevolveDanosFinais| 
    -> Avança o estado com um objeto até obter os danos causados pelo mesmo
-}
funcaoDevolveDanosFinais :: Either Objeto Danos -> Estado -> Danos
funcaoDevolveDanosFinais (Left ob) estado = funcaoDevolveDanosFinais (avancaObjeto estado 0 ob) estado
funcaoDevolveDanosFinais(Right d) _ = d

{-|calculaDanosPossiveis| 
    -> Para todas as posições livres já filtradas , calcula todos os objetos possíveis de uma direcaoDestruicao (usando a funcao todosOsDisparosPossiveis)
    e , após obter a lista do devolveTodosOsDanos desses objetos , ordena a lista tendo em conta o número de terrenos destruídos (as funções de ordenação serão
    posteriormente definidas)
-}
calculaDanosPossiveisObjeto :: [Posicao] -> NumMinhoca -> Estado -> TipoArma -> DirecaoDestruicao -> (([([(Danos,Jogada)],Posicao)],Int), NumMinhoca)
calculaDanosPossiveisObjeto [] n _ _ _= (([],0),n)
calculaDanosPossiveisObjeto l n e ob dD = case ob of
                                Bazuca -> (ordenar(map (\pos -> (devolveTodosOsDanos n (todosOsDisparosPossiveis Disparo{posicaoDisparo = pos ,direcaoDisparo = Norte
                                            ,tipoDisparo = Bazuca,tempoDisparo = Nothing,donoDisparo = n} dD) e dD Bazuca,pos)) l) , n)
                                Dinamite -> (ordenar(map (\pos -> (devolveTodosOsDanos n (todosOsDisparosPossiveis Disparo{posicaoDisparo = pos ,direcaoDisparo = Norte
                                            ,tipoDisparo = Dinamite,tempoDisparo = Just 4,donoDisparo = n} dD) e dD Dinamite,pos)) l) , n)
                                _ -> (([],0),n)

{-|todosObjetos| 
    -> Para uma direcaoDestruicao e uma lista de posições livres no estado , filtra as posições livres num raio dependente do mapa do estado e calcula
    os estragos de uma dada minhoca para a direção pretendida
-}
todosObjetos :: DirecaoDestruicao -> Estado -> NumMinhoca -> [Posicao] -> [(([([(Danos,Jogada)],Posicao)],Int),NumMinhoca)]
todosObjetos dD estado@(Estado{minhocasEstado=lMe,mapaEstado=m,objetosEstado=ob}) n posLivres
    = case dD of 
        Lados -> if temDisparoBazuca then
                    [calculaDanosPossiveisObjeto posicoesLivresFinal n estado Bazuca dD]
                 else  [calculaDanosPossiveisObjeto posicoesLivresFinal n estado Dinamite dD | temDisparoDinamite]
        _ -> ([calculaDanosPossiveisObjeto posicoesLivresFinal n estado Bazuca dD | temDisparoBazuca])
    where temDisparoBazuca = temMunicao minhoca Bazuca 
          temDisparoDinamite = temMunicao minhoca Dinamite
          (u,j) = dimensaoMatriz m
          maxDistX = case dD of 
                        Cima -> 5*log(fromIntegral(div u 2))
                        _ -> 3*log(fromIntegral(div u 2))
          maxDistY =  case dD of 
                        Cima -> 5*log(fromIntegral(div j 2))
                        _ -> 3*log(fromIntegral(div j 2))
          novoPosLivres = filter(\c -> ePosicaoEstadoLivre c estado' ) posLivres
          posicoesLivresFinal = sortMaisProxima(posLivresMinhoca minhoca novoPosLivres maxDistX maxDistY dD) posminhoca
          minhoca = encontraIndiceLista1 n lMe
          estado' = Estado{mapaEstado=m,objetosEstado=ob,minhocasEstado=removeDaLista lMe n}
          posminhoca = calculaPosicaoMinhoca minhoca
-------------------------------------------------------------------------------------------------------------------------------------------------------------------
-------------------------------------------Funcoes que dado todos os danos possiveis calcula os que causam mais estragos e ordena a lista--------------------------
-------------------------------------------------------------------------------------------------------------------------------------------------------------------
{-|calculaEstragos| 
    -> Função que dado uma minhoca e uma DirecaoDestruicao retorna todos os danos que a minhoca consegue causar (tendo em conta uma distância máxima para onde ela
    se move e um raio para o número de terras afetados , de modo a melhorar a eficiência do código)
-}
calculaEstragos :: Estado -> NumMinhoca-> DirecaoDestruicao -> [([([(Danos,Jogada)],Posicao)],NumMinhoca)]
calculaEstragos estado@Estado{mapaEstado =mapa} n dD
        |   validaEstado estado =  ordenaListaFinal $ alteraLista $ todosObjetos dD estado n $ procuraTerrenos mapa Ar
        |   otherwise = []
{-|alteraLista| 
    -> Autoexplicativa (ver definição da função)
-}
alteraLista :: [(([([(Danos,Jogada)],Posicao)],Int),NumMinhoca)] -> [([([(Danos,Jogada)],Posicao)],NumMinhoca,Int)]
alteraLista [] = []
alteraLista (((l,i),n):t) = (l,n,i):alteraLista t
--------------------------------------------------------------------------------------------------------------------------------------------------------------------
-------------------------------------------------------------- ««Segundo Plano da tática»» -------------------------------------------------------------------------
--------------------------------------------------------------------------------------------------------------------------------------------------------------------
-- |funcaoAvancaMinhocas|
--    -> /__««Segundo Plano da tática»»__/
--
--        -> Função que , caso a minhoca não consiga destruir terrenos , tenta fazer com que a mesma perca o máximo de pontos de vida possível,
--        disparando dinamite ou bazuca contra si mesma , ou saindo para fora do mapa, ou atirando se para a água
--
--        -> Se esta estratégia não funcionar executa o terceiro e último plano da tática , a função 'ondeAvanca' , que será posteriormente explicada

funcaoAvancaMinhocas :: [Minhoca] -> Estado -> Ticks -> NumMinhoca -> (NumMinhoca,Jogada)
funcaoAvancaMinhocas [] estado@Estado{mapaEstado=mapa} _ _ = ondeAvanca estado 0 (procuraTerrenos mapa Terra) --(0.Move Norte)
funcaoAvancaMinhocas (Minhoca{vidaMinhoca=Morta}:t) estado ticks n = funcaoAvancaMinhocas t estado ticks (n+1)
funcaoAvancaMinhocas (Minhoca{posicaoMinhoca=Nothing}:t) estado ticks n = funcaoAvancaMinhocas t estado ticks (n+1)
funcaoAvancaMinhocas (h@Minhoca{vidaMinhoca=Viva _ ,posicaoMinhoca=Just pos}:t) estado@Estado{mapaEstado = mapa} ticks nMinhoca
    | temMunicao h Dinamite || temMunicao h Bazuca
                =   if temMunicao h Dinamite then 
                        (nMinhoca,Dispara Dinamite Sul)
                    else (nMinhoca,Dispara Bazuca Sul)
    | otherwise = if estaNaBorda pos dim then
                        (n,jogadaMapa)
                  else  if (saiForaDoMapa && lFM <ticks && lFM>0) || (chegaNaAgua && lCA <ticks && lCA>0) then 
                            (num,jogada)
                        else funcaoAvancaMinhocas t estado ticks (nMinhoca+1)
                    where (_,lForaDoMapa,saiForaDoMapa) = saiDoMapaOuAgua h nMinhoca estado ForaDoMapa
                          (_,lChegaNaAgua,chegaNaAgua) = saiDoMapaOuAgua h nMinhoca estado ParaAgua
                          lFM = length lForaDoMapa
                          lCA = length lChegaNaAgua
                          (listaMaisRapida,bool)= calculaListaMaisRapida (lForaDoMapa,saiForaDoMapa,lFM) (lChegaNaAgua,chegaNaAgua,lCA)
                          (num,jogada,_) = calculaJogada (nMinhoca,listaMaisRapida,bool) estado
                          (n,jogadaMapa,_) = calculaJogada (nMinhoca,[pos],True) estado
                          dim = dimensaoMatriz mapa
{- |calculaListaMaisRapida|
    -> Função que de modo a otimizar jogadas , dado uma lista com o caminho mais curto até fora do mapa e outra lista com o caminho mais curto até
    a posição mais próxima de água , calcula qual destas duas é mais rápida e devolve essa mesma
-}
calculaListaMaisRapida :: ([Posicao],Bool,Int) -> ([Posicao],Bool,Int) -> ([Posicao],Bool)
calculaListaMaisRapida (l1,foraDoMapa,tamanho1) (l2,caiNaAgua,tamanho2)
    | tamanho1 == 0 || tamanho2 == 0 =
            if tamanho1 == 0 then 
                (l2,caiNaAgua)
            else (l1,foraDoMapa)
    | tamanho1<tamanho2 = (l1,True)
    | otherwise = (l2,True)
{- |estaNaBorda|
    -> autoexplicativa
-}
estaNaBorda :: Posicao -> Dimensao -> Bool
estaNaBorda (x,y) (_,j) = x==0 || y==0 || y==j


-----------------------------------------------------------------------------------------------------------------------------------------------------------------------
-------------------------------------------Verifica se uma Minhoca chega numa Posicao e retorna o Caminho mais proximo para tal----------------------------------------
-----------------------------------------------------------------------------------------------------------------------------------------------------------------------
{- |chegaNaPosicao|
    -> Funcao que dado uma minhoca , uma estimativa e uma posição pretendida , executa o algoritmoPosicao e calcula o caminho mais rápido de modo
    a conseguir chegar à posição pretendida apartir da posição inicial da Minhoca , devolvendo um numeroMinhoca e uma lista de posições (sendo essa lista
    os pares de coordenadas do caminho mais curto possível até à posição que pretendemos)
-}
chegaNaPosicao :: NumMinhoca -> Posicao -> Estado -> Estimativa -> PosicaoDestino -> (NumMinhoca,[Posicao])
chegaNaPosicao numM posDesejada@(_,j) Estado{minhocasEstado = lMe ,mapaEstado = m,objetosEstado=ob} estimativa pD
    | x<0 || y <0 = (-1,[])
    | otherwise = (numM,filtraCaminho listaPosicoes)
        where minhocaSelecionada@Minhoca{posicaoMinhoca= Just (x,y)} = auxEncontraMinhoca (encontraIndiceLista numM lMe)
              estado' =Estado{mapaEstado=m,minhocasEstado=removeDaLista lMe numM,objetosEstado=ob}
              listaPosicoes = algoritmoPosicao posDesejada (x,y) minhocaSelecionada bool (not bool) dir estimativa estado' [[(x,y)]] pD
              dir = if bool then 
                        Esquerda 0
                    else Direita 0
              bool = j<y
              auxEncontraMinhoca :: Maybe Minhoca -> Minhoca
              auxEncontraMinhoca (Just minhoca@Minhoca{posicaoMinhoca=Just _}) = minhoca
              auxEncontraMinhoca _ = Minhoca{posicaoMinhoca=Just (-1,-1),vidaMinhoca=Morta,jetpackMinhoca=0
                                            ,dinamiteMinhoca=0,bazucaMinhoca=0,minaMinhoca=0,escavadoraMinhoca=0}
{- |filtraCaminho|
    -> Funcao que após ser executado o algoritmoPosicao recebe o output dessa mesma função e calcula o caminho mais curto de uma posição
    A até uma posição B
-}
filtraCaminho :: [[Posicao]] -> [Posicao]
filtraCaminho [] = []
filtraCaminho [x] = x
filtraCaminho (h1:h2:t) | length h1 <= length h2 
                            = filtraCaminho (h1:t)
                        | otherwise = filtraCaminho(h2:t)
{- |funcaoChegaNaPosicao|
    -> Funcao que dado uma minhoca , uma estimativa e uma lista de posições (anteriormente ordenada por algum motivo específico) , executa a função chegaNaPosicao
    ,ou seja, verifica para uma lista de posições se a minhoca consegue chegar a essa posição e , se conseguir , não continua a executar para as próximas posições,
    de modo a otimizar tempo
-}
funcaoChegaNaPosicao :: NumMinhoca -> Estimativa -> Estado -> [Posicao] -> PosicaoDestino -> [Posicao]
funcaoChegaNaPosicao  _ _ _ [] _ = []
funcaoChegaNaPosicao nMinhoca estimativa estado (h:t) pD
    | not (null listaAlgoritmo) = listaAlgoritmo
    | otherwise = funcaoChegaNaPosicao nMinhoca estimativa estado t pD
        where (_,listaAlgoritmo) = chegaNaPosicao nMinhoca h estado estimativa pD
-- |saiDoMapaOuAgua|
--
 --  -> Funcao Principal de verificar se a minhoca sai do mapa (i.e, chega a uma posição de extremo do mapa),ou se esta consegue chegar a uma
 --   posição de 'Agua'.
--
--    -> Antes de executar as funções 'chegaNaPosicao' (e posteriormente a algoritmoPosicao), executa um quickSort de modo a ordenar a lista
 --   de extremos ou de posições de Água , tendo em conta as posições mais próximas da 'Minhoca' , de modo a otimizar as jogadas/ticks necessárias 
--
saiDoMapaOuAgua::  Minhoca -> NumMinhoca -> Estado -> PosicaoDestino -> (NumMinhoca,[Posicao],Bool)
saiDoMapaOuAgua Minhoca{posicaoMinhoca = Nothing} n _ _= (n,[],False)
saiDoMapaOuAgua Minhoca{vidaMinhoca = Morta} n _ _= (n,[],False)
saiDoMapaOuAgua Minhoca{posicaoMinhoca = Just (xi,yi),vidaMinhoca = Viva _} indice 
    estado@Estado{mapaEstado = mapa,minhocasEstado=lMe,objetosEstado=ob} pDestino
    | not (ePosicaoValida (xi,yi) (dimensaoMatriz mapa) ) = (indice,[],True)
    | otherwise = case pDestino of
                    ForaDoMapa -> (indice,saiMaisRapidamente,boolMapa)
                    _ -> (indice,chegaNaAgua,boolAgua)
        where boolMapa = not (null saiMaisRapidamente)
              boolAgua = not (null chegaNaAgua)
              dim@(_,u) = dimensaoMatriz mapa
              lExtremos = extremosMatrizFiltra (posicoesExtremos dim)
              lExtremosFiltrada = sortMaisProxima(filter (\h -> ePosicaoEstadoLivre h estado') lExtremos) (xi,yi)
              lAgua = procuraTerrenos mapa Agua
              lAguaFiltrada = sortMaisProxima(filter (\h -> ePosicaoEstadoLivre h estado') lAgua) (xi,yi)
              chegaNaAgua = funcaoChegaNaPosicao indice estimativaTicks estado lAguaFiltrada pDestino
              estimativaTicks = 9.6*log(fromIntegral(div u 2))
              saiMaisRapidamente = funcaoChegaNaPosicao indice estimativaTicks estado lExtremosFiltrada pDestino
              estado' = Estado{mapaEstado = mapa,minhocasEstado=removeDaLista lMe indice,objetosEstado=ob}
{-|calculaJogada|
    -> Função que pega num número de minhoca , numa lista de posições , e num bool (se chega numa posição ou não),
    e retorna a jogada necessária de modo a ir de uma posição A até uma posição adjacente B
-}
calculaJogada :: (NumMinhoca,[Posicao],Bool) -> Estado -> (NumMinhoca,Jogada,Bool)
calculaJogada (_,_,False) e@Estado{mapaEstado=mapa} = (a,b,True)
            where (a,b) = ondeAvanca e 0 (procuraTerrenos mapa Terra)
calculaJogada(i,l,True) estado@Estado{mapaEstado=mapa,minhocasEstado=mE,objetosEstado=ob}= jogadaAux (reverse l)
    where (_,coluna) = dimensaoMatriz mapa
          jogadaAux :: [Posicao]  -> (NumMinhoca,Jogada,Bool)
          jogadaAux [(x,y)] | x == 0 = if ePosicaoEstadoLivre (x+1,y) estado' && temMunJetpack then
                                            (i,Dispara Jetpack Norte,True)
                                       else(i,Move Norte,True)
                            | not (ePosicaoEstadoLivre (x+1,y) estado') = (i,testaColuna y coluna,True)
                            | otherwise = (a,b,True) 
                                where (a,b) = ondeAvanca estado i (procuraTerrenos mapa Terra)
                                      estado' = Estado{mapaEstado=mapa,minhocasEstado=removeDaLista mE i,objetosEstado=ob}
          jogadaAux ((x,y):(e,r):_) = (i,moveMinhoca (x,y) (e,r) estado temMunJetpack,True)
          temMunJetpack = temMunicao (encontraIndiceLista1 i mE) Jetpack
-- |testaColuna|
--
 --   -> Testa a posição atual da minhoca de modo a verificar em que borda esta mesma se encontra e mover se de modo a sair do mapa,
  --  ou Mover se para Norte caso não haja jogadas possíveis nesse dado tick
  --
  --  /(Podemos garantir que não haveria jogadas possíveis pois a jogadaAux receberia apenas uma lista com só uma posição , pelo que o algoritmoPosição/
 --   /considerou que a minhoca já se encontrava na posição e , se for executada a função calculaJogada Para uma só posição/
 --  / quer dizer que não havia nada que a minhoca pudesse fazer anteriormente) /
--
testaColuna :: Int -> Int -> Jogada
testaColuna j coluna | j == 0 = Move Oeste
                     | j == coluna = Move Este
                     | otherwise = Move Norte
{-|moveMinhoca|
    -> Função que dadas duas posições(uma pos.Atual e uma pos.Pretendida) retorna a Jogada que resultaria em ir da pos.Atual até à pos.Pretendida
-}
moveMinhoca :: Posicao -> Posicao -> Estado -> Bool -> Jogada
moveMinhoca (x,y) (i,j) estado b    | dif == (-1,0) =   if ePosicaoEstadoLivre (x+1,y) estado && b then 
                                                            Dispara Jetpack Norte
                                                        else Move Norte
                                    | dif == (1,0) = Move Sul
                                    | dif  == (-1,-1) = if ePosicaoEstadoLivre (x+1,y) estado && b then 
                                                            Dispara Jetpack Noroeste
                                                        else Move Noroeste
                                    | dif == (-1,1) = if ePosicaoEstadoLivre (x+1,y) estado && b then 
                                                        Dispara Jetpack Nordeste
                                                      else Move Nordeste
                                    | dif == (0,-1) = Move Oeste
                                    | dif == (0,1) = Move Este
                                    | dif == (1,-1) = Move Sudoeste
                                    | otherwise = Move Sudeste
        where dif = (i-x,j-y)
{-|ondeAvanca|
    -> Função executada por último de todas na jogada tática (em termos de tática)
    -> Esta função serve para fazer com que a minhoca utilize a escavadora caso seja possível e é basicamente um último recurso caso não consiga fazer
    mais nada
-}
ondeAvanca :: Estado -> NumMinhoca -> [Posicao] -> (NumMinhoca,Jogada)
ondeAvanca Estado{minhocasEstado=Minhoca{posicaoMinhoca=Just pos@(_,j),escavadoraMinhoca=mun,vidaMinhoca=Viva _}:t,mapaEstado=mapa} numM lista
    | mun>0 = calculaJogadaEscavadora lDirecao lista 
    | j<0 = ondeAvanca novoEstado (numM+1) lista
    | otherwise = ondeAvanca novoEstado (numM+1) lista
            where lDirecao = [Sul,Norte,Este,Oeste,Nordeste,Noroeste,Sudeste,Sudoeste]
                  novoEstado = Estado{minhocasEstado=t,mapaEstado=mapa,objetosEstado=[]}
                  calculaJogadaEscavadora :: [Direcao] -> [Posicao] -> (NumMinhoca,Jogada)
                  calculaJogadaEscavadora [] _ = ondeAvanca novoEstado (numM+1) lista
                  calculaJogadaEscavadora (h:t1) l | elem (movePosicao h pos) l = (numM,Dispara Escavadora h)
                                                   | otherwise = calculaJogadaEscavadora t1 l
ondeAvanca Estado{minhocasEstado=Minhoca{posicaoMinhoca=Nothing}:t,mapaEstado=mapa} numM lista 
    = ondeAvanca novoEstado (numM+1) lista
        where novoEstado = Estado{minhocasEstado=t,mapaEstado=mapa,objetosEstado=[]}
ondeAvanca Estado{minhocasEstado=Minhoca{vidaMinhoca=Morta}:t,mapaEstado=mapa} numM lista 
    = ondeAvanca novoEstado (numM+1) lista
        where novoEstado = Estado{minhocasEstado=t,mapaEstado=mapa,objetosEstado=[]}
ondeAvanca _ _ _ = (0,Move Norte)


--------------------------------------------------------------------------------------------------------------------------------------------------------------------
---------------------------------------------------------------Encontrar todos os Terrenos de um dado Tipo----------------------------------------------------------
--------------------------------------------------------------------------------------------------------------------------------------------------------------------
-- |procuraTerrenos
 --
 --   -> A função 'procuraTerrenos' executa estas duas de modo a obter no final uma lista de par de coordenadas de todas as posições de uma matriz 
--    respectivas a um dado terreno

procuraTerrenos :: Mapa -> Terreno -> [Posicao]
procuraTerrenos [] _ = []
procuraTerrenos mapa terreno = funcaoTerreno terreno mapa $ calculaPosicoes $ dimensaoMatriz mapa

-- |funcaoTerreno 
--
--  -> A função 'funcaoTerreno' pega um dado terreno e num mapa e filtra as posições que correspondem a esse mesmo terreno
funcaoTerreno :: Terreno -> Mapa -> [Posicao] -> [Posicao]
funcaoTerreno _ _ [] = []
funcaoTerreno terreno mapa l
    = filter (\terrenoAtual ->  encontraPosicaoMatriz1 terrenoAtual mapa == terreno) l
-- |calculaPosicoes 
--
--     -> A função 'calculaPosicoes' pega numa dimensão de um mapa e calcula todos os pares de coordenadas das posições do mapa    
calculaPosicoes :: Dimensao -> [Posicao]
calculaPosicoes (i,j) | i>=0 = calculaLinha i j ++ calculaPosicoes (i-1,j)
                      | otherwise = []
    where calculaLinha :: Int -> Int -> [Posicao]
          calculaLinha ind coluna
            | coluna >= 0 = (ind,coluna):calculaLinha ind (coluna-1)
            | otherwise = []


-----------------------------------------------------------------------------------------------------------------------------------------------------------------------
-------------------------------------------------------------Funcoes Interessantes sobre minhocas----------------------------------------------------------------------
-----------------------------------------------------------------------------------------------------------------------------------------------------------------------
-- |'temMunicaoMinhocas'/'municaoUmaMinhoca'|'temMunicao'|
--
--    -> Funções que agem sobre uma minhoca e a munição da mesma e devolvem um bool baseado no que é preciso 

temMunicaoMinhocas :: [Minhoca] -> Bool
temMunicaoMinhocas [] = False
temMunicaoMinhocas l = foldr ((||).municaoUmaMinhoca) False l
municaoUmaMinhoca :: Minhoca -> Bool
municaoUmaMinhoca Minhoca{bazucaMinhoca = mun2,escavadoraMinhoca=_,minaMinhoca=_,dinamiteMinhoca=mun5}
        =  mun2 > 0 || mun5 >0
temMunicao :: Minhoca -> TipoArma -> Bool
temMunicao Minhoca{posicaoMinhoca=Nothing} _= False
temMunicao Minhoca{vidaMinhoca=Morta} _= False
temMunicao Minhoca{jetpackMinhoca = m1,minaMinhoca=m2,bazucaMinhoca=m3,dinamiteMinhoca=m4,escavadoraMinhoca=m5} arma
    = case arma of
        Jetpack -> m1>0
        Mina -> m2>0
        Bazuca -> m3>0
        Dinamite -> m4>0
        _ -> m5>0
{-|calculaPosicaoMinhoca|
    -> Função que obrigatoriamente devolve uma posição de uma minhoca (mesmo sendo inválida) , de modo a resolver casos de incomplete patterns 
-}
calculaPosicaoMinhoca :: Minhoca -> Posicao
calculaPosicaoMinhoca Minhoca{posicaoMinhoca=Nothing} = (-1,-1)
calculaPosicaoMinhoca Minhoca{vidaMinhoca=Morta} = (-1,-1)
calculaPosicaoMinhoca Minhoca{posicaoMinhoca=Just k} = k
{-|posLivresMinhoca| 
    -> Função que dado uma minhoca , uma DirecaoDestruicao e uma distância horizonal e vertical e uma lista de posições livres , filtra as mesmas 
   de modo a otimizar o código
-}
posLivresMinhoca :: Minhoca -> [Posicao] -> Float -> Float -> DirecaoDestruicao -> [Posicao]
posLivresMinhoca Minhoca{posicaoMinhoca=Just (x,y),vidaMinhoca= Viva _} lista maxDistX maxDistY dD
    = case dD of
        Cima -> filter (\(p1,p2) -> fromIntegral(x-p1)<maxDistX && fromIntegral(abs(y-p2))<maxDistY && x>=p1 ) lista
        _ -> filter (\(p1,p2) -> fromIntegral(abs(x-p1))<maxDistX && fromIntegral(abs(y-p2))<maxDistY ) lista
posLivresMinhoca _ _ _ _ _= []


-----------------------------------------------------------------------------------------------------------------------------------------------------------------------
-----------------------------------------------------------Funções de ordenação de Listas------------------------------------------------------------------------------
-----------------------------------------------------------------------------------------------------------------------------------------------------------------------
{-|sortMaisProxima| 
    -> Função que ordena a lista de procura de posições para ser em ordem crescente , tendo em conta a distância dessa mesma posição
    à posição da minhoca
-}
sortMaisProxima :: [Posicao] -> Posicao -> [Posicao]
sortMaisProxima [] _ = []
sortMaisProxima ((p1,p2):t) (x,y) = sortMaisProxima [k | k@(k1,k2) <- t , (k1-x)*(k1-x) + (k2-y)*(k2-y) < d] (x,y) ++ [(p1,p2)]
                                    ++ sortMaisProxima [k | k@(k1,k2) <- t , (k1-x)*(k1-x) + (k2-y)*(k2-y) >= d] (x,y)
            where d = (p1-x)*(p1-x) + (p2-y)*(p2-y)
{-|encontraMinhocaPosicaoMaisAcima| 
    -> Função que ordena a lista uma lista de Pares (Minhoca,NumMinhoca) , de modo a que a minhoca que se encontra na linha mais acima
    esteja na cabeça da lista
-}
encontraMinhocaPosicaoMaisAcima :: [(Minhoca,NumMinhoca)] -> [(Minhoca,NumMinhoca)]
encontraMinhocaPosicaoMaisAcima [] = []
encontraMinhocaPosicaoMaisAcima ((Minhoca{posicaoMinhoca=Nothing},_):t) = encontraMinhocaPosicaoMaisAcima t 
encontraMinhocaPosicaoMaisAcima ((Minhoca{vidaMinhoca=Morta},_):t) = encontraMinhocaPosicaoMaisAcima t
encontraMinhocaPosicaoMaisAcima ((minhoca@Minhoca{posicaoMinhoca=Just (x,y)},n):t) 
            = encontraMinhocaPosicaoMaisAcima[ h | h@(m,_) <- t , encontraSeEmCima m (x,y)] 
                                                ++ 
                                           [(minhoca,n)] 
                                                ++ 
              encontraMinhocaPosicaoMaisAcima[ h | h@(m,_) <- t , not(encontraSeEmCima m (x,y))]
                    where encontraSeEmCima :: Minhoca -> Posicao -> Bool
                          encontraSeEmCima Minhoca{posicaoMinhoca=Nothing} _ = False
                          encontraSeEmCima Minhoca{vidaMinhoca=Morta} _ = False
                          encontraSeEmCima Minhoca{posicaoMinhoca=Just (i,_)} (x1,_) = i<x1
{-|ordenaDanos|
    -> Função que para uma lista de pares (danos associada a uma jogada),calcula o máximo de números de terras destrúidos por essa lista para uma dada jogada
    e ordena os pares por esse mesmo número de terrenos destruídos 
-}
ordenaDanos :: [(Danos,Jogada)] -> [Posicao] -> ([(Danos,Jogada)],Int)
ordenaDanos lD lP = (sortListaDanos listaNova , maxDanos)
        where maxDanos = calculaMaxDanos listaNova 0 
              listaNova = zip lD (map (\h -> danosParaInt h lP) lD)
{-|ordenaDanos|
    -> Função que para um par Danos jogada associa um inteiro tendo em conta o número de terras destruídas por essa jogada
-}
danosParaInt :: (Danos,Jogada) -> [Posicao] -> Int
danosParaInt ([],_) _ = 0
danosParaInt ((pos,_):t,k) lista 
    | elem pos lista = 1 + danosParaInt (t,k) lista
    | otherwise = danosParaInt (t,k) lista
{-|ordenaDanos|
    -> Função que calcula o maior número de terrenos destrúidos para uma jogada numa lista de (Danos,Jogada) associados a um inteiro
-}
calculaMaxDanos :: [((Danos,Jogada),Int)] -> Int -> Int
calculaMaxDanos [] n = n
calculaMaxDanos ((_,nDanos):t) n = calculaMaxDanos t (max nDanos n)
{-|sortListaDanos| 
    -> Função que ordena uma Lista de ((Danos,Jogada),Int) tendo em conta a lista de danos associada a uma jogada que destroi mais terrenos terra
    (o número de terrenos terra destruídos seria o INT)
-}                    
sortListaDanos :: [((Danos,Jogada),Int)] -> [(Danos,Jogada)]
sortListaDanos [] =[]
sortListaDanos [(_,0)] = []
sortListaDanos ((d,n):t) = sortListaDanos[x | x@(_,i)<- t , i>n] ++ [d] ++ sortListaDanos[x | x@(_,i) <- t , i<n]
-- | ordenaListaFinal| 
--
 --   -> Função que dado a Lista final da todosOsObjetos , após se alterar a lista , ordena as minhocas tendo em conta a minhoca que destroi mais terrenos 'Terra'.
 -- 
 --   -> /__!!NOTA!! Atualmente esta função não serve para propriamente nada , pois o código foi alterado e já não existe necessidade de ordenar as minhocas pois executa uma__/
 --   /__de cada vez , mas decidi manter pois não causa grandes problemas a nivel de eficiência e é uma lembrança da antiga tática__/ 
-- 
ordenaListaFinal :: [([([(Danos,Jogada)],Posicao)],NumMinhoca,Int)] -> [([([(Danos,Jogada)],Posicao)],NumMinhoca)]
ordenaListaFinal [] = []
ordenaListaFinal ((lDanosP,n,k):xs) = ordenaListaFinal [x1 | x1@(_,_,i)<-xs , i>k] ++ [(lDanosP,n)] ++ ordenaListaFinal [x1 | x1@(_,_,i)<-xs,i<=k]
{-|ordenar| 
    -> Executa a função maxDmg para calcular para todas as posições o máximo de Dano delas (inútil atualmente)
    -> Executa a função sortListaDanosPosicao para ordenar as posições por maior número de terrenos destruídos (bastante útil)
-}   
ordenar :: [(([(Danos,Jogada)],Int),Posicao)] -> ([([(Danos,Jogada)],Posicao)],Int)
ordenar [] = ([],0)
ordenar lista = (sortListaDanosPosicao lista,maxDmg lista 0)
{-|maxDmg| 
    -> calcula o máximo de terrenos destruídos para uma lista de posições onde cada uma está associada a um número de terrenos destruídos
-}   
maxDmg :: [(([(Danos,Jogada)],Int),Posicao)] -> Int -> Int
maxDmg [] i = i
maxDmg (((_,n),_):t) i = maxDmg t (max n i)
{-|sortListaDanosPosicao| 
    -> Função que dado uma lista de posições com os respetivos terrenos de terra destruídos associados , ordena essa lista de forma decrescente
    a passo que as posições onde existe uma jogada que destroí mais terrenos terra que em outra posição se encontram na parte esquerda da lista
-}   
sortListaDanosPosicao :: [(([(Danos,Jogada)],Int),Posicao)]-> [([(Danos,Jogada)],Posicao)]
sortListaDanosPosicao [] = []
sortListaDanosPosicao (((lD,n),pos):t) = sortListaDanosPosicao[x | x@((_,i),_) <- t , i>n] ++ [(lD,pos)] ++ sortListaDanosPosicao[x | x@((_,i),_) <- t , i<n]

-----------------------------------------------------------------------------------------------------------------------------------------------------------------------
-----------------------------------------------------------------Calculam os Extremos de um Mapa-----------------------------------------------------------------------
-----------------------------------------------------------------------------------------------------------------------------------------------------------------------
{-|extremosMatrizFiltra| 
    -> Função que filtra as posições dos Extremos da matriz , de modo a não haver repetidas
-}
extremosMatrizFiltra :: [Posicao] -> [Posicao]
extremosMatrizFiltra [] = []
extremosMatrizFiltra (h:t) | elem h t = extremosMatrizFiltra t
                           | otherwise = h:extremosMatrizFiltra t
{-|posicoesExtremos| 
    -> Função que dado uma dimensão do mapa calcula em par de coordenadas todos os extremos do mapa
-}
posicoesExtremos :: Dimensao -> [Posicao]
posicoesExtremos (i,j) = calculaLinhas (i,j) (i,j) ++ calculaColunas (i,j) (i,j)
    where calculaLinhas :: Dimensao -> Dimensao -> [Posicao]
          calculaLinhas (d1,d2) (x,y) | y==0 && x==0 = [(0,0)]
                                      | d1==0 = (0,y):calculaLinhas (0,d2) (0,y-1)
                                      | d2==0 = (x,0):calculaLinhas (d1-x,d2) (0,y)
                                      | otherwise = (d1,d2):calculaLinhas (d1,d2-1) (x,y)
          calculaColunas :: Dimensao -> Dimensao -> [Posicao]
          calculaColunas (d1,d2) (x,y) | x==0 = [(0,0)]
                                       | d2==0 = (x,0):calculaColunas (d1,d2) (x-1,y)
                                       | d1==0 = (0,y):calculaColunas (d1,d2-y) (x,y)
                                       | otherwise = (d1,d2):calculaColunas (d1-1,d2) (x,y)


-----------------------------------------------------------------------------------------------------------------------------------------------------------------------
---------------------------------------Algoritmo que verifica se uma Minhoca chega a uma posicao e retorna todas as posicoes movimentacoes dela------------------------
-----------------------------------------------------------------------------------------------------------------------------------------------------------------------
-- |algoritmoPosicao|
--    -> Função principal responsável por encontrar caminhos de uma certa posição inicial de uma minhoca até uma posição de destino , tendo em conta as regras
--    do jogo e outras 3 funções responsáveis por realizar o algoritmo de procura.
--
--    -> Esta função é , em geral, apenas responsável por considerar os casos em que a minhoca já chegou à posição pretendida , ou encontra se numa posição inválida,
--    como também outros casos mais específicos para evitar 'loops' (como por exemplo começar a subir caso se encontra na coluna da posicao pretendida de modo a 
--    evitar casos em que apenas possa chegar lá subindo , à custa de uma certa precisão)
--
-- == __Caso a posição atual não seja a desejada:__
--    -> A função executa o 'algoritmoNoAr' se estiver no 'Ar' , o 'algoritmoEsquerda' se o bool "moveEsquerda" for verdadeiro,
--   e o 'algoritmoDireita' se o bool "moveEsquerda" for falso e o bool "moveDireita" for verdadeiro. 
--
-- == __Para casos que em que não se pode mover , ou casos inválidos:__
--    ->  /Devolve a lista vazia/
--
algoritmoPosicao :: Posicao -> Posicao -> Minhoca -> Bool -> Bool -> DirecaoMovimento -> Estimativa -> Estado -> [[Posicao]] -> PosicaoDestino -> [[Posicao]]
algoritmoPosicao posPretendida@(p1,p2) posInicial
        minhoca@Minhoca{posicaoMinhoca = Just posAtual@(x,y) ,jetpackMinhoca = mJ
                        ,bazucaMinhoca=mB,minaMinhoca = mM,dinamiteMinhoca=mD
                        ,escavadoraMinhoca=mE,vidaMinhoca = k} movEsquerda movDireita dir ticksEsperados estado@Estado{mapaEstado=mapa} l@(h:t) pD
    | posInicial == posPretendida = l
    | otimizadora posInicial l 0 = []
    | ticksEsperados < 0 = []
    | not (ePosicaoValida posAtual dim) || not(ePosicaoEstadoLivre posPretendida estado) = []
    | encontraPosicaoMatriz1 posAtual mapa == Agua = case pD of
                                                        ParaAgua -> l
                                                        _ -> []
    | (p2==y) && p1<x && ePosicaoEstadoLivre (x-1,y) estado
                =  if ePosicaoEstadoLivre(x+1,y) estado then 
                        if mJ>0 then
                            algoritmoPosicao posPretendida posInicial Minhoca{posicaoMinhoca = Just (x-1,y) ,jetpackMinhoca = mJ-1
                                        ,bazucaMinhoca=mB,minaMinhoca = mM,dinamiteMinhoca=mD
                                        ,escavadoraMinhoca=mE,vidaMinhoca = k} movEsquerda movDireita dir (ticksEsperados-1) estado (((x-1,y):h):t) pD
                        else []
                    else algoritmoPosicao posPretendida posInicial Minhoca{posicaoMinhoca = Just (x-1,y) ,jetpackMinhoca = mJ
                                        ,bazucaMinhoca=mB,minaMinhoca = mM,dinamiteMinhoca=mD
                                        ,escavadoraMinhoca=mE,vidaMinhoca = k} movEsquerda movDireita dir (ticksEsperados-1) estado (((x-1,y):h):t) pD               
    | p1==x && p2==y = case pD of
                        ForaDoMapa -> if not(ePosicaoEstadoLivre (x+1,y) estado) || mJ>0 then
                                        l
                                      else []
                        _ ->  l                   
    | ePosicaoEstadoLivre (x+1,y) estado =
        if (x,y)==posInicial then 
            algoritmoPosicao posPretendida posInicial Minhoca{posicaoMinhoca = Just (x+1,y) ,jetpackMinhoca = mJ
                                                    ,bazucaMinhoca=mB,minaMinhoca = mM,dinamiteMinhoca=mD
                                                    ,escavadoraMinhoca=mE,vidaMinhoca = k} movEsquerda movDireita dir 
                                (ticksEsperados-1) estado (((x+1,y):h):t) pD
        else    if movEsquerda || movDireita then
                    algoritmoNoAr posPretendida posInicial minhoca movEsquerda movDireita dir ticksEsperados estado l pD
                else []
    | not(ePosicaoValida (x+1,y) dim) = algoritmoNoAr posPretendida posInicial minhoca movEsquerda movDireita dir ticksEsperados estado l pD
    | otherwise = if movEsquerda then
                        algoritmoEsquerda posPretendida posInicial minhoca movDireita dir ticksEsperados estado l pD
                  else if movDireita then
                            algoritmoDireita posPretendida posInicial minhoca movEsquerda dir ticksEsperados estado l pD
                       else []
                            where dim = dimensaoMatriz mapa
-- |algoritmoEsquerda|
--
--    -> Função que calcula o movimento para a esquerda de uma minhoca para uma dada posicão pretendida.
--
--    -> Esta função tem em conta uma estimativa , que quando se tornar negativa acaba a ramificação atual.
-- 
--    -> A função executa um algoritmo com as posições adjacentes da esquerda da minhoca e vai criando ramificações e continuando a movimentação até chegar
--    a uma posição onde não pode continuar , pois atingiu o limite do mapa , ou onde apenas pode subir e , em certos casos , pode mesmo chegar a subir (e executar
--    posteriormente a executar a função algoritmo no ar após a 'algoritmoPosicao')

algoritmoEsquerda :: Posicao -> Posicao -> Minhoca -> Bool -> DirecaoMovimento -> Estimativa -> Estado -> [[Posicao]] -> PosicaoDestino -> [[Posicao]]
algoritmoEsquerda posP posI Minhoca{posicaoMinhoca= Just (x,y),jetpackMinhoca = municao,vidaMinhoca =k
                                        ,bazucaMinhoca=mB,dinamiteMinhoca=mD
                                        ,escavadoraMinhoca=mE,minaMinhoca=mM} boolMoveDireita dir estimativa estado@Estado{mapaEstado=mapa} (h:t) pD
    | estimativa<0 = []
    | posP == posEsqCima  || posP == posEsqBaixo || posP==posEsq
            = case pD of
                ForaDoMapa -> if (municao>0 || not(ePosicaoEstadoLivre (movePosicao Sul posP) estado) ) && ePosicaoEstadoLivre posP estado then 
                                (posP:h):t
                              else []
                _ -> if ePosicaoEstadoLivre posP estado then
                        (posP:h):t
                     else []
    | otimizadora posI (h:t) 0 = []
    | avancaEsquerda
        = if ePosicaoEstadoLivre posEsqBaixo estado then
            algoritmoPosicao posP posI Minhoca{posicaoMinhoca= Just posEsqBaixo,jetpackMinhoca = municao,vidaMinhoca =k
                                                    ,bazucaMinhoca=mB,dinamiteMinhoca=mD
                                                    ,escavadoraMinhoca=mE,minaMinhoca=mM} True boolMoveDireita dir (estimativa-1) estado ((posEsqBaixo:h):t) pD
          else algoritmoPosicao posP posI Minhoca{posicaoMinhoca= Just posEsq,jetpackMinhoca = municao,vidaMinhoca =k
                                                    ,bazucaMinhoca=mB,dinamiteMinhoca=mD
                                                    ,escavadoraMinhoca=mE,minaMinhoca=mM} True boolMoveDireita dir (estimativa-1) estado ((posEsq:h):t) pD
---------------------------------------------------------------------------------------------------------------------------------------------------------------------
---------------------------------------------------------------------------------------------------------------------------------------------------------------------
    | avancaParaCima || avancaParaBaixo
        = if avancaParaCima && avancaParaBaixo then
            algoritmoPosicao posP posI Minhoca{posicaoMinhoca = Just posEsqCima ,jetpackMinhoca = municao
                                                  ,vidaMinhoca =k,bazucaMinhoca=mB,dinamiteMinhoca=mD
                                                  ,escavadoraMinhoca=mE,minaMinhoca=mM} True boolMoveDireita dir (estimativa-1)estado ((posEsqCima:h):t) pD
                                                    ++
            algoritmoPosicao posP posI Minhoca{posicaoMinhoca = Just posEsqBaixo ,jetpackMinhoca = municao
                                                  ,vidaMinhoca =k,bazucaMinhoca=mB,dinamiteMinhoca=mD
                                                  ,escavadoraMinhoca=mE,minaMinhoca=mM} True boolMoveDireita dir (estimativa-1) estado ((posEsqBaixo:h):t) pD
---------------------------------------------------------------------------------------------------------------------------------------------------------------------
         else if avancaParaCima then
                algoritmoPosicao posP posI Minhoca{posicaoMinhoca = Just posEsqCima ,jetpackMinhoca = municao
                                                  ,vidaMinhoca =k,bazucaMinhoca=mB,dinamiteMinhoca=mD
                                                  ,escavadoraMinhoca=mE,minaMinhoca=mM} True boolMoveDireita dir (estimativa-1) estado ((posEsqCima:h):t) pD
              else algoritmoPosicao posP posI Minhoca{posicaoMinhoca = Just posEsqBaixo ,jetpackMinhoca = municao
                                                  ,vidaMinhoca =k,bazucaMinhoca=mB,dinamiteMinhoca=mD
                                                  ,escavadoraMinhoca=mE,minaMinhoca=mM} True boolMoveDireita dir (estimativa-1) estado ((posEsqBaixo:h):t) pD
---------------------------------------------------------------------------------------------------------------------------------------------------------------------
---------------------------------------------------------------------------------------------------------------------------------------------------------------------
    | otherwise = if not (ePosicaoValida posEsqCima dim) || not (ePosicaoValida posEsqBaixo dim) || not (ePosicaoValida posEsq dim)
                        then voltaAoInicio ++ algoritmoPosicao posP posI Minhoca{posicaoMinhoca= Just (x,y),jetpackMinhoca = municao,vidaMinhoca =k
                                                ,bazucaMinhoca=mB,dinamiteMinhoca=mD
                                                ,escavadoraMinhoca=mE,minaMinhoca=mM} False boolMoveDireita dir (estimativa-1) estado (h:t) pD
                  else if ePosicaoEstadoLivre (x-1,y) estado then
                            voltaAoInicio ++ algoritmoPosicao posP posI Minhoca{posicaoMinhoca= Just (x-1,y),jetpackMinhoca = municao,vidaMinhoca =k
                                                              ,bazucaMinhoca=mB,dinamiteMinhoca=mD,escavadoraMinhoca=mE,minaMinhoca=mM} 
                                                              False boolMoveDireita dir (estimativa-1) estado (((x-1,y):h):t) pD
                        else voltaAoInicio
                    where avancaEsquerda = ePosicaoEstadoLivre posEsq estado
                          posEsq = (x,y-1)
                          posEsqCima = (x-1,y-1)
                          posEsqBaixo = (x+1,y-1)
                          avancaParaBaixo = ePosicaoEstadoLivre posEsqBaixo estado
                          avancaParaCima = ePosicaoEstadoLivre posEsqCima estado
                          dim@(_,d2) = dimensaoMatriz mapa
                          estimativaOriginal = case pD of
                                                Outra -> 7*log(fromIntegral (div d2 2))
                                                _ -> 9.6*log(fromIntegral (div d2 2))
                          voltaAoInicio = case dir of
                                            Esquerda a -> if a==0 then 
                                                            algoritmoPosicao posP posI Minhoca{posicaoMinhoca= Just posI,jetpackMinhoca = municao,vidaMinhoca =k
                                                                ,bazucaMinhoca=mB,dinamiteMinhoca=mD
                                                                ,escavadoraMinhoca=mE,minaMinhoca=mM} False boolMoveDireita (Esquerda (a+1)) 
                                                                estimativaOriginal estado [[posI]] pD
                                                          else []
                                            _ -> [] 
-- |algoritmoDireita|
 --   -> Função praticamente idêntica à 'algoritmoEsquerda'.
 --
 --   -> Difere apenas nas direções onde se move pois , invés de ser à esquerda , agora é à direita 

algoritmoDireita :: Posicao -> Posicao -> Minhoca -> Bool -> DirecaoMovimento -> Estimativa -> Estado -> [[Posicao]] -> PosicaoDestino -> [[Posicao]]
algoritmoDireita posP posI Minhoca{posicaoMinhoca= Just (x,y),jetpackMinhoca = municao,vidaMinhoca =k
                                        ,bazucaMinhoca=mB,dinamiteMinhoca=mD,escavadoraMinhoca=mE
                                        ,minaMinhoca=mM} boolMoveEsquerda dir estimativa estado@Estado{mapaEstado=mapa} (h:t) pD
    | estimativa<0 = []
    | posP == posDirCima  || posP == posDirBaixo || posP==posDir
            = case pD of
                ForaDoMapa -> if (municao>0 || not(ePosicaoEstadoLivre (movePosicao Sul posP) estado) ) && ePosicaoEstadoLivre posP estado then 
                                (posP:h):t
                              else []
                _ -> if ePosicaoEstadoLivre posP estado then
                        (posP:h):t
                     else []
    | otimizadora posI (h:t) 0 = []
    | avancaDireita
        = if ePosicaoEstadoLivre posDirBaixo estado then
            algoritmoPosicao posP posI Minhoca{posicaoMinhoca= Just posDirBaixo,jetpackMinhoca = municao,vidaMinhoca =k
                                                    ,bazucaMinhoca=mB,dinamiteMinhoca=mD
                                                    ,escavadoraMinhoca=mE,minaMinhoca=mM} boolMoveEsquerda True dir (estimativa-1) estado ((posDirBaixo:h):t) pD
                                                             ++
            algoritmoPosicao posP posI Minhoca{posicaoMinhoca= Just (x,y),jetpackMinhoca = municao,vidaMinhoca =k
                                                    ,bazucaMinhoca=mB,dinamiteMinhoca=mD
                                                    ,escavadoraMinhoca=mE,minaMinhoca=mM} True False dir (estimativa-1) estado (((x,y):h):t) pD
          else algoritmoPosicao posP posI Minhoca{posicaoMinhoca= Just (x,y+1),jetpackMinhoca = municao,vidaMinhoca =k
                                                    ,bazucaMinhoca=mB,dinamiteMinhoca=mD
                                                    ,escavadoraMinhoca=mE,minaMinhoca=mM} boolMoveEsquerda True dir (estimativa-1) estado ((posDir:h):t) pD
-----------------------------------------------------------------------------------------------------------------------------------------------------------------------
-----------------------------------------------------------------------------------------------------------------------------------------------------------------------
    | avancaParaCima || avancaParaBaixo
        = if avancaParaCima && avancaParaBaixo then
            algoritmoPosicao posP posI Minhoca{posicaoMinhoca = Just posDirCima ,jetpackMinhoca = municao
                                                  ,vidaMinhoca =k,bazucaMinhoca=mB,dinamiteMinhoca=mD
                                                  ,escavadoraMinhoca=mE,minaMinhoca=mM} boolMoveEsquerda True dir (estimativa-1) estado ((posDirCima:h):t) pD
                                                            ++
            algoritmoPosicao posP posI Minhoca{posicaoMinhoca = Just posDirBaixo ,jetpackMinhoca = municao
                                                  ,vidaMinhoca =k,bazucaMinhoca=mB,dinamiteMinhoca=mD
                                                  ,escavadoraMinhoca=mE,minaMinhoca=mM} boolMoveEsquerda True dir (estimativa-1) estado ((posDirBaixo:h):t) pD
-----------------------------------------------------------------------------------------------------------------------------------------------------------------------
         else if avancaParaCima then
                algoritmoPosicao posP posI Minhoca{posicaoMinhoca = Just posDirCima ,jetpackMinhoca = municao
                                                  ,vidaMinhoca =k,bazucaMinhoca=mB,dinamiteMinhoca=mD
                                                  ,escavadoraMinhoca=mE,minaMinhoca=mM} boolMoveEsquerda True dir (estimativa-1) estado ((posDirCima:h):t) pD
              else algoritmoPosicao posP posI Minhoca{posicaoMinhoca = Just posDirBaixo ,jetpackMinhoca = municao
                                                  ,vidaMinhoca =k,bazucaMinhoca=mB,dinamiteMinhoca=mD
                                                  ,escavadoraMinhoca=mE,minaMinhoca=mM} boolMoveEsquerda True dir (estimativa-1) estado ((posDirBaixo:h):t) pD
-----------------------------------------------------------------------------------------------------------------------------------------------------------------------
-----------------------------------------------------------------------------------------------------------------------------------------------------------------------
    | otherwise = if not (ePosicaoValida posDirCima dim) || not (ePosicaoValida posDirBaixo dim) || not (ePosicaoValida posDir dim)
                        then voltaAoInicio ++ algoritmoPosicao posP posI Minhoca{posicaoMinhoca= Just (x,y),jetpackMinhoca = municao,vidaMinhoca =k
                                                                ,bazucaMinhoca=mB,dinamiteMinhoca=mD
                                                                ,escavadoraMinhoca=mE,minaMinhoca=mM} True False dir (estimativa-1) estado (h:t) pD         
                  else if ePosicaoEstadoLivre (x-1,y) estado then
                            voltaAoInicio ++ algoritmoPosicao posP posI Minhoca{posicaoMinhoca= Just (x-1,y),jetpackMinhoca = municao,vidaMinhoca =k
                                                        ,bazucaMinhoca=mB,dinamiteMinhoca=mD,escavadoraMinhoca=mE,minaMinhoca=mM} 
                                                    boolMoveEsquerda False dir (estimativa-1) estado (((x-1,y):h):t) pD                                     
                        else voltaAoInicio
                    where posDir = (x,y+1)
                          posDirCima = (x-1,y+1)
                          posDirBaixo = (x+1,y+1)
                          avancaParaBaixo = ePosicaoEstadoLivre posDirBaixo estado
                          avancaParaCima = ePosicaoEstadoLivre posDirCima estado
                          avancaDireita = ePosicaoEstadoLivre posDir estado
                          dim@(_,d2) = dimensaoMatriz mapa
                          estimativaOriginal = case pD of 
                                                Outra -> 7*log(fromIntegral (div d2 2))
                                                _ -> 9.6*log(fromIntegral (div d2 2))
                          voltaAoInicio = case dir of
                                            Direita a-> if a==0 then
                                                        algoritmoPosicao posP posI Minhoca{posicaoMinhoca= Just posI,jetpackMinhoca = municao,vidaMinhoca =k
                                                            ,bazucaMinhoca=mB,dinamiteMinhoca=mD
                                                            ,escavadoraMinhoca=mE,minaMinhoca=mM} True False (Direita (a+1)) 
                                                            estimativaOriginal estado [[posI]] pD
                                                        else []
                                            _ -> []
-- |algoritmoNoAr|
--   -> Função que calcula a próxima movimentação da minhoca quando esta mesma está no ar.
--
--    -> Função que possui muitas condições pois ,no Ar , a minhoca possui muitas movimentações possíveis e é por isso necessário cortar as ramificações
--    de possíveis movimentações da minhoca.
--
--    -> Esta função executa se recursivamente até atingir uma posição inválida, percorrer a mesma posição duas vezes , esgotar o tempo estimado,
 --   ou "chegar ao chão" 

algoritmoNoAr :: Posicao -> Posicao -> Minhoca -> Bool -> Bool -> DirecaoMovimento-> Estimativa -> Estado -> [[Posicao]]-> PosicaoDestino -> [[Posicao]]
algoritmoNoAr posPretendida@(x1,y1) posInicial minhoca@Minhoca{posicaoMinhoca = Just posAtual@(x,y) ,jetpackMinhoca = mJ
        ,bazucaMinhoca=mB,minaMinhoca = mM,dinamiteMinhoca=mD
        ,escavadoraMinhoca=mE,vidaMinhoca = k} movEsquerda movDireita dir ticksEsperados
        estado@Estado{mapaEstado=mapa} (h:t) pD
    | ticksEsperados < 0 = []
    | otimizadora posAtual (h:t) 1 = []
    | posPretendida == posAtual = h:t
    | not(ePosicaoEstadoLivre posAtual estado) = []
    | not(ePosicaoEstadoLivre (x+1,y) estado) && ePosicaoValida (x+1,y) dim 
            = algoritmoPosicao posPretendida posInicial minhoca (y-y1 >0) (y-y1<0) dir ticksEsperados estado (h:t) pD
    | movEsquerda =
        if x-x1>0 then
            if mJ>0 then 
                    if (validoCima && validoNoroeste) || (validoCima && validoEsquerda) || (validoEsquerda && validoNoroeste) then
                                algoritmoNoAr posPretendida posInicial Minhoca{posicaoMinhoca= Just pos1,
                                        jetpackMinhoca =mJ-1,bazucaMinhoca=mB,minaMinhoca=mM,dinamiteMinhoca=mD,
                                        escavadoraMinhoca=mE,vidaMinhoca=k} movEsquerda movDireita dir (ticksEsperados-1) estado ((pos1:h):t) pD
                                                                        ++
                                algoritmoNoAr posPretendida posInicial Minhoca{posicaoMinhoca= Just pos2,
                                        jetpackMinhoca =mJ-1,bazucaMinhoca=mB,minaMinhoca=mM,dinamiteMinhoca=mD,
                                        escavadoraMinhoca=mE,vidaMinhoca=k} movEsquerda movDireita dir (ticksEsperados-1) estado ((pos2:h):t) pD
-----------------------------------------------------------------------------------------------------------------------------------------------------------------------------
                    else algoritmoPosicao posPretendida posInicial Minhoca{posicaoMinhoca= Just posNovaEsq,
                                    jetpackMinhoca =mJ-1,bazucaMinhoca=mB,minaMinhoca=mM,dinamiteMinhoca=mD,
                                    escavadoraMinhoca=mE,vidaMinhoca=k} movEsquerda movDireita dir (ticksEsperados-1) estado ((posNovaEsq:h):t) pD
            else [] 
-----------------------------------------------------------------------------------------------------------------------------------------------------------------------------
        else if x==x1 then 
                if validoEsquerda then
                    algoritmoNoAr posPretendida posInicial Minhoca{posicaoMinhoca= Just (x,y-1),
                                        jetpackMinhoca =mJ-1,bazucaMinhoca=mB,minaMinhoca=mM,dinamiteMinhoca=mD,
                                        escavadoraMinhoca=mE,vidaMinhoca=k} True False dir (ticksEsperados-1) estado (((x,y-1):h):t) pD
                else []
            else if validoBaixo || (validoEsquerda && mJ>0) then 
                    if validoBaixo && validoEsquerda && mJ>0 then
                                algoritmoNoAr posPretendida posInicial Minhoca{posicaoMinhoca= Just (x+1,y),
                                        jetpackMinhoca =mJ,bazucaMinhoca=mB,minaMinhoca=mM,dinamiteMinhoca=mD,
                                        escavadoraMinhoca=mE,vidaMinhoca=k} True False dir(ticksEsperados-1) estado (((x+1,y):h):t) pD
                                                                        ++
                                algoritmoNoAr posPretendida posInicial Minhoca{posicaoMinhoca= Just (x,y-1),
                                        jetpackMinhoca =mJ-1,bazucaMinhoca=mB,minaMinhoca=mM,dinamiteMinhoca=mD,
                                        escavadoraMinhoca=mE,vidaMinhoca=k} True False dir(ticksEsperados-1) estado (((x,y-1):h):t) pD
--------------------------------------------------------------------------------------------------------------------------------------------------------------------------
                    else if validoEsquerda && mJ>0 then
                                algoritmoNoAr posPretendida posInicial Minhoca{posicaoMinhoca= Just (x,y-1),
                                        jetpackMinhoca =mJ-1,bazucaMinhoca=mB,minaMinhoca=mM,dinamiteMinhoca=mD,
                                        escavadoraMinhoca=mE,vidaMinhoca=k} True False dir(ticksEsperados-1) estado (((x,y-1):h):t) pD
--------------------------------------------------------------------------------------------------------------------------------------------------------------------------
                         else  algoritmoNoAr posPretendida posInicial Minhoca{posicaoMinhoca= Just (x+1,y),
                                        jetpackMinhoca =mJ,bazucaMinhoca=mB,minaMinhoca=mM,dinamiteMinhoca=mD,
                                        escavadoraMinhoca=mE,vidaMinhoca=k} True False dir (ticksEsperados-1) estado (((x+1,y):h):t) pD
                else []
--------------------------------------------------------------------------------------------------------------------------------------------------------------------------
--------------------------------------------------------------------------------------------------------------------------------------------------------------------------
--------------------------------------------------------------------------------------------------------------------------------------------------------------------------
    | movDireita = 
        if x-x1>0 then
            if mJ>0 then
                if (validoCima && validoNordeste) || (validoCima && validoDireita) || (validoDireita && validoNordeste) then
                            algoritmoNoAr posPretendida posInicial Minhoca{posicaoMinhoca= Just pos3,
                                    jetpackMinhoca =mJ-1,bazucaMinhoca=mB,minaMinhoca=mM,dinamiteMinhoca=mD,
                                    escavadoraMinhoca=mE,vidaMinhoca=k} movEsquerda movDireita dir (ticksEsperados-1) estado ((pos3:h):t) pD
                                                                        ++
                            algoritmoNoAr posPretendida posInicial Minhoca{posicaoMinhoca= Just pos4,
                                    jetpackMinhoca =mJ-1,bazucaMinhoca=mB,minaMinhoca=mM,dinamiteMinhoca=mD,
                                    escavadoraMinhoca=mE,vidaMinhoca=k} movEsquerda movDireita dir (ticksEsperados-1) estado ((pos4:h):t) pD
---------------------------------------------------------------------------------------------------------------------------------------------------------------------------
                else algoritmoPosicao posPretendida posInicial Minhoca{posicaoMinhoca= Just posNovaDir,
                            jetpackMinhoca =mJ-1,bazucaMinhoca=mB,minaMinhoca=mM,dinamiteMinhoca=mD,
                            escavadoraMinhoca=mE,vidaMinhoca=k} movEsquerda movDireita dir (ticksEsperados-1) estado ((posNovaDir:h):t) pD
            else [] 
---------------------------------------------------------------------------------------------------------------------------------------------------------------------------
        else if y1-y>0 then
                    if validoBaixo || (validoDireita && mJ>0) then 
                        if validoBaixo && validoDireita && mJ>0 then
                                algoritmoNoAr posPretendida posInicial Minhoca{posicaoMinhoca= Just (x+1,y),
                                        jetpackMinhoca =mJ,bazucaMinhoca=mB,minaMinhoca=mM,dinamiteMinhoca=mD,
                                        escavadoraMinhoca=mE,vidaMinhoca=k} False movDireita dir (ticksEsperados-1) estado (((x+1,y):h):t) pD
                                                                        ++
                                algoritmoNoAr posPretendida posInicial Minhoca{posicaoMinhoca= Just (x,y+1),
                                        jetpackMinhoca =mJ-1,bazucaMinhoca=mB,minaMinhoca=mM,dinamiteMinhoca=mD,
                                        escavadoraMinhoca=mE,vidaMinhoca=k} False movDireita dir (ticksEsperados-1) estado (((x,y+1):h):t) pD
----------------------------------------------------------------------------------------------------------------------------------------------------------------------------
                        else if validoDireita && mJ>0 then
                                algoritmoNoAr posPretendida posInicial Minhoca{posicaoMinhoca= Just (x,y+1),
                                        jetpackMinhoca =mJ-1,bazucaMinhoca=mB,minaMinhoca=mM,dinamiteMinhoca=mD,
                                        escavadoraMinhoca=mE,vidaMinhoca=k} False movDireita dir (ticksEsperados-1) estado (((x,y+1):h):t) pD
----------------------------------------------------------------------------------------------------------------------------------------------------------------------------
                            else   algoritmoNoAr posPretendida posInicial Minhoca{posicaoMinhoca= Just (x+1,y),
                                        jetpackMinhoca =mJ,bazucaMinhoca=mB,minaMinhoca=mM,dinamiteMinhoca=mD,
                                        escavadoraMinhoca=mE,vidaMinhoca=k} False movDireita dir (ticksEsperados-1) estado (((x+1,y):h):t) pD
                    else []
----------------------------------------------------------------------------------------------------------------------------------------------------------------------------
                else if y1 == y then
                            if validoBaixo then 
                                    algoritmoNoAr posPretendida posInicial Minhoca{posicaoMinhoca= Just (x+1,y),
                                        jetpackMinhoca =mJ,bazucaMinhoca=mB,minaMinhoca=mM,dinamiteMinhoca=mD,
                                        escavadoraMinhoca=mE,vidaMinhoca=k} False movDireita dir (ticksEsperados-1) estado (((x+1,y):h):t) pD
                            else [] 
                    else if validoBaixo || (validoEsquerda && mJ>0) then 
                            if validoBaixo && validoEsquerda && mJ>0 then
                                algoritmoNoAr posPretendida posInicial Minhoca{posicaoMinhoca= Just (x+1,y),
                                        jetpackMinhoca =mJ,bazucaMinhoca=mB,minaMinhoca=mM,dinamiteMinhoca=mD,
                                        escavadoraMinhoca=mE,vidaMinhoca=k} True False dir (ticksEsperados-1) estado (((x+1,y):h):t) pD
                                                                        ++
                                algoritmoNoAr posPretendida posInicial Minhoca{posicaoMinhoca= Just (x,y-1),
                                        jetpackMinhoca =mJ-1,bazucaMinhoca=mB,minaMinhoca=mM,dinamiteMinhoca=mD,
                                        escavadoraMinhoca=mE,vidaMinhoca=k} True False dir (ticksEsperados-1) estado (((x,y-1):h):t) pD
-----------------------------------------------------------------------------------------------------------------------------------------------------------------------------
                            else if validoEsquerda && mJ>0 then
                                algoritmoNoAr posPretendida posInicial Minhoca{posicaoMinhoca= Just (x,y-1),
                                        jetpackMinhoca =mJ-1,bazucaMinhoca=mB,minaMinhoca=mM,dinamiteMinhoca=mD,
                                        escavadoraMinhoca=mE,vidaMinhoca=k} True False dir (ticksEsperados-1) estado (((x,y-1):h):t) pD
-----------------------------------------------------------------------------------------------------------------------------------------------------------------------------
                                else   algoritmoNoAr posPretendida posInicial Minhoca{posicaoMinhoca= Just (x+1,y),
                                        jetpackMinhoca =mJ,bazucaMinhoca=mB,minaMinhoca=mM,dinamiteMinhoca=mD,
                                        escavadoraMinhoca=mE,vidaMinhoca=k} True False dir (ticksEsperados-1) estado (((x+1,y):h):t) pD
                          else [] 
-----------------------------------------------------------------------------------------------------------------------------------------------------------------------------
    | otherwise = []
            where validoNoroeste = ePosicaoValida (x-1,y-1) dim 
                                    && ePosicaoEstadoLivre (x-1,y-1) estado
                  validoCima = ePosicaoValida (x-1,y) dim
                                    && ePosicaoEstadoLivre (x-1,y) estado
                  validoEsquerda = ePosicaoValida (x,y-1) dim 
                                    && ePosicaoEstadoLivre (x,y-1) estado
                  validoNordeste = ePosicaoValida (x-1,y+1) dim 
                                    && ePosicaoEstadoLivre (x-1,y+1) estado
                  validoBaixo = ePosicaoValida (x+1,y) dim
                                    && ePosicaoEstadoLivre (x+1,y) estado
                  validoDireita = ePosicaoValida (x,y+1) dim 
                                    && ePosicaoEstadoLivre (x,y+1) estado
                  dim = dimensaoMatriz mapa
                  (pos1,pos2) = calculaPosicaoParEsq validoEsquerda validoCima validoNoroeste posAtual
                  (pos3,pos4) = calculaPosicaoParDir validoDireita validoCima validoNordeste posAtual
                  posNovaEsq = calculaPosicaoE validoEsquerda validoCima validoNoroeste posInicial posAtual
                  posNovaDir = calculaPosicaoD validoDireita validoCima validoNordeste posInicial posAtual
----------------------------------------------------------------------------------------------------------------------------------------------------------------------------
---------------------------------------------------------------Funcoes Auxiliares da Funcao AlgoritmoNoAr-------------------------------------------------------------------
----------------------------------------------------------------------------------------------------------------------------------------------------------------------------
{-|otimizadora| 
    -> Função que otimiza o percurso da minhoca de modo a nao percorrer a mesma posicao três vezes ou mais
-}
otimizadora :: Posicao -> [[Posicao]] -> Int -> Bool
otimizadora _ [] n = n>=2 
otimizadora p (h:t) n | n>=2 = True
                      | otherwise = otimizadora p t (fAux p h n)
        where fAux :: Posicao -> [Posicao] -> Int -> Int
              fAux _ [] i = i
              fAux pos (u:k) i | pos==u = fAux pos k (i+1)
                               | otherwise = fAux pos k i
-- |'calculaPosicaoE' / 'calculaPosicaoD' / 'calculaPosicaoParDir' / 'calculaPosicaoParEsq' 
--
 --    -> Funções que calculam em que posição é que a minhoca se mexe (de modo a simplificar o código)

calculaPosicaoE :: Bool -> Bool -> Bool -> Posicao -> Posicao -> Posicao
calculaPosicaoE vE vC vNO posI (x,y)
    | vE = (x,y-1)
    | vC = (x-1,y)
    | vNO = (x-1,y-1)
    | otherwise = posI
calculaPosicaoD :: Bool -> Bool -> Bool -> Posicao -> Posicao -> Posicao
calculaPosicaoD vD vC vNE posI (x,y)
    | vD  = (x,y+1)
    | vC  = (x-1,y)
    | vNE = (x-1,y+1)
    | otherwise = posI
calculaPosicaoParDir :: Bool -> Bool -> Bool -> Posicao -> (Posicao,Posicao)
calculaPosicaoParDir vD vC vNE (x,y) | vD && vC = ((x,y+1),(x-1,y))
                                     | vD && vNE = ((x,y+1),(x-1,y+1))
                                     | otherwise = ((x-1,y),(x-1,y+1))
calculaPosicaoParEsq :: Bool -> Bool -> Bool -> Posicao -> (Posicao,Posicao)
calculaPosicaoParEsq vE vC vNO (x,y) | vE && vC = ((x,y-1),(x-1,y))
                                     | vE && vNO= ((x,y-1),(x-1,y-1))
                                     | otherwise = ((x-1,y),(x-1,y-1))