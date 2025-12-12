module Codigo where

import Tarefa3
import Tarefa2
import Tarefa1
import Tarefa0_geral
import Tarefa0_2025

-----------------------------------------------------------------------------------------------------------------------------------------------------------------------
--------------------Funcoes que para um estado e lista de posicoesLivres com o respectivo numero de minhoca,retorna todos os danos possiveis da minhoca----------------
-----------------------------------------------------------------------------------------------------------------------------------------------------------------------
todosOsDisparos :: Objeto -> [Objeto]
todosOsDisparos dis = [calculaTodasDirecao dis Sul, calculaTodasDirecao dis Norte, calculaTodasDirecao dis Este , 
                      calculaTodasDirecao dis Oeste , calculaTodasDirecao dis Nordeste , calculaTodasDirecao dis Noroeste , 
                      calculaTodasDirecao dis Sudeste , calculaTodasDirecao dis Sudoeste ]
                where calculaTodasDirecao :: Objeto -> Direcao -> Objeto 
                      calculaTodasDirecao Disparo{posicaoDisparo = (x,y),direcaoDisparo = _,tipoDisparo = arma,
                        tempoDisparo = tempo,donoDisparo = n} dire = Disparo{posicaoDisparo = (x,y),direcaoDisparo = dire,tipoDisparo = arma,
                                                                            tempoDisparo = tempo,donoDisparo = n}

devolveTodosOsDanos :: [Objeto] -> Estado -> ([Danos],Int)
devolveTodosOsDanos l estado@Estado{mapaEstado=mapa}= ordenaDanos(map (\h -> funcaoDevolveDanosFinais (Left h) estado) l) terrenosTerra
    where terrenosTerra = procuraTerrenos mapa Terra
ordenaDanos :: [Danos] -> [Posicao] -> ([Danos],Int)
ordenaDanos [] _  = ([],0)
ordenaDanos lD lP = (newSort listaNova , maxDanos)
        where maxDanos = calculaMaxDanos listaNova 0 
              listaNova = zip lD (map (\h -> danosParaInt h lP) lD)
danosParaInt :: Danos -> [Posicao] -> Int
danosParaInt [] _ = 0
danosParaInt ((pos,_):t) lista 
    | elem pos lista = 1 + danosParaInt t lista
    | otherwise = danosParaInt t lista
calculaMaxDanos :: [(Danos,Int)] -> Int -> Int
calculaMaxDanos [] n = n
calculaMaxDanos ((_,nDanos):t) n = calculaMaxDanos t (max nDanos n)
newSort :: [(Danos,Int)] -> [Danos]
newSort [] = []
newSort ((d,n):t) = newSort[x | x@(_,i)<- t , i>=n] ++ [d] ++ newSort[x | x@(_,i) <- t , i<n]

funcaoDevolveDanosFinais :: Either Objeto Danos -> Estado -> Danos
funcaoDevolveDanosFinais (Left ob) estado = funcaoDevolveDanosFinais (avancaObjeto estado 0 ob) estado
funcaoDevolveDanosFinais(Right d) _ = d

calculaDanosPossiveisObjeto :: [Posicao] -> NumMinhoca -> Estado -> TipoArma -> (([([Danos],Posicao)],Int), NumMinhoca)
calculaDanosPossiveisObjeto [] n _ _= (([],0),n)
calculaDanosPossiveisObjeto l n e ob = case ob of
                                    Bazuca -> (ordenar(map (\pos -> (devolveTodosOsDanos (todosOsDisparos Disparo{posicaoDisparo = pos ,direcaoDisparo = Norte
                                            ,tipoDisparo = Bazuca,tempoDisparo = Nothing,donoDisparo = n}) e,pos)) l) , n)
                                    Dinamite -> (ordenar(map (\pos -> (devolveTodosOsDanos (todosOsDisparos Disparo{posicaoDisparo = pos ,direcaoDisparo = Norte
                                            ,tipoDisparo = Dinamite,tempoDisparo = Just 4,donoDisparo = n}) e,pos)) l) , n)
                                    _ -> (([],0),n)
                                
ordenar :: [(([Danos],Int),Posicao)] -> ([([Danos],Posicao)],Int)
ordenar [] = ([],0)
ordenar lista = (novoSort lista,maxDmg lista 0)
maxDmg :: [(([Danos],Int),Posicao)] -> Int -> Int
maxDmg [] i = i
maxDmg (((_,n),_):t) i = maxDmg t (max n i)
novoSort :: [(([Danos],Int),Posicao)]-> [([Danos],Posicao)]
novoSort [] = []
novoSort (((lD,n),pos):t) = novoSort[x | x@((_,i),_) <- t , i>=n] ++ [(lD,pos)] ++ novoSort[x | x@((_,i),_) <- t , i<n]


todosObjetos :: Estado -> NumMinhoca -> [Posicao] -> [(([([Danos],Posicao)],Int),NumMinhoca)]
todosObjetos estado@(Estado{minhocasEstado=(h:t),mapaEstado=m,objetosEstado=ob}) n posLivres
    | temDisparoDinamite && temDisparoBazuca
        = calculaDanosPossiveisObjeto posicoesLivresFinal n estado Bazuca 
        : calculaDanosPossiveisObjeto posicoesLivresFinal n estado Dinamite 
        : todosObjetos novoEstado (n+1) posLivres
    | temDisparoDinamite = 
        calculaDanosPossiveisObjeto posicoesLivresFinal n estado Dinamite 
        : todosObjetos novoEstado (n+1) posLivres
    | temDisparoBazuca = 
        calculaDanosPossiveisObjeto posicoesLivresFinal n estado Bazuca 
        : todosObjetos novoEstado (n+1) posLivres
    | otherwise = todosObjetos novoEstado (n+1) posLivres
            where novoEstado = Estado{mapaEstado=m ,objetosEstado=ob,minhocasEstado=t}
                  temDisparoDinamite = temMunicao h Dinamite
                  temDisparoBazuca = temMunicao h Bazuca 
                  (_,u) = dimensaoMatriz m
                  maxDist = 4.8*log(fromIntegral(div u 2))
                  posicoesLivresFinal = posLivresMinhoca h posLivres maxDist
todosObjetos _ _ _= []
posLivresMinhoca :: Minhoca -> [Posicao] -> Float -> [Posicao]
posLivresMinhoca Minhoca{posicaoMinhoca=Just (x,y),vidaMinhoca= Viva _} lista ticks
    = filter (\(p1,p2) -> not(fromIntegral(abs(x-p1))>=ticks || fromIntegral(abs(y-p2))>=ticks)) lista
posLivresMinhoca _ _ _ = []

-------------------------------------------------------------------------------------------------------------------------------------------------------------------
-------------------------------------------Funcoes que dado todos os danos possiveis calcula os que causam mais estragos e ordena a lista--------------------------
-------------------------------------------------------------------------------------------------------------------------------------------------------------------
calculaEstragos :: Estado -> [([([Danos],Posicao)],NumMinhoca)]
calculaEstragos estado@Estado{mapaEstado =mapa} 
        = ordenaListaFinal (alteraLista( todosObjetos estado 0 (procuraTerrenos mapa Ar)))
alteraLista :: [(([([Danos],Posicao)],Int),NumMinhoca)] -> [([([Danos],Posicao)],NumMinhoca,Int)]
alteraLista [] = []
alteraLista (((l,i),n):t) = (l,n,i):alteraLista t
ordenaListaFinal :: [([([Danos],Posicao)],NumMinhoca,Int)] -> [([([Danos],Posicao)],NumMinhoca)]
ordenaListaFinal [] = []
ordenaListaFinal ((lDanosP,n,k):xs) = ordenaListaFinal [x1 | x1@(_,_,i)<-xs , i>=k] ++ [(lDanosP,n)] ++ ordenaListaFinal [x1 | x1@(_,_,i)<-xs,i<k]
-------------------------------------------------------------------------------------------------------------------------------------------------------------------
-------------------------------------------------Funcoes que dado um estado retorna as posicoes em que uma minhoca consegue chegar---------------------------------
-------------------------------------------------------------------------------------------------------------------------------------------------------------------
fPosicoesLivres :: Estado -> [Posicao]
fPosicoesLivres Estado{mapaEstado = []} = []
fPosicoesLivres estado@Estado{mapaEstado = mapa} = filter (\h -> ePosicaoEstadoLivre h estado) (procuraTerrenos mapa Ar)

posicoesPossiveisFinal :: Estado -> Int -> [Posicao] -> [([Posicao],NumMinhoca)] 
posicoesPossiveisFinal estado@(Estado{mapaEstado = mapa,minhocasEstado = (h:t),objetosEstado = ob}) n posLivres
    = filtraPosicoes minhoca estado ticks posLivres : posicoesPossiveisFinal novoEstado (n+1) posLivres
            where minhoca = head(minhocaPar (h:t) n) 
                  ticks = 4.8*log(fromIntegral(div u2 2))
                  (_,u2) = dimensaoMatriz mapa
                  novoEstado = Estado{mapaEstado = mapa ,minhocasEstado = t,objetosEstado = ob}
posicoesPossiveisFinal _ _ _= []
filtraPosicoes :: (Minhoca,NumMinhoca) -> Estado -> Float -> [Posicao] -> ([Posicao],NumMinhoca)
filtraPosicoes (Minhoca{posicaoMinhoca= Nothing},i) _ _ _ = ([],i)
filtraPosicoes (Minhoca{vidaMinhoca= Morta},i) _ _ _ = ([],i)
filtraPosicoes (minhoca@Minhoca{posicaoMinhoca = Just pos},i) estado maxDist l
    = (funcaoLista pos l minhoca maxDist estado,i)
        where funcaoLista :: Posicao -> [Posicao] -> Minhoca -> Float -> Estado -> [Posicao]
              funcaoLista _ [] _ _ _ = []
              funcaoLista (x,y) ((p1,p2):t) minhocaA maxD estado1
                | fromIntegral(abs(x-p1)) >= maxD || fromIntegral(abs(y-p2)) >= maxD
                    = funcaoLista (x,y) t minhocaA maxD estado1
                | null lista
                    = pertence ++ funcaoLista (x,y) naoPertence minhocaA maxD estado1
                | otherwise = (p1,p2):pertence ++ funcaoLista (x,y) naoPertence minhocaA maxD estado1
                        where (pertence,naoPertence) = posicaoPertence t lista
                              lista = algoritmoPosicao (p1,p2) (x,y) minhoca True True maxD estado [[(x,y)]]
{- otimiza as posicoes que tem que ser procuradas-}
posicaoPertence :: [Posicao] -> [[Posicao]] -> ([Posicao],[Posicao])
posicaoPertence [] _ = ([],[])
posicaoPertence (h:t) lAlgoritmo | pertenceAux h lAlgoritmo = (h:m,ms)
                                 | otherwise = (m,h:ms)
    where pertenceAux :: Posicao -> [[Posicao]] -> Bool
          pertenceAux _ [] = False
          pertenceAux p (h1:t1) = elem p h1 || pertenceAux p t1
          (m,ms) = posicaoPertence t lAlgoritmo   

{- Funcao que filtra o Caminho mais proximo para a minhoca Sair do Mapa -}
filtraResultado :: [[[Posicao]]] -> [Posicao] -- [Posicao] = a <=> [[a]] -> a
filtraResultado [] = []
filtraResultado ([]:u) = filtraResultado u
filtraResultado ((h:y):u) = fAux (y:u) (length h) h
            where fAux :: [[[Posicao]]] -> Int -> [Posicao] -> [Posicao]
                  fAux [] _ l = l
                  fAux ([]:t) n l = fAux t n l
                  fAux ((h1:t):t1) n l | novoIndice <= n = fAux (t:t1) novoIndice h1
                                       | otherwise = fAux (t:t1) n l
                            where novoIndice = length h1


calculaEstragos :: Estado -> DirecaoDestruicao -> [([([Danos],Posicao)],NumMinhoca)]
calculaEstragos estado@Estado{mapaEstado =mapa} dD
        = filtraFinal2 $ map filtraFinal1 $ ordenaListaFinal $ alteraLista $ todosObjetos dD estado 0 $ procuraTerrenos mapa Ar
filtraFinal1 :: ([([Danos],Posicao)],NumMinhoca) -> ([([Danos],Posicao)],NumMinhoca)
filtraFinal1 ([],n) = ([],n)
filtraFinal1 (([],_):t1,n) = filtraFinal1 (t1,n)
filtraFinal1 ((l,p):t1,n) = ((l,p):m,ms)
        where (m,ms) = filtraFinal1 (t1,n)
filtraFinal2 :: [([([Danos],Posicao)],NumMinhoca)] -> [([([Danos],Posicao)],NumMinhoca)]
filtraFinal2 [] = []
filtraFinal2 (([],_):t) = filtraFinal2 t 
filtraFinal2 ((l,n):t) = (l,n):filtraFinal2 t

minhocasSaemDoMapa :: Estado -> [(NumMinhoca,[Posicao],Bool)]
minhocasSaemDoMapa estado@Estado{minhocasEstado=l} = map (\(minhoca,numM) -> saiDoMapaOuAgua minhoca numM estado ForaDoMapa) lista
        where lista = minhocaPar l 1
minhocaPar :: [Minhoca] -> Int -> [(Minhoca,NumMinhoca)]
minhocaPar [] _= []
minhocaPar (h:t) n = (h,n-1):minhocaPar t (n+1) -- tem sempre que ser chamada com n=1

instance Eq Danos where
    (==) :: Danos -> Danos -> Bool
    d1 == d2 = funcaoCompara d1 d2
funcaoCompara :: Danos -> Danos -> Bool
funcaoCompara (h:t) l = elem h l && funcaoCompara t l
funcaoCompara _ _ = True

calculaMelhorJogada :: [(NumMinhoca,Jogada,Int)] -> (NumMinhoca,Jogada)
calculaMelhorJogada [] = (-1,Move Norte)
calculaMelhorJogada [(n,j,_)] = (n,j)
calculaMelhorJogada ((n,j,i):(n1,j1,i1):t) | i<i1 = calculaMelhorJogada ((n,j,i):t)
                                           | otherwise = calculaMelhorJogada ((n1,j1,i1):t)

procuraDanos :: (Minhoca,NumMinhoca) -> [Danos] -> Ticks -> Estado-> DirecaoDestruicao->(NumMinhoca,Jogada)
procuraDanos (Minhoca{posicaoMinhoca=Nothing},_) _ _ _ _= (0,Dispara Bazuca Norte)
procuraDanos (Minhoca{vidaMinhoca=Morta},_) _ _ _ _= (0,Dispara Bazuca Norte)
procuraDanos (Minhoca{posicaoMinhoca=Just k},i) (h:_) ticks e Cima
        | danos1==h && tempo1<ticks = (i,Dispara Bazuca Norte)
        | danos2==h && tempo2<ticks = (i,Dispara Bazuca Nordeste)
        | danos3==h && tempo3<ticks = (i,Dispara Bazuca Noroeste)
        | otherwise = (0,Dispara Bazuca Norte)
            where disparoNorte = Disparo{posicaoDisparo=k,direcaoDisparo=Norte,tipoDisparo=Bazuca,donoDisparo=i,tempoDisparo=Nothing}
                  disparoNordeste = Disparo{posicaoDisparo=k,direcaoDisparo=Nordeste,tipoDisparo=Bazuca,donoDisparo=i,tempoDisparo=Nothing}
                  disparoNoroeste = Disparo{posicaoDisparo=k,direcaoDisparo=Noroeste,tipoDisparo=Bazuca,donoDisparo=i,tempoDisparo=Nothing}
                  (danos1,tempo1) = funcaoDevolveDanosFinais2 (Left disparoNorte) e 0
                  (danos2,tempo2) = funcaoDevolveDanosFinais2 (Left disparoNordeste) e 0
                  (danos3,tempo3) = funcaoDevolveDanosFinais2 (Left disparoNoroeste) e 0
procuraDanos (Minhoca{posicaoMinhoca=Just k},i) (h:_) ticks e dD
        | danos1==h && tempo1<ticks = (i,Dispara Bazuca dir1)
        | danos2==h && tempo2<ticks = (i,Dispara Bazuca dir2)
        | danos3==h && tempo3<ticks = (i,Dispara Dinamite Nordeste)
        | danos4==h && tempo4<ticks = (i,Dispara Dinamite Noroeste)
        | otherwise = (0,Dispara Bazuca Este)
            where disparo1= Disparo{posicaoDisparo=k,direcaoDisparo=dir1,tipoDisparo=Bazuca,donoDisparo=i,tempoDisparo=Nothing}
                  disparo2 = Disparo{posicaoDisparo=k,direcaoDisparo=dir2,tipoDisparo=Bazuca,donoDisparo=i,tempoDisparo=Nothing}
                  disparo3 = Disparo{posicaoDisparo=k,direcaoDisparo=Nordeste,tipoDisparo=Dinamite,donoDisparo=i,tempoDisparo=Just 4}
                  disparo4 = Disparo{posicaoDisparo=k,direcaoDisparo=Noroeste,tipoDisparo=Dinamite,donoDisparo=i,tempoDisparo=Just 4}
                  (danos1,tempo1) = funcaoDevolveDanosFinais2 (Left disparo1) e 0
                  (danos2,tempo2) = funcaoDevolveDanosFinais2 (Left disparo2) e 0
                  (danos3,tempo3) = funcaoDevolveDanosFinais2 (Left disparo3) e 0
                  (danos4,tempo4) = funcaoDevolveDanosFinais2 (Left disparo4) e 0
                  dir1 = case dD of
                            Lados -> Este
                            _ -> Sudeste
                  dir2 = case dD of
                            Lados -> Oeste
                            _ -> Sudoeste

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


calculaDestruicaoSemCair :: [([([(Danos,Jogada)],Posicao)],NumMinhoca)] -> (Bool,[([([(Danos,Jogada)],Posicao)],NumMinhoca)])
calculaDestruicaoSemCair l1 = (not(null l2),l2)
            where l2 = map naoCaiMinhoca l1
naoCaiMinhoca :: ([([(Danos,Jogada)],Posicao)],NumMinhoca) -> ([([(Danos,Jogada)],Posicao)],NumMinhoca)
naoCaiMinhoca (([],_):t,n) = naoCaiMinhoca (t,n)
naoCaiMinhoca (lista,n)= filtraLista (lista2,n)
        where lista2 = map naoCaiMinhoca2 lista
naoCaiMinhoca2 :: ([(Danos,Jogada)],Posicao) -> ([(Danos,Jogada)],Posicao)
naoCaiMinhoca2 ([],p) = ([],p)
naoCaiMinhoca2 (h:t,p) | elem (movePosicao Sul p) (converteDanos h) = naoCaiMinhoca2 (t,p)
                       | otherwise = (h:m,ms)
        where (m,ms) = naoCaiMinhoca2 (t,p)
converteDanos :: (Danos,Jogada) -> [Posicao]
converteDanos ([],_) = []
converteDanos ((p,_):t,j) = p:converteDanos (t,j)
filtraLista :: ([([(Danos,Jogada)],Posicao)],NumMinhoca) -> ([([(Danos,Jogada)],Posicao)],NumMinhoca)
filtraLista ([],n) = ([],n)
filtraLista (([],_):t,n) = filtraLista (t,n)
filtraLista ((lista,pos):t,n) = ((lista,pos):m ,ms)
    where (m,ms) = filtraLista (t,n)
(consegueDestruirSemCair,novaLista) = calculaDestruicaoSemCair listaDanosLados

funcaoDevolveDanosFinais2 :: Either Objeto Danos -> Estado -> Int-> (Danos,Int)
funcaoDevolveDanosFinais2 (Left ob) estado n = funcaoDevolveDanosFinais2 (avancaObjeto estado 0 ob) estado (n+1)
funcaoDevolveDanosFinais2 (Right d) _ n = (d,n)

calculaLista :: Posicao -> Posicao -> [[Posicao]] -> [[Posicao]]
calculaLista pA pI (h:t)
    | pA==pI = [[pI]]
    | otherwise = (pA:h):t
-- condicao algoritmoPosicao posEncontrada
case pD of ForaDoMapa -> if not(ePosicaoEstadoLivre (x+1,y) estado) || mJ>0 then
                                        l
                                      else []
                        _ -> if ePosicaoEstadoLivre (i1+1,i2) estado -- || not(testaMinhoca posInicial lMe)
                                    then l
                                else case dir of
                                        Esquerda _ -> l ++ algoritmoPosicao posPretendida posInicial Minhoca{posicaoMinhoca = Just posInicial ,jetpackMinhoca = mJ
                                                            ,bazucaMinhoca=mB,minaMinhoca = mM,dinamiteMinhoca=mD
                                                            ,escavadoraMinhoca=mE,vidaMinhoca = k} False True dir (fromIntegral(length l)) 
                                                            estado [[posInicial]] pD
                                        _ -> l ++ algoritmoPosicao posPretendida posInicial Minhoca{posicaoMinhoca = Just posInicial ,jetpackMinhoca = mJ
                                                            ,bazucaMinhoca=mB,minaMinhoca = mM,dinamiteMinhoca=mD
                                                            ,escavadoraMinhoca=mE,vidaMinhoca = k} True False dir (fromIntegral(length l)) 
                                                            estado [[posInicial]] pD
{-destruirTerrenos2 :: [([([Danos],Posicao)],NumMinhoca)] -> Ticks -> Estado -> (NumMinhoca,Jogada)
destruirTerrenos2 [] _ estado@(Estado{mapaEstado=mapa}) = ondeAvanca estado 0 $ procuraTerrenos mapa Terra
destruirTerrenos2 (([],_):t) ticks e = destruirTerrenos t ticks e
destruirTerrenos2 (((lDanos,pos):t,n):t1) ticks estado@Estado{minhocasEstado=lMe,mapaEstado=_}
    | pos == posAtual = comparaListaDeDanos lDanos n listaObtidaBazuca listaObtidaDinamite lDirecao ticks ((t,n):t1) estado
    | not (null listaDeMovimentacao) && (length listaDeMovimentacao <ticks) 
        = (n,jogada)
    | otherwise = destruirTerrenos ((t,n):t1) ticks estado
            where posAtual = calculaPosicaoMinhoca(encontraIndiceLista1 n lMe)
                  (_,listaDeMovimentacao) = chegaNaPosicao n pos estado
                  listaObtidaBazuca = map(\c -> funcaoDevolveDanosFinais2 (Left c) estado 0) lObjetosTotalBazuca
                  lObjetosTotalBazuca = todosOsDisparos obBazuca
                  obBazuca = Disparo{posicaoDisparo=pos,tipoDisparo=Bazuca,tempoDisparo=Nothing,
                                    direcaoDisparo=Norte,donoDisparo=n}
                  listaObtidaDinamite = map(\c -> funcaoDevolveDanosFinais2 (Left c) estado 0) lObjetosTotalDinamite
                  lObjetosTotalDinamite = todosOsDisparos obDinamite
                  obDinamite = Disparo{posicaoDisparo=pos,tipoDisparo=Bazuca,tempoDisparo=Just 4,
                                    direcaoDisparo=Norte,donoDisparo=n}
                  lDirecao = [Sul,Norte,Este,Oeste,Nordeste,Noroeste,Sudeste,Sudoeste]
                  (_,jogada,_) = calculaJogada (n,listaDeMovimentacao,True) estado -}