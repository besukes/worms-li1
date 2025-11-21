module Tarefa0_2025 where
import Labs2025

-- | Retorna a quantidade de munições disponíveis de uma minhoca para uma dada arma.
encontraQuantidadeArmaMinhoca :: TipoArma -> Minhoca -> Int
encontraQuantidadeArmaMinhoca Jetpack Minhoca{jetpackMinhoca = a} = a
encontraQuantidadeArmaMinhoca Escavadora Minhoca{escavadoraMinhoca = a} = a
encontraQuantidadeArmaMinhoca Bazuca Minhoca{bazucaMinhoca = a} = a
encontraQuantidadeArmaMinhoca Mina Minhoca{minaMinhoca = a} = a
encontraQuantidadeArmaMinhoca Dinamite Minhoca{dinamiteMinhoca = a} = a
-------------------------------------------------------------------------------------------------
{- | atualizaQuantidadeArmaMinhoca | Função responsável por atualizar a quantidade de munição de um 'TipoArma' de uma 'Minhoca' -}
atualizaQuantidadeArmaMinhoca :: TipoArma -> Minhoca -> Int -> Minhoca
atualizaQuantidadeArmaMinhoca   Jetpack minhoca novaM       = minhoca {jetpackMinhoca = novaM}
atualizaQuantidadeArmaMinhoca   Escavadora minhoca novaM    = minhoca {escavadoraMinhoca = novaM}
atualizaQuantidadeArmaMinhoca   Bazuca minhoca novaM        = minhoca{bazucaMinhoca = novaM}
atualizaQuantidadeArmaMinhoca   Mina minhoca novaM          = minhoca {minaMinhoca = novaM}
atualizaQuantidadeArmaMinhoca   Dinamite minhoca novaM      = minhoca {dinamiteMinhoca = novaM}

-- | Verifica se um tipo de terreno é destrutível, i.e., pode ser destruído por explosões.
------------------------------------------------------------------------------------------------------------
-- __NB:__ Apenas @Terra@ é destrutível.
eTerrenoDestrutivel :: Terreno -> Bool
eTerrenoDestrutivel terreno | terreno == Terra = True
                            | otherwise = False


-- | Verifica se um tipo de terreno é opaco, i.e., não permite que objetos ou minhocas se encontrem por cima dele.
-----------------------------------------------------------------------------------------------------------------
-- __NB:__ Apenas @Terra@ ou @Pedra@ são opacos.
eTerrenoOpaco :: Terreno -> Bool
eTerrenoOpaco terreno   | terreno == Pedra || terreno == Terra = True
                        | otherwise = False

-- | Verifica se uma posição do mapa está livre, i.e., pode ser ocupada por um objeto ou minhoca.
-----------------------------------------------------------------------------------------------------------
-- __NB:__ Uma posição está livre se não contiver um terreno opaco.
ePosicaoMapaLivre :: Posicao -> Mapa -> Bool
ePosicaoMapaLivre _ [] = False
ePosicaoMapaLivre (x,y) mapa@(h:t) | ePosicaoValida(x,y) dim = not(eTerrenoOpaco (encontraPosicaoMatriz1 (x,y) (h:t)))
                                   | otherwise = False
                  where dim = dimensaoMatriz mapa

----------------------------------------------------------------------------------------------------------------
-- | Verifica se uma posição do estado está livre, i.e., pode ser ocupada por um objeto ou minhoca.
--
-- __NB:__ Uma posição está livre se o mapa estiver livre e se não estiver já uma minhoca ou um barril nessa posição.
ePosicaoEstadoLivre :: Posicao -> Estado -> Bool
ePosicaoEstadoLivre (x,y) Estado {mapaEstado =m,objetosEstado =b , minhocasEstado = l}
     = ePosicaoMapaLivre(x,y)m && testaBarril(x,y)b && testaMinhoca(x,y)l 
{- | TestaBarril| Função responsável por verificar se existe um barril, dentro de uma lista de 'Objeto', numa 'Posicao' previamente fornecida  -}
testaBarril :: Posicao -> [Objeto] -> Bool
testaBarril (_,_) [] = True -- se nao houver nenhum barril retorna True
testaBarril(x1,y1) ((Barril {posicaoBarril=(x2,y2)}):t) | x1==x2 && y1==y2 = False --se tiver um barril entao retornamos falso
                                                        | otherwise = testaBarril(x1,y1) t
testaBarril(x1,y1) (_:t) = testaBarril(x1,y1) t
{- | testaMinhoca | Função responsável por verificar se existe uma minhoca , dentro de uma lista de 'Minhoca' , numa 'Posicao' previamente fornecida -}
testaMinhoca :: Posicao -> [Minhoca] -> Bool
testaMinhoca (_,_) [] = True -- mesmo conceito de cima
testaMinhoca (x1,y1) ((Minhoca {posicaoMinhoca=Just (x2,y2)}):t) | x1==x2 && y1==y2 = False
                                                                 | otherwise = testaMinhoca(x1,y1) t
testaMinhoca (x1,y1) (_:t) = testaMinhoca(x1,y1) t

-- | Verifica se numa lista de objetos já existe um disparo feito para uma dada arma por uma dada minhoca.
minhocaTemDisparo :: TipoArma -> Int -> [Objeto] -> Bool
minhocaTemDisparo _ _ [] = True
minhocaTemDisparo arma indice ((Disparo{tipoDisparo=tipo , donoDisparo = dono}):t) =  not(dono == indice && tipo == arma) && minhocaTemDisparo arma indice t
minhocaTemDisparo arma indice (_:t) = minhocaTemDisparo arma indice t


-------------------------------------------------------------------------------------------------------------
-- | Destrói uma dada posição no mapa (tipicamente como consequência de uma explosão).
--
-- __NB__: Só terrenos @Terra@ pode ser destruídos.
destroiPosicao :: Posicao -> Mapa -> Mapa
destroiPosicao _ []  = []
destroiPosicao (x,y) (h:t)  | length t >= x && length h > y = fAux(x,y)(h:t)              
                            | otherwise = h:t
                where fAux :: Posicao -> Mapa -> Mapa
                      fAux _ [] = []
                      fAux(0,0) (h1:t1) | eTerrenoDestrutivel (head h1) = (Ar:tail h1):t1
                                        | otherwise = h1:t1
                      fAux (i,j)(h1:t1) | i==0 = (head h1:toList(fAux (i,j-1) [tail h1])):t1
                                        | otherwise = h1:fAux (i-1,j) t1
                      toList :: Mapa -> [Terreno]
                      toList [] = []
                      toList (m:n) = m ++ toList n
-- Adiciona um novo objeto a um estado.


{- |adicionaObjeto| Função responsável por adicionar um 'Objeto' á lista de objetos de um estado , e retornar esse novo estado


   __NB__:

 A posição onde é inserido não é relevante.-}
adicionaObjeto :: Objeto -> Estado -> Estado
adicionaObjeto a Estado{objetosEstado = l ,minhocasEstado = k , mapaEstado = k1} 
      = Estado{objetosEstado = a:l ,minhocasEstado = k , mapaEstado = k1}
{- | estaNoAr| Função responsável por verificar se existe um terreno 'Ar' abaixo de uma posição que é fornecida -}
estaNoAr :: Mapa -> Posicao -> Bool -- retorna se esta no ar ou nao
estaNoAr [] _ = False
estaNoAr mapa (p,p2) = ePosicaoValida (p,p2) dimensao && ePosicaoValida (p+1,p2) dimensao 
            && (procura == Ar || procura == Agua)
      where procura = encontraPosicaoMatriz1 (p+1,p2) mapa
            dimensao = dimensaoMatriz mapa
{- | roda45 | Função responsável por efetuar uma mudança de direção de 45 graus , usado para a gravidade de uma dinamite na Tarefa 3-}
roda45 :: (Posicao,Direcao) -> (Posicao,Direcao)
roda45 ((i,j) , dir)| dir == Norte = ( (i+1,j)  ,Norte )
                    | dir== Sul = ((i+1,j) , Norte )
                    | dir == Nordeste = ((i-1,j+1) , Este )
                    | dir == Noroeste = ((i-1,j-1) , Oeste )
                    | dir == Este  = ((i+1,j+1) , Sudeste )
                    | dir == Oeste  = ((i+1,j-1) , Sudoeste )
                    | dir == Sudeste = ((i+1,j+1) , Sul) 
                    | otherwise =  ((i+1,j-1) , Sul )
{- | RemoveDaLista | Função responsável por remover o um dado indice de uma lista de a -}
removeDaLista :: [a] -> Int -> [a]
removeDaLista (_:t) 0 = t
removeDaLista (h:t) n = h:removeDaLista t (n-1)
removeDaLista [] _ = []

