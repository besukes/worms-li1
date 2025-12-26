module Tarefa0_geral where

-- * Tipos de dados

-- | Uma matriz é um conjunto de elementos a duas dimensões.
--
-- Em notação matemática, é geralmente representada por:
--
-- <<https://haslab.github.io/Teaching/LI1/2526/img/matriz.png>>
type Matriz a = [[a]]

-- | Uma posição numa matriz é dada como um par (/linha/,/colunha/).
-- As coordenadas são dois números naturais e começam com (0,0) no canto superior esquerdo, com as linhas incrementando para baixo e as colunas incrementando para a direita.
--
-- <<https://haslab.github.io/Teaching/LI1/2526/img/posicaomatriz.png>>
type Posicao = (Int,Int)

-- | A dimensão de uma matrix dada como um par (/número de linhas/,/número de colunhas/).
type Dimensao = (Int,Int)

-- | Uma direção é dada pela rosa dos ventos. Ou seja, os 4 pontos cardeais e os 4 pontos colaterais.
--
-- <<https://haslab.github.io/Teaching/LI1/2526/img/rosadosventos.jpg>>
data Direcao = Norte | Nordeste | Este | Sudeste | Sul | Sudoeste | Oeste | Noroeste
    deriving (Eq,Ord,Show,Read,Enum)

-- * Funções não-recursivas.

-- | Verifica se o indice pertence à lista.

eIndiceValido :: Int -> [a] -> Bool
eIndiceValido num lista | num>0 = length lista>num
                        | otherwise = False
-- | Calcula a dimensão de uma matriz.
--
-- __NB:__ Note que não existem matrizes de dimensão /m * 0/ ou /0 * n/, e que qualquer matriz vazia deve ter dimensão /0 * 0/.
dimensaoMatriz :: Matriz a-> Dimensao
dimensaoMatriz [] = (0,0)
dimensaoMatriz m = (length m -1, length (head m) -1)

-- | Verifica se a posição pertence à matriz.
ePosicaoMatrizValida :: Posicao -> Matriz a -> Bool
ePosicaoMatrizValida (x,y) m | x>=0 && y>=0 = length m > x && length (head m)>y
                             | otherwise = False

-- | Move uma posição uma unidade no sentido de uma direção.
movePosicao :: Direcao -> Posicao -> Posicao
movePosicao direction (i,j) | direction == Norte = (i-1,j)
                            | direction == Sul = (i+1,j)
                            | direction == Nordeste = (i-1,j+1)
                            | direction == Noroeste = (i-1,j-1)
                            | direction == Este  = (i,j+1)
                            | direction == Oeste  = (i,j-1)
                            | direction == Sudeste = (i+1,j+1)
                            | otherwise =  (i+1,j-1)

{- | ePosicaoValida | Função responsável verificar se uma posição está dentro de uma matriz -}
ePosicaoValida :: Posicao -> Dimensao -> Bool
ePosicaoValida(x,y)(i,j) = x>=0 && y>=0 && i>=x && j>=y

-- | Versão da função 'movePosicao' que garante que o movimento não se desloca para fora de uma janela.
--
-- __NB:__ Considere uma janela retangular com origem no canto superior esquerdo definida como uma matriz. A função recebe a dimensao da janela.
movePosicaoJanela :: Dimensao -> Direcao -> Posicao -> Posicao
movePosicaoJanela(m,n) k (i,j) | ePosicaoValida (movePosicao k (i,j)) (m,n)  = (i,j)
                               | otherwise = movePosicao k (i,j)

-- | Converte uma posição no referencial em que a origem é no canto superior esquerdo da janela numa posição em que a origem passa a estar no centro da janela.
--
-- __NB:__ Considere posições válidas. Efetue arredondamentos como achar necessário.
origemAoCentro :: Dimensao -> Posicao -> Posicao
origemAoCentro (l,c) (y,x)  | y>l || x>c = (0,0)
                            |  even l || even c= (y,x) 
                            | otherwise = if l1>y then if c1>y then (y-div l 2,x-div c 2) 
                                                        else (y-div l 2,x+div c 2)
                                          else if c1>y then (y+div l 2,x-div c 2)
                                               else (y+div l 2,x+div c 2)
            where l1=l-div l 2
                  c1=c-div c 2

-- | Roda um par (posição,direção) 25% para a direita.
--
-- __NB:__ Vendo um par (posição,direção) como um vector, avança da posição de origem para a posição de destino do vetor, e cria um novo vetor a partir da posição de destino com a próxima direção na rosa dos ventos para a direita.
--
-- <<https://haslab.github.io/Teaching/LI1/2526/img/rodaposicaodirecao.png>>
rodaPosicaoDirecao :: (Posicao,Direcao) -> (Posicao,Direcao)
rodaPosicaoDirecao ((i,j) , dir)| dir == Norte = ( (i-1,j)  ,Nordeste )
                                | dir== Sul = ((i+1,j) , Sudoeste )
                                | dir == Nordeste = ((i-1,j+1) , Este )
                                | dir == Noroeste = ((i-1,j-1) , Norte )
                                | dir == Este  = ((i,j+1) , Sudeste )
                                | dir == Oeste  = ((i,j-1) , Noroeste )
                                | dir == Sudeste = ((i+1,j+1) , Sul) 
                                | otherwise =  ((i+1,j-1) , Sudoeste )

-- * Funções recursivas.

-- | Devolve o elemento num dado índice de uma lista.
--
-- __NB:__ Retorna @Nothing@ se o índice não existir.
encontraIndiceLista :: Int -> [a] -> Maybe a
encontraIndiceLista _ [] = Nothing
encontraIndiceLista 0 (h:_) = Just h
encontraIndiceLista n (h:t) | n < 0 = Nothing
                            | n > length (h:t) = Nothing
                            | otherwise = encontraIndiceLista (n-1) t
encontraIndiceLista1 :: Int -> [a] -> a
encontraIndiceLista1 _ [] = error "Nao existe esse indice"
encontraIndiceLista1 0 (h:_) = h
encontraIndiceLista1 n (h:t) | n < 0 || n>=length(h:t)= error "Nao existe esse indice"
                             | otherwise = encontraIndiceLista1 (n-1) t
                                                     
-- | Modifica um elemento num dado índice.
--
-- __NB:__ Devolve a própria lista se o elemento não existir.
atualizaIndiceLista :: Int -> a -> [a] -> [a]
atualizaIndiceLista 0 numero (_:t) = numero:t
atualizaIndiceLista _ _ [] = []
atualizaIndiceLista indice numero(h:t) = h:atualizaIndiceLista (indice-1) numero t

-- | Devolve o elemento numa dada posição de uma matriz.
--
-- __NB:__ Retorna @Nothing@ se a posição não existir.
encontraPosicaoMatriz :: Posicao -> Matriz a ->  Maybe a
encontraPosicaoMatriz _ [] = Nothing
encontraPosicaoMatriz (x,y) (h:t)  | length t >=x && length h > y = fAux (x,y) (h:t)
                                   | otherwise = Nothing
            where fAux :: Posicao -> Matriz a ->  Maybe a
                  fAux _ [] = Nothing
                  fAux(0,0) (h3:_) = Just (head h3)
                  fAux (i,j) ((_:t1):xs) | i==0 = fAux (i,j-1) [t1]
                                         | otherwise = fAux(i-1,j) xs
                  fAux _ _ = error "Matriz Vazia"
{- | encontraPosicaoMatriz1 | Função responsável por encontrar o 'Terreno' numa dada posição da matriz (diferente da encontraPosicaoMatriz , esta retorna um 'Terreno' , usado nas fichas posteriores para retorno de terrenos sem "Maybe" (mais fácil de usar)) -}
encontraPosicaoMatriz1 :: Posicao -> Matriz a ->  a
encontraPosicaoMatriz1 _ [] = undefined
encontraPosicaoMatriz1 (x,y) (h:t) | length t >=x && length h > y = fAux (x,y)(h:t)
                                   | otherwise = undefined
            where fAux :: Posicao -> Matriz a ->  a
                  fAux(0,0) (h3:_) = head h3
                  fAux (i,j) ((_:t1):xs) | i==0 = fAux (i,j-1) [t1]
                                         | otherwise = fAux(i-1,j) xs
                  fAux _ _ = error "Matriz Vazia"


-- | Modifica um elemento numa dada posição de uma matriz.
--
-- __NB:__ Devolve a própria matriz se o elemento não existir.
atualizaPosicaoMatriz :: Posicao -> a -> Matriz a -> Matriz a
atualizaPosicaoMatriz _ a [] = [[a]]
atualizaPosicaoMatriz (x,y) a (h:t) | length t >=x && length h > y = fAux (x,y) a (h:t)
                                    | otherwise = undefined
            where fAux :: Posicao -> a -> Matriz a -> Matriz a
                  fAux (0,0) a1 [] = [[a1]]
                  fAux (0,0) a1 [_:t1] = [a1:t1]
                  fAux (i,j) a1 ((h1:t1):t2) | i==0 = (h1:toList(fAux(i,j-1) a1 [t1])):t2
                                             | otherwise = (h1:t1):fAux(i-1,j) a1 t2
                  fAux _ _ _= error "deu erro"
                  toList :: Matriz a -> [a]
                  toList [] = []
                  toList (k:l) = k ++ toList l

atualizaPosicaoMatriz1 :: Posicao -> a -> Matriz a -> Matriz a
atualizaPosicaoMatriz1 _ _ [] = []
atualizaPosicaoMatriz1 (x,y) a (h:t) | length t >= x && length h > y = atualizaAux (x,y) a (h:t)
                                     | otherwise = h:t
      where atualizaAux :: Posicao -> a -> Matriz a -> Matriz a
            atualizaAux (0,0) a1 [] = [[a1]]
            atualizaAux (0,0) a1 ([]:t1) = [a1]:t1
            atualizaAux (0,0) a1 ((_:t1):t2) = (a1:t1):t2
            atualizaAux (i,j) a1 (h1:t1) | i==0 = atualizaIndiceLista j a1 h1 :t1 
                                         | otherwise = atualizaAux (i-1,j) a1 t1
            atualizaAux _ _ m = error "nao esta a fazer oque devia"

-- | Aplica uma sequência de movimentações a uma posição, pela ordem em que ocorrem na lista.
moveDirecoesPosicao :: [Direcao] -> Posicao -> Posicao
moveDirecoesPosicao [] _ = (0,0)
moveDirecoesPosicao (h:t) (x,y) = moveDirecoesPosicao t (movePosicao h (x,y))

-- | Aplica a mesma movimentação a uma lista de posições.
moveDirecaoPosicoes :: Direcao -> [Posicao] -> [Posicao]
moveDirecaoPosicoes _ [] = []
moveDirecaoPosicoes dir (h:t) = movePosicao dir h :moveDirecaoPosicoes dir t

-- | Verifica se uma matriz é válida, no sentido em que modela um rectângulo.
--
-- __NB:__ Todas as linhas devem ter o mesmo número de colunas. 
eMatrizValida :: Matriz a -> Bool
eMatrizValida [] = True
eMatrizValida [_] = True
eMatrizValida (h:t) = length h == length(head t) && eMatrizValida t