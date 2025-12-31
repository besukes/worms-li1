{-|
Module      : Auxiliares
Description : Guardar funções que são usadas pelo decorrer dos módulos



Este módulo é um acumulo de funções que são usadas em todos os outros , é um centro que se guarda funções auxiliares ( que achamos que não tinham importância suficiente para estar no seu módulo)

--}
module Auxiliares where

import Tarefa0_geral
import Labs2025_1


-- |
-- -> Função que dado um Mapa e um terreno retorna todas as posições desse mesmo mapa correspondentes a esse terreno , utilizando a função @calculaPosições@ e @funcaoTerreno@
procuraTerrenos :: MapaJogo -> Terrenos -> [Posicao]
procuraTerrenos [] _ = []
procuraTerrenos mapa terreno = funcaoTerreno terreno mapa $ calculaPosicoes $ dimensaoMatriz mapa
-- |

-- |
-- -> Função complementar da procuraTerrenos , filtra as posições da calculaPosicoes , tal que dado um terreno retorna todas as posições de um mapa com esse terreno
funcaoTerreno :: Terrenos -> MapaJogo -> [Posicao] -> [Posicao]
funcaoTerreno _ _ [] = []
funcaoTerreno terreno mapa l
    = filter (\terrenoAtual ->  encontraPosicaoMatriz1 terrenoAtual mapa == terreno) l
-- |

-- |
-- -> Função da tarefa4 que dado uma dimensão de uma matriz calcula todas as posições dessa mesma
calculaPosicoes :: Dimensao -> [Posicao]
calculaPosicoes (i,j) | i>=0 = calculaLinha i j ++ calculaPosicoes (i-1,j)
                      | otherwise = []
    where calculaLinha :: Int -> Int -> [Posicao]
          calculaLinha ind coluna
            | coluna >= 0 = (ind,coluna):calculaLinha ind (coluna-1)
            | otherwise = []
-- |

-- |
-- -> Função que testa se uma posição é destrutível , isto é , se pode ser alterada pela utilização de Bazuca,Dinamite e Escavadora(o Laser destroí todos os terrenos exceto água)
eTerrenoDestrutivel :: Terrenos -> Bool
eTerrenoDestrutivel terreno = terreno == Terra || terreno==Musgo || terreno==Neve
-- |

encontraQuantidadeArmaMinhoca :: TipoArma -> Minhocas -> Int
encontraQuantidadeArmaMinhoca Jetpack Minhoca{jetpackMinhoca = a} = a
encontraQuantidadeArmaMinhoca Escavadora Minhoca{escavadoraMinhoca = a} = a
encontraQuantidadeArmaMinhoca Bazuca Minhoca{bazucaMinhoca = a} = a
encontraQuantidadeArmaMinhoca Mina Minhoca{minaMinhoca = a} = a
encontraQuantidadeArmaMinhoca Dinamite Minhoca{dinamiteMinhoca = a} = a
encontraQuantidadeArmaMinhoca Pocao Minhoca{pocaoMinhoca = a} = a
encontraQuantidadeArmaMinhoca Nuke Minhoca{nuke = a} = a
encontraQuantidadeArmaMinhoca Laser Minhoca{laserMinhoca = a} = a
-------------------------------------------------------------------------------------------------
{- | atualizaQuantidadeArmaMinhoca | Função responsável por atualizar a quantidade de munição de um 'TipoArma' de uma 'Minhoca' -}
atualizaQuantidadeArmaMinhoca :: TipoArma -> Minhocas -> Int -> Minhocas
atualizaQuantidadeArmaMinhoca   Jetpack minhoca@Minhoca{jetpackMinhoca=m1} novaM       
      = minhoca {jetpackMinhoca = novaM+m1}
atualizaQuantidadeArmaMinhoca   Escavadora minhoca@Minhoca{escavadoraMinhoca=m1} novaM    
      = minhoca {escavadoraMinhoca = novaM+m1}
atualizaQuantidadeArmaMinhoca   Bazuca minhoca@Minhoca{bazucaMinhoca=m1} novaM        
      = minhoca{bazucaMinhoca = novaM+m1}
atualizaQuantidadeArmaMinhoca   Mina minhoca@Minhoca{minaMinhoca=m1} novaM          
      = minhoca {minaMinhoca = novaM+m1}
atualizaQuantidadeArmaMinhoca   Dinamite minhoca@Minhoca{dinamiteMinhoca=m1} novaM      
      = minhoca {dinamiteMinhoca = novaM+m1}
atualizaQuantidadeArmaMinhoca   Nuke minhoca@Minhoca{nuke=m1} novaM      
      = minhoca {nuke = novaM+m1}
atualizaQuantidadeArmaMinhoca   Laser minhoca@Minhoca{laserMinhoca=m1} novaM      
      = minhoca {laserMinhoca = novaM+m1}
atualizaQuantidadeArmaMinhoca   Pocao minhoca@Minhoca{pocaoMinhoca=m1} novaM      
      = minhoca {pocaoMinhoca = novaM+m1}

-- | Verifica se um tipo de terreno é opaco, i.e., não permite que objetos ou minhocas se encontrem por cima dele.
-----------------------------------------------------------------------------------------------------------------
-- __NB:__ Apenas @Terra@ ou @Pedra@ são opacos.
eTerrenoOpaco :: Terrenos -> Bool
eTerrenoOpaco terreno   | terreno == Pedra || terreno == Terra || terreno == Musgo 
                              || terreno==Neve = True
                        | otherwise = False

-- | Verifica se uma posição do mapa está livre, i.e., pode ser ocupada por um objeto ou minhoca.
-----------------------------------------------------------------------------------------------------------
-- __NB:__ Uma posição está livre se não contiver um terreno opaco.
ePosicaoMapaLivre :: Posicao -> MapaJogo -> Bool
ePosicaoMapaLivre _ [] = False
ePosicaoMapaLivre (x,y) mapa@(h:t) | ePosicaoValida(x,y) dim = not(eTerrenoOpaco (encontraPosicaoMatriz1 (x,y) (h:t)))
                                   | otherwise = False
                  where dim = dimensaoMatriz mapa

----------------------------------------------------------------------------------------------------------------
-- | Verifica se uma posição do estado está livre, i.e., pode ser ocupada por um objeto ou minhoca.
--
-- __NB:__ Uma posição está livre se o mapa estiver livre e se não estiver já uma minhoca ou um barril nessa posição.
ePosicaoEstadoLivre :: Posicao -> EstadoJogo -> Bool
ePosicaoEstadoLivre (x,y) Estado {mapaEstado =m,objetosEstado =b , minhocasEstado = l}
     = ePosicaoMapaLivre(x,y)m && testaBarril(x,y)b && testaMinhoca(x,y)l 
{- | TestaBarril| Função responsável por verificar se existe um barril, dentro de uma lista de 'Objeto', numa 'Posicao' previamente fornecida  -}
testaBarril :: Posicao -> [Objetos] -> Bool
testaBarril (_,_) [] = True -- se nao houver nenhum barril retorna True
testaBarril(x1,y1) ((Barril {posicaoBarril=(x2,y2)}):t) | x1==x2 && y1==y2 = False --se tiver um barril entao retornamos falso
                                                        | otherwise = testaBarril(x1,y1) t
testaBarril(x1,y1) (_:t) = testaBarril(x1,y1) t
{- | testaMinhoca | Função responsável por verificar se existe uma minhoca , dentro de uma lista de 'Minhoca' , numa 'Posicao' previamente fornecida -}
testaMinhoca :: Posicao -> [Minhocas] -> Bool
testaMinhoca (_,_) [] = True -- mesmo conceito de cima
testaMinhoca (x1,y1) ((Minhoca {posicaoMinhoca=Just (x2,y2)}):t) | x1==x2 && y1==y2 = False
                                                                 | otherwise = testaMinhoca(x1,y1) t
testaMinhoca (x1,y1) (_:t) = testaMinhoca(x1,y1) t

-- | Verifica se numa lista de objetos já existe um disparo feito para uma dada arma por uma dada minhoca.
minhocaTemDisparo :: TipoArma -> Int -> [Objetos] -> Bool
minhocaTemDisparo _ _ [] = True
minhocaTemDisparo arma indice ((Disparo{tipoDisparo=tipo , donoDisparo = dono}):t) =  not(dono == indice && tipo == arma) && minhocaTemDisparo arma indice t
minhocaTemDisparo arma indice (_:t) = minhocaTemDisparo arma indice t


-------------------------------------------------------------------------------------------------------------
-- | Destrói uma dada posição no mapa (tipicamente como consequência de uma explosão).
--
-- __NB__: Só terrenos @Terra@ pode ser destruídos.
destroiPosicao :: Posicao -> MapaJogo -> MapaJogo
destroiPosicao _ []  = []
destroiPosicao (x,y) mapa  = case terreno of 
                                Just Terra -> atualizaPosicaoMatriz1 (x,y) Ar mapa
                                Just Musgo -> atualizaPosicaoMatriz1 (x,y) Terra mapa
                                Just Neve -> atualizaPosicaoMatriz1 (x,y) Ar mapa
                                _ -> mapa

            where terreno = encontraPosicaoMatriz (x,y) mapa
-- Adiciona um novo objeto a um estado.


{- |adicionaObjeto| Função responsável por adicionar um 'Objeto' á lista de objetos de um estado , e retornar esse novo estado


   __NB__:

 A posição onde é inserido não é relevante.-}
adicionaObjeto :: Objetos -> EstadoJogo -> EstadoJogo
adicionaObjeto a Estado{objetosEstado = l ,minhocasEstado = k , mapaEstado = k1} 
      = Estado{objetosEstado = a:l ,minhocasEstado = k , mapaEstado = k1}
{- | estaNoAr| Função responsável por verificar se existe um terreno 'Ar' abaixo de uma posição que é fornecida -}
estaNoAr :: MapaJogo -> Posicao -> Bool -- retorna se esta no ar ou nao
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


-- | 
-- -> Função que dado uma minhoca retorna sempre uma posição , de modo a tornar certas funções que requerem a posição da minhoca mais seguras
encontraPosicao :: Minhocas -> Posicao
encontraPosicao Minhoca{posicaoMinhoca=Nothing} = (-1,-1)
encontraPosicao Minhoca{posicaoMinhoca=Just pos} = pos
-- |

-- |
-- -> Função que testa se uma dada posição já contém um drop
testaDrop :: Posicao -> [Objetos] -> Bool
testaDrop _ [] = True
testaDrop pos (Drop{posicaoDrop=pos1}:t) = pos/=pos1 && testaDrop pos t
testaDrop pos (_:t) = testaDrop pos t
-- |

-- |
-- -> Função que dado um objeto testa se existe outro nessa mesma posição e , se for um objeto do tipo disparo (que não mina) que cause um disparo , então explode ao entrar em contacto com outro objeto
naoExisteObjeto :: Objetos -> [Objetos] -> Bool
naoExisteObjeto _ [] = True
naoExisteObjeto Disparo{tipoDisparo=Mina} _ = True
naoExisteObjeto d@Drop{posicaoDrop=pos} (Disparo{posicaoDisparo=pos1}:t) = pos/=pos1 && naoExisteObjeto d t
naoExisteObjeto d@Drop{posicaoDrop=pos,armaDrop1=a1,armaDrop2=b2} 
      (Drop{posicaoDrop = pos1,armaDrop1=a,armaDrop2=b}:t) 
       = (pos/= pos1 ||  a==a1 && b==b2) && naoExisteObjeto d t
naoExisteObjeto d@Disparo{posicaoDisparo=pos} (Disparo{posicaoDisparo=pos1}:t)
      = pos/= pos1 && naoExisteObjeto d t
naoExisteObjeto d@Disparo{posicaoDisparo=pos} (Drop{posicaoDrop=pos1}:t)
      = pos/= pos1 && naoExisteObjeto d t
naoExisteObjeto d@Disparo{posicaoDisparo=pos} (Barril{posicaoBarril=pos1}:t)
      = pos/= pos1 && naoExisteObjeto d t
naoExisteObjeto pos (_:t) = naoExisteObjeto pos t
-- |


-- |
-- -> Função que retira um dado objeto de uma lista de objetos , se ele pertencer à mesma
removeObjeto :: Objetos -> [Objetos] -> [Objetos]
removeObjeto _ [] = []
removeObjeto ob@Disparo{} (a@Disparo{donoDisparo=d,tipoDisparo=t}:xs) 
      | donoDisparo ob == d && tipoDisparo ob == t = xs
      | otherwise = a:removeObjeto ob xs
removeObjeto ob@Disparo{} (_:xs) = removeObjeto ob xs
removeObjeto ob@Drop{} (a@Drop{posicaoDrop=pos}:xs)
      | posicaoDrop ob == pos = xs
      | otherwise = a:removeObjeto ob xs
removeObjeto ob@Drop{} (_:t) = removeObjeto ob t
removeObjeto ob@Barril{} (a@Barril{posicaoBarril=pos}:xs)
      | posicaoBarril ob == pos = xs
      | otherwise = a:removeObjeto ob xs
removeObjeto ob@Barril{} (_:t) = removeObjeto ob t
-- |

-- |
-- -> Função referente à utilização do laser numa minhoca , caso o laser seja utilizado numa minhoca , causa 50 de dano à mesma
atualizaMinhocas :: Posicao -> [Minhocas] -> [Minhocas]
atualizaMinhocas _ [] = []
atualizaMinhocas pos (m@Minhoca{posicaoMinhoca=Just p,vidaMinhoca= Viva k}:t) 
      | pos==p = m{vidaMinhoca=if k-50 <=0 then Morta else Viva (k-50)}: atualizaMinhocas pos t
      | otherwise = m:atualizaMinhocas pos t
atualizaMinhocas pos (m@Minhoca{posicaoMinhoca=Just p,vidaMinhoca= Morta}:t)
      | pos==p = m{posicaoMinhoca=Nothing} :atualizaMinhocas pos t
      | otherwise = m:atualizaMinhocas pos t
atualizaMinhocas pos (m:t) = m:atualizaMinhocas pos t
-- |

-- |
-- -> Dado uma posição remove todos os objetos de uma lista nessa mesma posição
removeObjetos :: Posicao -> [Objetos] -> [Objetos]
removeObjetos _ [] = []
removeObjetos pos (o@Drop{posicaoDrop=p}:t)
      | pos==p = removeObjetos pos t
      | otherwise = o:removeObjetos pos t
removeObjetos pos (o@Barril{posicaoBarril=p,explodeBarril=bool}:t)
      | pos == p = if bool then removeObjetos pos t else o{explodeBarril=True}:removeObjetos pos t
      | otherwise = o:removeObjetos pos t
removeObjetos pos (o@Disparo{posicaoDisparo=p}:t)
      | pos==p = removeObjetos pos t
      | otherwise = o:removeObjetos pos t
-- |


-- |
-- -> Função estilo quickSort que ordena uma lista de posições de modo crescente pelo índice de linha da posição
sortMaisAlta :: [Posicao] -> [Posicao]
sortMaisAlta [] = []
sortMaisAlta ((x,y):t) = sortMaisAlta [u | u@(i,_)<-t , i<y] ++ [(x,y)] ++ sortMaisAlta [u | u@(i,_) <- t , i>=y]
-- |


-- | 
-- -> Testa se exita alguma minhoca viva numa lista de minhocas (tem posição e não está morta)
existemMinhocasVivas :: [Minhocas] -> Bool
existemMinhocasVivas [] = False
existemMinhocasVivas (Minhoca{vidaMinhoca=k,posicaoMinhoca=p}:t)
      =not(k==Morta || p==Nothing) || existemMinhocasVivas t
-- |


-- | 
-- -> Função que testa se uma minhoca está na posição de um drop , e se estiver recebe as munições desse drop
estaNoDrop :: Minhocas -> [Objetos] -> Minhocas
estaNoDrop m@Minhoca{vidaMinhoca = Viva _ ,posicaoMinhoca = Just pos} 
            (Drop {posicaoDrop=posDrop,armaDrop1= arma1,armaDrop2=arma2,municaoDrop1=mun1,
            municaoDrop2=mun2,explodeDrop=bool}:t)
      | pos == posDrop && not bool 
            = atualizaQuantidadeArmaMinhoca arma2 (atualizaQuantidadeArmaMinhoca arma1 m mun1) mun2
      | otherwise = estaNoDrop m t
estaNoDrop m (_:t) = estaNoDrop m t
estaNoDrop m _ = m
-- |
