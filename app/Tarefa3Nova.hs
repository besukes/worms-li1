{-# OPTIONS_GHC -Wno-unrecognised-pragmas #-}
{-# HLINT ignore "Use tuple-section" #-}
{-|
Module      : Tarefa3Nova
Description : Avançar tempo do jogo.

Módulo para a realização da Tarefa 3 de LI1\/LP1 em 2025\/26.
-}

module Tarefa3Nova where

import Data.Either

import Labs2025_1
import Tarefa1Nova(validaEstado)
import Auxiliares(estaNoAr,ePosicaoEstadoLivre,roda45,testaBarril,testaMinhoca,removeDaLista,destroiPosicao,
                    calculaPosicoes)
-------------------------------------------------------------------------------------------------------------------------------------
--cabal clean && rm -rf t3-feedback.tix
--cabal run --enable-coverage t3-feedback
{--./runhpc.sh t3-feedback-}
------------------------------------------------------------------------------------------------------------------------------------
type Dano = Int
type Danos = [(Posicao,Dano)]


-- | Função principal da Tarefa 3. Avanço o estado do jogo um tick.
avancaEstado :: EstadoJogo -> EstadoJogo
avancaEstado e@(Estado mapa objetos minhocas) = foldr aplicaDanos e' danoss
    where
    minhocas' = map (uncurry $ avancaMinhoca e) (zip [0..] minhocas)
    (objetos',danoss) = partitionEithers $ map (uncurry $ avancaObjeto $ e { minhocasEstado = minhocas' }) (zip [0..] objetos)
    e' = Estado mapa objetos' minhocas'
--------------------------------------------------------------------------------------------------

---------------------------------------------------------------------------------------------
-- | Para um dado estado, dado o índice de uma minhoca na lista de minhocas e o estado dessa minhoca, retorna o novo estado da minhoca no próximo tick.
{-Criamos o calculaPos2 no intuito de avançar a Minhoca tendo em conta várias condições.
Verificamos que o estado que o avancaMinhoca recebe é ,efetivamente, sempre o mesmo , não sofrendo alterações mesmo depois das minhocas se terem movido,
oque implica que tivemos de verificar uma condição muito especifica , quando duas minhocas estão uma em cima da outra , pois , neste caso,
ou fazemos com que elas caiam juntas ao mesmo tempo , ou teremos de fazer com que apenas a de baixo caia , e a de cima se mantenha na mesma posição , para 
um avanço de tick . Decidimos que seria melhor ambas cairem juntas. -}
avancaMinhoca :: EstadoJogo -> NumMinhoca -> Minhocas -> Minhocas
avancaMinhoca estado@Estado{objetosEstado = ob , minhocasEstado = me ,mapaEstado = mapa} _ minhoca
    | validaEstado estado = funcaoAvanca minhoca mapa
    | otherwise  = minhoca
         where  dim = dimensaoMatriz mapa
                funcaoAvanca :: Minhocas -> MapaJogo -> Minhocas
                funcaoAvanca minhoca1@Minhoca{posicaoMinhoca = Nothing,vidaMinhoca = Morta} _= minhoca1
                funcaoAvanca Minhoca{posicaoMinhoca = Just (i,j),vidaMinhoca = k
                            ,jetpackMinhoca = m1,escavadoraMinhoca =m2,
                            dinamiteMinhoca =m3 ,minaMinhoca = m4,bazucaMinhoca = m5,
                            laserMinhoca=m6,nuke=m7,pocaoMinhoca=m8,direcaoMinhoca=dir} m
                    | testaBarril (i+1,j) ob && testaMinhoca (i+1,j) me && (estaNoAr mapa (i,j) || not(ePosicaoValida (i+1,j) dim))
                        = case terreno of
                            Nothing -> Minhoca{posicaoMinhoca= Nothing,vidaMinhoca = Morta
                                                                ,jetpackMinhoca = m1,escavadoraMinhoca =m2,
                                                                dinamiteMinhoca =m3 ,minaMinhoca = m4,bazucaMinhoca = m5,
                                                                laserMinhoca=m6,nuke=m7,pocaoMinhoca=m8,direcaoMinhoca=dir}
                            _ -> Minhoca{posicaoMinhoca = Just (i+1,j),vidaMinhoca = calculaVida terreno k
                                                                ,jetpackMinhoca = m1,escavadoraMinhoca =m2,
                                                                dinamiteMinhoca =m3 ,minaMinhoca = m4,bazucaMinhoca = m5,
                                                                laserMinhoca=m6,nuke=m7,pocaoMinhoca=m8,
                                                                direcaoMinhoca=dir}
                    | otherwise = Minhoca{posicaoMinhoca = Just (i,j),vidaMinhoca = calculaVida terreno k
                                        ,jetpackMinhoca = m1,escavadoraMinhoca =m2,
                                        dinamiteMinhoca =m3 ,minaMinhoca = m4,bazucaMinhoca = m5,
                                        laserMinhoca=m6,nuke=m7,pocaoMinhoca=m8,direcaoMinhoca=dir}
                                where   terreno = encontraPosicaoMatriz (i+1,j) m
                                        calculaVida :: Maybe Terrenos -> VidaMinhocas -> VidaMinhocas
                                        calculaVida _ (Viva 0) = Morta
                                        calculaVida terreno1 vida = case terreno1 of
                                                                    Nothing -> Morta
                                                                    Just Agua -> Morta
                                                                    _ -> vida
                funcaoAvanca _ _ = error "impossivel"
---------------------------------------------------------------------------------------------------------------------------
-------------------------------------------------------------------------------------------------------------------------
explodeNuke :: MapaJogo -> Danos
explodeNuke m = let lposicoes = calculaPosicoes (dimensaoMatriz m)
                in map (,1000) lposicoes
{- | explode | Função responsavel por definir os 'Danos'(par de ('Posicao','Dano') ,define os espaços da matriz onde existem danos) -}
explode :: Posicao  -> Int -> Int -> Int -> Danos
explode (x,y) n lim diametro
    = ((x,y),10*diametro):explodeAux (x,y) n lim diametro 
{- | explodeAux | Função auxiliar á função 'explode' , define os limites de uma explosão para calcular a area de explosão-}
explodeAux :: Posicao -> Int -> Int -> Int -> Danos 
explodeAux (x,y) indice limite diametro 
    | limite == indice = [(posNorte,danoCausado1),(posSul,danoCausado1),(posOeste,danoCausado1),(posEste,danoCausado1)]
    | limite > indice  =
        if indice > 1 then 
            (posNorte,danoCausado1):(posSul,danoCausado1):(posEste,danoCausado1):(posOeste,danoCausado1):
            (posNordeste,danoCausado3):(posNoroeste,danoCausado3):(posSudeste,danoCausado3):(posSudoeste,danoCausado3):
            ((x+indice,y+1),danoCausado2):((x+indice,y-1),danoCausado2):((x+1,y-indice),danoCausado2):
            ((x+1,y+indice),danoCausado2):((x-indice,y+1),danoCausado2):((x-indice,y-1),danoCausado2):
            ((x-1,y-indice),danoCausado2):((x-1,y+indice),danoCausado2)
            :explodeAux (x,y) (indice+1) limite (diametro-2)
        else 
            (posNorte,danoCausado1):(posSul,danoCausado1):(posEste,danoCausado1):(posOeste,danoCausado1):
            (posNordeste,danoCausado2):(posNoroeste,danoCausado2):(posSudeste,danoCausado2):(posSudoeste,danoCausado2):
            explodeAux (x,y) (indice+1) limite (diametro-2)
    | otherwise = []
         where  danoCausado1 = (diametro-2)*10 -- dano causado aos pontos que estejam , nesse dado momento , mais proximos da explosao
                danoCausado2 = (diametro-3)*10 -- dano causado aos penultimos pontos mais distantes da explosao
                danoCausado3 = (diametro-4)*10 -- dano causado ao ponto mais distante para indice>1
                posNorte = (x-indice,y)
                posSul = (x+indice,y)
                posEste = (x,y+indice)
                posOeste = (x,y-indice)
                posNordeste = (x-indice,y+indice)
                posNoroeste = (x-indice,y-indice)
                posSudeste = (x+indice,y+indice)
                posSudoeste = (x+indice,y-indice)
                --intermedio = div indice 2
-------------------------------------------------------------------------------------------------------------------------
{- |avancaObjeto(Mina,tempo Nothing)|
    Se uma minhoca se encontrar dentro da zona de explosao de uma mina então a mina irà ativar-se,
    caso contrário continua na mesma posição mas virada para norte ou caí,também virada para norte

== __Casos possiveis de ativação:__ 
 Se a posição de uma minhoca(que não seja o dono da mina) estiver a /Norte/ /Sul/ /Este/ /Oeste/ ou na posição da própria mina , esta retorna True-}
testaAtivaMina :: Posicao -> [Minhocas] -> Bool
testaAtivaMina pos l = not(testaMinhoca pos l) || not(testaMinhoca pos1 l) || not(testaMinhoca pos2 l) || not(testaMinhoca pos3 l) || not(testaMinhoca pos4 l)
        where pos1= movePosicao Norte pos
              pos2= movePosicao Sul pos
              pos3= movePosicao Este pos
              pos4= movePosicao Oeste pos
{- |calculaPos | Função  responsável por verificar se uma 'mina' pode cair ou não (efeito da gravidade) -}
calculaPos :: Posicao -> EstadoJogo -> Posicao
calculaPos (x,y) estado@Estado{objetosEstado = _ , minhocasEstado = _ ,mapaEstado = _}
    | ePosicaoEstadoLivre moveMina estado = moveMina
    | otherwise = (x,y)
                where moveMina = (x+1,y)
{- |calculaTempo | Função responsável por atualizar uma mina caso 'testaAtivaMina' retorne True ( ou seja , caso exista uma minhoca nas posições definidas pela função 'testaAtivaMina')-}
calculaTempo :: Posicao -> [Minhocas] -> Maybe Ticks
calculaTempo pos l | testaAtivaMina pos l = Just 2
                   | otherwise = Nothing
{- |calculaDir | Só se aplica para a 'Dinamite' . Se a Dinamite estiver numa movimentação de parábola então devolve a próxima posição rodada 45º para a direita.
Senão quer dizer que a dinamite está a cair horizontalmente e, portanto , a dinamite ficará voltada para cima por razões gravitícas e portanto tomará a direção norte   -}
calculaDir :: Bool -> Direcao -> Direcao
calculaDir bool dir | bool = dir
                    | otherwise = Norte
{- |calculaProxPosicao | Só se aplica para a 'Dinamite' . Se a Dinamite estiver numa movimentação de parábola e a posição de destino é livre então ela vai para essa posição.
Senão , quer dizer que a dinamite ou não está em parábola , ou a posição de destino não é livre portanto , testamos se a posição abaixo dela é livre e , se for , então ela desloca-se para essa posição.
Se estas condições não se concretizarem  então quer dizer que , a dinaminte encontra-se numa posição no qual está impedida de mover e , portanto, retorna a posição atual  -}
calculaProxPosicao :: Bool -> Posicao -> Posicao -> EstadoJogo -> Posicao
calculaProxPosicao estaEmParabola posAtual posParabola estado@Estado{objetosEstado = _ , minhocasEstado = _ ,mapaEstado = mapa}
    | estaEmParabola && ePosicaoEstadoLivre posParabola estado = posParabola
    | estaNoAr mapa posAtual && ePosicaoEstadoLivre posNova estado = posNova
    | otherwise = posAtual
                where posNova = movePosicao Sul posAtual
---------------------------------------------------------------------------------------------------------------------------------
{- |avancaObjeto|  Para um dado estado, dado o índice de um objeto na lista de objetos e o estado desse objeto, retorna o novo estado do objeto no próximo tick ou, caso o objeto exploda, uma lista de posições afetadas com o dano associado. 


==   __Caso de Mina (Sem tempo de Disparo):__
Para o caso da mina sem tempo de disparo,começamos por verificar se a posição por debaixo da mina é valida, pois, como só recebemos estados 
válidos, se isto não acontecer , então a mina está em queda livre (pois a mina não pode estar num terreno opaco e portanto estarà em Água/Ar), oque 
implica que ela cairá para fora do mapa(0 posições afetadas por esta mina).
Caso a posição por debaixo da mina seja válida , então começamos por testar se ela está no ar , e depois testamos se a posição para onde ela vai ,ou fica,
possui alguma minhoca (que não o dono) que a possa ativar, e retorna o objeto tendo em conta todas estas
condições (É de notar que a ordem pela qual se faz a verificacao se está no ar ou se ativaMina é indiferente,
pois ambas são executadas de qualquer maneira , apenas temos de trocar o output).  

== __Caso de Bazuca:__
Se a posição atual da bazuca for estado livre então se a próxima posição tendo em conta a direção dela:
For válida : Vai para a próxima posição 
Se não for válida  , i.e , se for para fora da matriz , então não aplica danos
Se a posição atual não for estado livre , então explode , sendo o centro da explosão a posição atual  
                                                             

== __Caso de Dinamite:__
Para o caso da dinamite , primeiro verificamos se ela está na iminência de explodir , se isso se verificar retorna a lista das posicoes afetadas
com os respetivos danos ,se não, ela testa se a posicao para onde a dinamite quer ir é valida (se não for,indica que não haverá danos causados).
Depois disso verifica se a dinamite ainda está a efetuar um movimento do tipo parabola e , se este for o caso , e se a proxima posição deste 
movimento for livre,a dinamite desloca se para esse mesmo local , se isso não se verificar , a função testa se a posição abaixo da dinamite é livre.
Se a nova posição for livre,então a dinamite desce uma unidade e fica nessa posição , avançando no tempo , caso isso não se verifique,
a dinamite continua na mesma posição e avança no tempo(isto acontece pois indica nos que a dinamite encontra se numa condição em que apenas pode permanecer 
no sitio onde está).

== __Caso de Mina (Com tempo de disparo):__
Se a mina estiver na iminência de explodir , então executamos a função 'explodir' com os respetivos paramêtros.
Senão , verificamos se a próxima posição dela(Tendo em conta a direção) é válida , pois , se não for , não aplica danos.
Se a posição for válida fazemos a 'calculaPos'
-}
avancaObjeto :: EstadoJogo -> NumObjeto -> Objetos -> Either Objetos Danos
avancaObjeto estado@Estado{objetosEstado = _ , minhocasEstado = lme ,mapaEstado = mapa} _ 
    ob@Disparo{direcaoDisparo=dir,posicaoDisparo=pos,tipoDisparo=arma,tempoDisparo = Nothing,donoDisparo=n}
    | validaEstado estado || True  = case arma of
        Bazuca->    if ePosicaoEstadoLivre pos estado then 
                                        if ePosicaoValida proxPos dim then 
                                            Left (Disparo{direcaoDisparo=dir,posicaoDisparo=proxPos,tipoDisparo=arma,tempoDisparo=Nothing,donoDisparo=n})
                                        else Right []
                    else Right(explode pos 1 2 5)
        Mina->  if ePosicaoValida moveMina dim then
                    Left Disparo{direcaoDisparo=Norte,posicaoDisparo=testaPos,tipoDisparo=arma,
                                tempoDisparo=calculaTempo testaPos novaLista,donoDisparo=n}
                else Right []
        _ -> error "impossivel"                
    | otherwise = Left ob
                    where proxPos = movePosicao dir pos
                          dim = dimensaoMatriz mapa
                          moveMina = movePosicao Sul pos
                          novaLista = removeDaLista lme n
                          testaPos = calculaPos pos estado
avancaObjeto estado@Estado{objetosEstado = _ , minhocasEstado = _ ,mapaEstado = mapa} _ 
    ob@Disparo{direcaoDisparo=dir,posicaoDisparo=pos,tipoDisparo=arma,tempoDisparo=Just k,donoDisparo=n}
    | validaEstado estado || True = case arma of
                            Dinamite-> if k==0 then Right(explode pos 1 3 7)
                                       else if ePosicaoValida posNova dim then
                                                if ePosicaoEstadoLivre posNova estado then
                                                    Left Disparo{direcaoDisparo=calculaDir estaEmParabola dirNova
                                                            ,posicaoDisparo=calculaProxPosicao estaEmParabola pos posNova estado
                                                            ,tipoDisparo=arma
                                                            ,tempoDisparo=Just (k-1)
                                                            ,donoDisparo=n}
                                                else Left Disparo{direcaoDisparo= Norte
                                                            ,posicaoDisparo= calculaPos pos estado
                                                            ,tipoDisparo=arma
                                                            ,tempoDisparo=Just (k-1)
                                                            ,donoDisparo=n}
                                            else Right []
                            Mina->  if k==0 then Right(explode pos 1 1 3)
                                     else   if ePosicaoValida proxPos dim then
                                                Left Disparo{direcaoDisparo= Norte
                                                                      ,posicaoDisparo=calculaPos pos estado
                                                                      ,tipoDisparo=arma
                                                                      ,tempoDisparo=Just (k-1)
                                                                      ,donoDisparo=n}
                                            else Right []
                            Nuke -> if k==0 then Right (explodeNuke mapa)
                                    else if ePosicaoEstadoLivre proxPos estado then 
                                            Left Disparo{direcaoDisparo= Sul
                                                        ,posicaoDisparo=proxPos
                                                        ,tipoDisparo=arma
                                                        ,tempoDisparo=Just (k-1)
                                                        ,donoDisparo=n}
                                         else Right (explodeNuke mapa)
                            _ -> error "impossivel"                 
    | otherwise = Left ob
                where (posNova,dirNova) = roda45(pos,dir)
                      proxPos = movePosicao Sul pos
                      dim = dimensaoMatriz mapa
                      estaEmParabola = dir /= Norte && dir /= Sul
avancaObjeto estado@Estado{objetosEstado = _, minhocasEstado = _ ,mapaEstado = _} _
    ob@Barril {posicaoBarril=(i,j),explodeBarril = bool}
    | validaEstado estado = if bool then Right (explode (i,j) 1 2 5)
                            else Left Barril{posicaoBarril=(i,j),explodeBarril=ePosicaoEstadoLivre (i+1,j) estado}
    | otherwise = Left ob
---------------------------------------------------------------------------------------------------
-- | Para uma lista de posições afetadas por uma explosão, recebe um estado e calcula o novo estado em que esses danos são aplicados.
aplicaDanos :: Danos -> EstadoJogo -> EstadoJogo
aplicaDanos [] estado = estado
aplicaDanos listaDanos Estado{objetosEstado=lOb,minhocasEstado = lme,mapaEstado = mapa}
    = Estado{objetosEstado = aplicaObjetos listaDanosFinal lOb , minhocasEstado = aplicaMinhocas listaDanosFinal lme
            , mapaEstado = aplicaMapa listaDanosFinal mapa}
        where listaDanosFinal = filter (\(pos,_) -> ePosicaoValida pos dim) listaDanos
              dim = dimensaoMatriz mapa
{- |aplicaObjetos| Função responsável por aplicar o estado de iminência de explosão nos barrís existentes 



==   __Exemplo de uso__:

  Se existe uma explosão  ,e se existe um outro barril que esteja dentro da área de explosão  , este barril irá de forma consequente , entrar em estado de iminência de explosão 

Este caso funciona para qualquer barril dentro da lista de objetos que esteja na range de explosão -}
aplicaObjetos :: Danos -> [Objetos] -> [Objetos]
aplicaObjetos _ [] = []
aplicaObjetos [] l = l
aplicaObjetos lista (x:xs)
    = funcAux lista x:aplicaObjetos lista xs
        where funcAux :: Danos -> Objetos -> Objetos
              funcAux [] ob = ob
              funcAux ((pos,_):t) ob@Barril{posicaoBarril=pos1,explodeBarril = _}
                | pos == pos1 = Barril{posicaoBarril=pos1,explodeBarril=True}
                | otherwise = funcAux t ob
              funcAux _ ob@Disparo{direcaoDisparo=_,posicaoDisparo=_,tipoDisparo=_,tempoDisparo=_,donoDisparo=_} = ob

{- | funcaocv | Função Auxiliar usada para calcular a diferença de vida/dano quando uma minhoca está dentro da área de uma explosão (Usada na 'aplicaMinhocas')



==   __Se Dano < HP da minhoca__:

   Retorna Minhoca Viva (HP da minhoca - Dano)

==   __Se Dano > HP da Minhoca__: 

   Retorna Minhoca Morta   -}  
funcaocv :: Int -> Int -> VidaMinhocas
funcaocv vida dano 
 | vida - dano <= 0  = Morta
 | otherwise  = Viva danoaplicado
 where danoaplicado = vida - dano
{- | aplicaMinhocas | Função responsável por aplicar os 'Danos' previamente calculados a uma lista de minhocas , verifica se a minhoca(á qual está a aplicar o dano) está viva -} 
aplicaMinhocas :: Danos -> [Minhocas] -> [Minhocas]
aplicaMinhocas _ [] = []
aplicaMinhocas [] l = l
aplicaMinhocas danos (morta@Minhoca{vidaMinhoca = Morta ,posicaoMinhoca = _ 
                                        ,jetpackMinhoca = _,escavadoraMinhoca =_,dinamiteMinhoca =_
                                        ,minaMinhoca = _,bazucaMinhoca = _}:ms) = morta:aplicaMinhocas danos ms
aplicaMinhocas danos (viva@Minhoca{vidaMinhoca = Viva k  ,posicaoMinhoca = Just pos 
                                  ,jetpackMinhoca = m1,escavadoraMinhoca =m2,dinamiteMinhoca =m3 
                                  ,minaMinhoca = m4,bazucaMinhoca = m5,laserMinhoca=m6,nuke=m7,pocaoMinhoca=m8,
                                    direcaoMinhoca=dir}:ms)
 = fAuxiliar danos viva : aplicaMinhocas danos ms
    where fAuxiliar :: Danos -> Minhocas -> Minhocas
          fAuxiliar [] m = m
          fAuxiliar (d:ds) m
           | pos == fst d = Minhoca{vidaMinhoca = funcaocv k (snd d) ,posicaoMinhoca = Just pos 
                                    ,jetpackMinhoca = m1,escavadoraMinhoca =m2,dinamiteMinhoca =m3 
                                    ,minaMinhoca = m4,bazucaMinhoca = m5,laserMinhoca=m6,nuke=m7,pocaoMinhoca=m8,
                                    direcaoMinhoca=dir}
           | otherwise = fAuxiliar ds m
aplicaMinhocas _ _ = error "impossivel"
{- | aplicaMapa | Função responsável por destruir todos os terrenos 'Terra' que estejam dentro da área de explosão , previamente definida em 'Danos' -} 
aplicaMapa :: Danos -> MapaJogo -> MapaJogo
aplicaMapa [] mapa = mapa
aplicaMapa ((pos,_):xs) mapa 
    = aplicaMapa xs (destroiPosicao pos mapa)
