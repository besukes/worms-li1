{-|
Module      : Tarefa3
Description : Avançar tempo do jogo.

Módulo para a realização da Tarefa 3 de LI1\/LP1 em 2025\/26.
-}

module Tarefa3 where

import Data.Either

import Labs2025
import Tarefa1(validaEstado)
import Tarefa2(existeminhoca)
import Tarefa0_2025(estaNoAr,ePosicaoEstadoLivre,roda45,testaBarril,eTerrenoOpaco,testaMinhoca,removeDaLista,destroiPosicao)

type Dano = Int
type Danos = [(Posicao,Dano)]

-- | Função principal da Tarefa 3. Avanço o estado do jogo um tick.
avancaEstado :: Estado -> Estado
avancaEstado e@(Estado mapa objetos minhocas) = foldr aplicaDanos e' danoss
    where
    minhocas' = map (uncurry $ avancaMinhoca e) (zip [0..] minhocas)
    (objetos',danoss) = partitionEithers $ map (uncurry $ avancaObjeto $ e { minhocasEstado = minhocas' }) (zip [0..] objetos)
    e' = Estado mapa objetos' minhocas'
--------------------------------------------------------------------------------------------------

---------------------------------------------------------------------------------------------
-- | Para um dado estado, dado o índice de uma minhoca na lista de minhocas e o estado dessa minhoca, retorna o novo estado da minhoca no próximo tick.
avancaMinhoca :: Estado -> NumMinhoca -> Minhoca -> Minhoca
avancaMinhoca estado@Estado{objetosEstado = _ , minhocasEstado = _ ,mapaEstado = mapa} _ minhoca
    | validaEstado estado = funcaoAvanca minhoca mapa
    | otherwise = minhoca
         where  dim = dimensaoMatriz mapa
                funcaoAvanca :: Minhoca -> Mapa -> Minhoca
                funcaoAvanca minhoca1@Minhoca{posicaoMinhoca = Nothing,vidaMinhoca = Morta} _= minhoca1
                funcaoAvanca minhoca1@Minhoca{posicaoMinhoca = Just (i,j),vidaMinhoca = k
                            ,jetpackMinhoca = m1,escavadoraMinhoca =m2,
                            dinamiteMinhoca =m3 ,minaMinhoca = m4,bazucaMinhoca = m5} m
                    | terreno == Ar || terreno == Agua = 
                            if ePosicaoValida (i+1,j) dim 
                                then if terreno == Agua then Minhoca{posicaoMinhoca = Just (i+1,j),vidaMinhoca = Morta
                                                                ,jetpackMinhoca = m1,escavadoraMinhoca =m2,
                                                                dinamiteMinhoca =m3 ,minaMinhoca = m4,bazucaMinhoca = m5}
                                     else Minhoca{posicaoMinhoca = Just (i+1,j),vidaMinhoca = k
                                                ,jetpackMinhoca = m1,escavadoraMinhoca =m2,
                                                dinamiteMinhoca =m3 ,minaMinhoca = m4,bazucaMinhoca = m5}
                            else Minhoca{posicaoMinhoca = Nothing,vidaMinhoca = Morta
                                                            ,jetpackMinhoca = m1,escavadoraMinhoca =m2,
                                                            dinamiteMinhoca =m3 ,minaMinhoca = m4,bazucaMinhoca = m5}
                    | otherwise = minhoca1
                                where terreno = encontraPosicaoMatriz1 (i+1,j) m
                funcaoAvanca _ _ = error "impossible"
---------------------------------------------------------------------------------------------------------------------------
-------------------------------------------------------------------------------------------------------------------------
----------------------------------------------------------------------------------------------------------------
explode :: Posicao  -> Int -> Int -> Int -> Danos
explode (x,y) n lim diametro
    = ((x,y),10*diametro):explodeAux (x,y) n lim diametro 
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
            :explodeAux (x,y) (indice+1) limite (diametro-2*indice)
        else 
            (posNorte,danoCausado1):(posSul,danoCausado1):(posEste,danoCausado1):(posOeste,danoCausado1):
            (posNordeste,danoCausado2):(posNoroeste,danoCausado2):(posSudeste,danoCausado2):(posSudoeste,danoCausado2):
            explodeAux (x,y) (indice+1) limite (diametro-2*indice)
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
{--|avancaObjeto(Mina,tempo Nothing)|
    Se uma minhoca se encontrar dentro da zona de explosao de uma mina então a mina irà ativar-se,
    caso contrário continua na mesma posição mas virada para norte ou caí,também virada para norte--}
testaAtivaMina :: Posicao -> [Minhoca] -> Bool
testaAtivaMina pos l = not(testaMinhoca pos l) || not(testaMinhoca pos1 l) || not(testaMinhoca pos2 l) || not(testaMinhoca pos3 l) || not(testaMinhoca pos4 l)
        where pos1= movePosicao Norte pos
              pos2= movePosicao Sul pos
              pos3= movePosicao Este pos
              pos4= movePosicao Oeste pos
-----------------------------------------------------------------------------------------------------------------------
calculaPos :: Posicao -> Estado -> Posicao
calculaPos (x,y) Estado{objetosEstado = lob , minhocasEstado = lme ,mapaEstado = mapa}
    | estaNoAr mapa (x,y) && testaBarril moveMina lob && testaMinhoca moveMina lme = moveMina
    | otherwise = (x,y)
                where moveMina = (x+1,y)
calculaTempo :: Posicao -> [Minhoca] -> Maybe Ticks
calculaTempo pos l | testaAtivaMina pos l = Just 2
                   | otherwise = Nothing
--------------------------------------------------------------------------------------------------------------------------
-- | Para um dado estado, dado o índice de um objeto na lista de objetos e o estado desse objeto, retorna o novo estado do objeto no próximo tick ou, caso o objeto expluda, uma lista de posições afetadas com o dano associado.
avancaObjeto :: Estado -> NumObjeto -> Objeto -> Either Objeto Danos
avancaObjeto estado@Estado{objetosEstado = _ , minhocasEstado = lme ,mapaEstado = mapa} _ 
    ob@Disparo{direcaoDisparo=dir,posicaoDisparo=pos,tipoDisparo=arma,tempoDisparo = Nothing,donoDisparo=n}
    | validaEstado estado = case arma of
        Bazuca->    if ePosicaoEstadoLivre pos estado then 
                                        if ePosicaoValida proxPos dim then 
                                            Left (Disparo{direcaoDisparo=dir,posicaoDisparo=proxPos,tipoDisparo=arma,tempoDisparo=Nothing,donoDisparo=n})
                                        else Right []
                    else Right(explode pos 1 2 5)
        Mina->  if ePosicaoValida moveMina dim then
                    Left Disparo{direcaoDisparo=Norte,posicaoDisparo=calculaPos pos estado,tipoDisparo=arma,
                                tempoDisparo=calculaTempo moveMina novaLista,donoDisparo=n}
                else Right []
{--Para o caso da mina sem tempo de disparo,começamos por verificar se a posição por debaixo da mina é valida, pois, como só recebemos estados 
válidos, se isto não acontecer , então a mina está em queda livre (pois a mina não pode estar num terreno opaco e portanto estarà em Água/Ar), oque 
implica que ela cairá para fora do mapa(0 posições afetadas por esta mina).
Caso a posição por debaixo da mina seja válida , então começamos por testar se ela está no ar , e depois testamos se a posição para onde ela vai ,ou fica,
possui alguma minhoca (que não o dono) que a possa ativar, e retorna o objeto tendo em conta todas estas
condições (É de notar que a ordem pela qual se faz a verificacao se está no ar ou se ativaMina é indiferente,
pois ambas são executadas de qualquer maneira , apenas temos de trocar o output).  --}
        _ -> error "impossivel"                
    | otherwise = Left ob
                    where proxPos = movePosicao dir pos
                          dim = dimensaoMatriz mapa
                          moveMina = movePosicao Sul pos
                          novaLista = removeDaLista lme n
avancaObjeto estado@Estado{objetosEstado = lob , minhocasEstado = lme ,mapaEstado = mapa} _ 
    ob@Disparo{direcaoDisparo=dir,posicaoDisparo=pos,tipoDisparo=arma,tempoDisparo=Just k,donoDisparo=n}
    | validaEstado estado = case arma of
                            Dinamite-> if k==0 then Right(explode pos 1 3 7)
                                       else if ePosicaoValida posNova dim then
                                                if estaEmParabola && testaBarril posNova lob && not(eTerrenoOpaco (encontraPosicaoMatriz1 posNova mapa))
                                                    && testaMinhoca posNova lme
                                                        then Left Disparo{direcaoDisparo=dirNova
                                                                        ,posicaoDisparo=posNova
                                                                        ,tipoDisparo=arma
                                                                        ,tempoDisparo=Just (k-1)
                                                                        ,donoDisparo=n}
                                                else    if estaNoAr mapa pos && testaBarril proxPos lob && testaMinhoca proxPos lme
                                                            then Left Disparo{direcaoDisparo=Norte
                                                                            ,posicaoDisparo=proxPos
                                                                            ,tipoDisparo=arma
                                                                            ,tempoDisparo=Just (k-1)
                                                                            ,donoDisparo=n}
                                                         else Left Disparo{direcaoDisparo=Norte
                                                                            ,posicaoDisparo=pos
                                                                            ,tipoDisparo=arma
                                                                            ,tempoDisparo=Just (k-1)
                                                                            ,donoDisparo=n}
                                            else Right []
{--Para o caso da dinamite , primeiro verificamos se ela está na iminência de explodir , se isso se verificar retorna a lista das posicoes afetadas
com os respetivos danos ,se não, ela testa se a posicao para onde a dinamite quer ir é valida (se nao for indica que nao haverá danos causados).
Depois disso verifica se a dinamite ainda está a efetuar um movimento do tipo parabola e , se este for o caso , e se a proxima posição deste 
movimento for livre,a dinamite desloca se para esse mesmo local , se isso não se verificar , a função testa se a posição abaixo da dinamite é livre.
Se a nova posição for livre,então a dinamite desce uma unidade e fica nessa posição , avançando no tempo , caso isso não se verifique,
a minha continua na mesma posição e avança no tempo(isto acontece pois indica nos que a dinamite encontra se numa condição em que apenas pode permanecer 
no sitio onde está).--}
                            Mina->  if k==0 then Right(explode pos 1 1 3)
                                     else   if ePosicaoValida proxPos dim then
                                                if estaNoAr mapa pos && testaBarril proxPos lob && testaMinhoca proxPos lme
                                                     then Left Disparo{direcaoDisparo= Norte
                                                                      ,posicaoDisparo=proxPos
                                                                      ,tipoDisparo=arma
                                                                      ,tempoDisparo=Just (k-1)
                                                                      ,donoDisparo=n}
                                                else Left Disparo{direcaoDisparo=Norte
                                                                  ,posicaoDisparo=pos
                                                                  ,tipoDisparo=arma
                                                                  ,tempoDisparo=Just (k-1)
                                                                  ,donoDisparo=n}
                                            else Right []
                            _ -> error "impossivel"                 
    | otherwise = Left ob
                where (posNova,dirNova) = roda45(pos,dir)
                      proxPos = movePosicao Sul pos
                      dim = dimensaoMatriz mapa
                      estaEmParabola = dir /= Norte && dir /= Sul
avancaObjeto estado@Estado{objetosEstado = lob, minhocasEstado = _ ,mapaEstado = mapa} _
    ob@Barril {posicaoBarril=(i,j),explodeBarril = bool}
    | validaEstado estado = if bool then Right (explode (i,j) 1 2 5)
                            else if estaNoAr mapa (i,j) && testaBarril (i+1,j) lob 
                                    then Left Barril{posicaoBarril=(i,j),explodeBarril=True}
                                 else Left ob 
    | otherwise = Left ob
---------------------------------------------------------------------------------------------------
-- | Para uma lista de posições afetadas por uma explosão, recebe um estado e calcula o novo estado em que esses danos são aplicados.
aplicaDanos :: Danos -> Estado -> Estado
aplicaDanos [] estado = estado
aplicaDanos listaDanos Estado{objetosEstado=lOb,minhocasEstado = lme,mapaEstado = mapa}
    = Estado{objetosEstado = aplicaObjetos novaLista lOb , minhocasEstado = aplicaMinhocas novaLista lme
            , mapaEstado = aplicaMapa novaLista mapa}
        where novaLista = filter (\(pos,_) -> ePosicaoValida pos dim) listaDanos
              dim = dimensaoMatriz mapa
aplicaObjetos :: Danos -> [Objeto] -> [Objeto]
aplicaObjetos _ [] = []
aplicaObjetos [] l = l
aplicaObjetos lista (x:xs)
    = funcAux lista x:aplicaObjetos lista xs
        where funcAux :: Danos -> Objeto -> Objeto
              funcAux [] ob = ob
              funcAux ((pos,_):t) ob@Barril{posicaoBarril=pos1,explodeBarril = _}
                | pos == pos1 = Barril{posicaoBarril=pos1,explodeBarril=True}
                | otherwise = funcAux t ob
              funcAux ((pos,_):t) ob@Disparo{direcaoDisparo=dir,posicaoDisparo=pos1,tipoDisparo=arma,
                                                tempoDisparo=_,donoDisparo=n}
                | pos == pos1 = case arma of 
                                Bazuca -> ob
                                _ -> Disparo{direcaoDisparo=dir,posicaoDisparo=pos1,tipoDisparo=arma,
                                                tempoDisparo=Just 0,donoDisparo=n}
                | otherwise = funcAux t ob
funcaocv :: Int -> Int -> VidaMinhoca
funcaocv vida dano 
 | vida - dano < 0  = Morta
 | otherwise  = Viva danoaplicado
 where danoaplicado = vida - dano
aplicaMinhocas :: Danos -> [Minhoca] -> [Minhoca]
aplicaMinhocas _ [] = []
aplicaMinhocas [] l = l
aplicaMinhocas danos (morta@Minhoca{vidaMinhoca = Morta ,posicaoMinhoca = _ 
                                        ,jetpackMinhoca = _,escavadoraMinhoca =_,dinamiteMinhoca =_
                                        ,minaMinhoca = _,bazucaMinhoca = _}:ms) = morta:aplicaMinhocas danos ms
aplicaMinhocas danos (via@Minhoca{vidaMinhoca = Viva k  ,posicaoMinhoca = Just pos 
                                        ,jetpackMinhoca = m1,escavadoraMinhoca =m2,dinamiteMinhoca =m3 
                                        ,minaMinhoca = m4,bazucaMinhoca = m5}:ms)
 = fAuxiliar danos via : aplicaMinhocas danos ms
    where fAuxiliar :: Danos -> Minhoca -> Minhoca
          fAuxiliar [] m = m
          fAuxiliar (d:ds) m
           | pos == fst d = Minhoca{vidaMinhoca = funcaocv k (snd d) ,posicaoMinhoca = Just pos 
                                        ,jetpackMinhoca = m1,escavadoraMinhoca =m2,dinamiteMinhoca =m3 
                                        ,minaMinhoca = m4,bazucaMinhoca = m5}
           | otherwise = fAuxiliar ds m
           
                               

aplicaMinhocas _ _ = error "wow, impossivel"

                                        
                                        

aplicaMapa :: Danos -> Mapa -> Mapa
aplicaMapa [] mapa = mapa
aplicaMapa ((pos,_):xs) mapa 
    = aplicaMapa xs (destroiPosicao pos mapa)
