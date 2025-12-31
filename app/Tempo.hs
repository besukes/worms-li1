{-# OPTIONS_GHC -Wno-unused-matches #-}
{-# OPTIONS_GHC -Wno-incomplete-patterns #-}
{-|
Module      : Tempo
Description : Alterar o estado consoante a passagem do tempo.



Neste módulo pretendemos avançar um estado no tempo.
Temos em conta uma série de fatores ,como a tela em que o utilizador se situa (só é relevante a passagem do tempo nas telas de Jogo como "PVP" , "Bots" e Teams)
e , também o próprio estado atual , pois se estiver a decorrer um jogo e este mesmo acabar , é preciso acompanhar o utilizador à tela final do jogo , onde indica as estatísticas dos jogadores,
e quem ganhou o jogo.
Utilizamos um gênero de contador logo no começo de modo a criar uma ilusão do jogo ser jogado de quadricula para quadricula,
e não algo instantâneo.

--}

module Tempo where

import Worms
import Tarefa3Nova (avancaEstado,Danos,avancaObjeto,Dano)
import Tarefa2Nova
import Tarefa4Nova (jogadaTatica,funcaoDevolveDanosFinaisC,temMunicaoMinhocas)
import Auxiliares
import Labs2025_1
-- | Tempo em segundos.
type Segundos = Float


-- | Função que avança o tempo no estado do jogo no Gloss.
reageTempo :: Segundos -> Worms -> Worms
reageTempo n it@Worms{tela=Bots,estadoWorms = estado@Estado{mapaEstado= m}} 
    = let t = tempo it + n
          w = it{estadoWorms = estado{mapaEstado=atualizaMapaComExplosao m (procuraTerrenos m Explosao)}}
      in if t >= 0.5 then avancaBot w {tempo = 0}else it {tempo = t}
reageTempo n it@Worms{tela=PVP,estadoWorms = estado@Estado{mapaEstado= m}} 
    = let t = tempo it + n
          w = it{estadoWorms = estado{mapaEstado=atualizaMapaComExplosao m (procuraTerrenos m Explosao)}}
      in if t >= 0.5 then aplicaAvanca w {tempo = 0}else it {tempo = t}
reageTempo n it@Worms{tela=Tteams,estadoWorms = estado@Estado{mapaEstado= m,minhocasEstado=l}} 
    =  let t = tempo it + n
           w = it{estadoWorms = estado{mapaEstado=atualizaMapaComExplosao m (procuraTerrenos m Explosao)}}
       in if t >= 0.5 then aplicaAvanca w {tempo = 0}else it {tempo = t}
reageTempo n it = it


-- |
-- -> Função que dado um mapa e uma lista de posições atualiza todas essas mesmas posições para "Ar"
-- -> Serve para , após acontecer a explosão e esta aparecer no mapa , retornar o mapa ao normal e retirar as posições de explosão do mesmo
atualizaMapaComExplosao :: MapaJogo -> [Posicao] -> MapaJogo
atualizaMapaComExplosao = foldl (\ mapa h -> atualizaPosicaoMatriz1 h Ar mapa)
 -- |

{- |Esta função primeiro verifica qual é a minhoca que está a jogar , se for a minhoca 0 , então é um player a controla la, pelo
que pode ser feita a 'aplicaAvanca' , visto que os critérios são os mesmos , se a minhoca 0 estiver viva então acaba o jogo.

==__Avanca O Bot__:

Se não estiver viva a minhoca 0 ou as minhocas BOT não tiverem munições então o jogo acaba, se existirem minhocas vivas 
e a minhoca 0 estiver morta , então a minhoca 0 perdeu e por isso atualizamos os pontos dela para "-1000" , pois o objetivo dela
seria eleminar todos os BOTS e fazer uma melhor pontuação que eles , simultaneamente.
Se o bot atual estiver morto passa para o próximo jogador , se não estiver , então verificamos o turno atual da minhoca

-> Se a minhoca estiver no seu último turno(3) então executa a jogada que a tarefa4 considera a melhor, e atualiza os parâmetros do worms,
alterando o jogador para o próximo da ordem ,alterando o turno para 2,o gif minhoca para 0 ,reseta a lista de jogadas para lista vazia
e altera o estado,os pontos de cada jogador , verifica se uma nuke foi usada e altera tudo oque tem haver com o drop.

-> O estado é alterado no sentido de efetuar a jogada que o bot decidiu melhor e adicionando um drop caso o temporizador tenha atingido os 80, alterando as
armas que o supply drop tem dentro , a posição em que este vai aparecer da próxima vez , e voltando com o temporizador para 0

-}
avancaBot :: Worms -> Worms
avancaBot w@Worms {jogador = 0,pontosEquipa=u,estadoWorms=Estado{minhocasEstado=lMe}} 
    | not $ estaViva $ encontraIndiceLista1 0 lMe = 
        if existemMinhocasVivas (removeDaLista lMe 0) then 
            w{tela=FimJogo,pontosEquipa= atualizaIndiceLista 0 (-1000) u}
        else w{tela=FimJogo}
    | otherwise = aplicaAvanca w
avancaBot w@Worms{estadoWorms = estado@Estado{minhocasEstado=lMe},jogador = n ,turno=tur,gifMinhoca=gif,
    minhocaJ = mi,nukeUsada=(nDetonada,detonador),pontosEquipa=u}
        | not(estaViva (encontraIndiceLista1 0 lMe )) || not(temMunicaoMinhocas lMe)
            = if existemMinhocasVivas (removeDaLista lMe 0) then 
                w{tela=FimJogo,pontosEquipa= atualizaIndiceLista 0 (-1000) u}
            else w{tela=FimJogo}
        | vidaMinhoca mi == Morta = 
            w{estadoWorms = avancaEstado estado,jogador = novoJogador,turno=2, jogadasNoTurno = [],
                gifMinhoca=0,supplyDrop= novaPos,randomN = novaChave,
                armaDrop = novaArma,minhocaJ = encontraIndiceLista1 novoJogador (minhocasEstado novoEstado)}
        | tur == 0 = w {estadoWorms = novoEstado,jogador = novoJogador,turno=2, jogadasNoTurno = [],
                        listaDanos= listaDanosCausados,gifMinhoca=0,supplyDrop= novaPos,randomN = novaChave,
                        armaDrop = novaArma,minhocaJ = encontraIndiceLista1 novoJogador (minhocasEstado novoEstado),
                        pontosEquipa = novosPontos,
                        nukeUsada=(nukeDetonada,op)}
        | otherwise = w {estadoWorms = novoEstado,turno=tur-1,jogadasNoTurno = jogada,
                        listaDanos = listaDanosCausados,gifMinhoca=sprite,randomN = novaChave,
                        minhocaJ = encontraIndiceLista1 n (minhocasEstado novoEstado),
                        supplyDrop = novaPos, armaDrop =novaArma,pontosEquipa = novosPontos,
                        nukeUsada=(nukeDetonada,op)}
    where (novoEstado,novaPos,novaChave,novaArma,jogada,listaDanosCausados,danosDisparo) 
            = atualizaEstado w
          novoJogador = if n+1==length lMe then 0 else n+1
          sprite = if gif == 0 then 1 else 0
          novosPontos = atualizaPontos w danosDisparo
          verificaDanos = foldr ((||).(\(_,d) -> d>=1000)) False danosDisparo
          (nukeDetonada,op) = if nDetonada then (nDetonada,detonador) 
                else (verificaDanos, if verificaDanos then n else detonador)


-- | Função que avança o estado tendo em conta jogadas realizadas pelo utilizador. 
--É semelhante à função '0avancaBot' , sendo apenas diferentes no sentido em que esta função apenas recebe inputs do utilizador e ,
--portanto , se o utilizador não realizar uma jogada , então o estado vai avançar mas o turno continua o mesmo , de modo a criar um tempo
--onde o utilizador pode criar uma estratégia e tentar aplica la. 
--
-- ==__Tela Teams__:
--Se o jogador estiver na tela teams , o jogo vai avançar de modo parecido ao PVP , mudando apenas o facto de que agora o jogo acaba se uma equipa inteira estiver morta,
--o que gera uma dinâmica totalmente nova , pois é preciso criar estratégias de modo a tentar destruir o máximo de terrenos possíveis ,
--mas também é necessário ter em atenção a vida das minhocas adversárias pois , se estiverem a ganhar em pontos , podem apenas destruirem se
--e ganhar o jogo . 
aplicaAvanca :: Worms -> Worms
aplicaAvanca worms@Worms {tela=tl,estadoWorms = Estado{minhocasEstado=lMe} ,
    jogador = n,turno=tur,jogadasNoTurno = lJogadas,gifMinhoca=gif,nukeUsada=(nDetonada,detonador)}
    | tl==Tteams && equipasVivas lMe = worms{tela=FimJogo,numeroMinhocas=4}
    | not(existemMinhocasVivas lMe) = worms{tela=FimJogo}
-------------------------------------------------------------------------------------------------------------------
    | tur == 0 = worms {estadoWorms = novoEstado,jogador = novoJogador ,turno=alteraTurno,jogadasNoTurno = [],
                  listaDanos= listaDanosCausados,gifMinhoca=sprite, 
                  minhocaJ = encontraIndiceLista1 novoJogador (minhocasEstado novoEstado),
                  supplyDrop=novoIndice,randomN = novaChave,armaDrop = novaArma,pontosEquipa=novosPontos,
                  nukeUsada=(nukeDetonada,op)} 
------------------------------------------------------------------------------------------------------------------- 
    | otherwise = worms {estadoWorms = novoEstado ,turno=novoTurno,jogadasNoTurno = jogada,
                        listaDanos = listaDanosCausados,gifMinhoca=sprite,
                        minhocaJ = encontraIndiceLista1 n (minhocasEstado novoEstado),
                        supplyDrop =novoIndice,randomN = novaChave,armaDrop = novaArma,pontosEquipa=novosPontos,
                        nukeUsada=(nukeDetonada,op)}
-------------------------------------------------------------------------------------------------------------------
          where (novoEstado,novoIndice,novaChave,novaArma,jogada,listaDanosCausados,danosDisparo) 
                    = atualizaEstado worms
                novoJogador | listaVazia = n
                            | otherwise = if n+1==length lMe then 0 else n+1
                novoTurno = if listaVazia then tur else tur-1
                sprite = if listaVazia && gif==0 then 1 else 0
                alteraTurno = if listaVazia then tur else 2
                listaVazia = null lJogadas
                novosPontos = atualizaPontos worms danosDisparo
                verificaDanos = foldr ((||).(\(_,d) -> d>=1000)) False danosDisparo
                (nukeDetonada,op) = if nDetonada then (nDetonada,detonador) 
                else (verificaDanos, if verificaDanos then n else detonador)

-- | Esta função serve unicamente para avançar o estado,mudar no worms tudo a respeito do supply Drop , caso este
-- tenha sido colocado neste momento no mapa , atualizar a lista de jogadas , atualizar a lista de danos para posteriormente desenhar
-- os danos causados por esta jogada no mapa , e avançar o estado gerado pela nova jogada até ao final , só com o objeto criado nesta jogada
-- (se um objeto tiver sido criado obviamente), de modo a atualizar os pontos de um dado jogador/equipa (pois assim temos
-- melhor noção dos danos realmente causados pelo jogador , e não dependemos do sistema de turnos que , por vezes , 
-- pode ser "enganador")
--
-- == __Primeira Situação__:
-- Para atualizarmos o estado é rápido perceber que , se a nossa lista de jogadas for vazia , depende da tela e do numero de jogador
-- para podermos tomar decisões , pois o BOT não cria eventos e , portanto , não adiciona inicialmente uma jogada.
-- É importante então , verificar isso e , caso esse seja o caso , então apenas avançamos o estado e vemos se o Supply Drop
-- está pronto a ser deixado no mapa, e também verificamos se os objetos do estado causam destruição. 
--
-- == __Segunda Situação__:
-- Neste caso já sabemos que existem jogadas a serem efetuadas , portanto apenas testamos se o drop irá cair ou não. 
-- Se sim então adicionamos o drop ao estado e avançamo-lo. 
--
-- -> É importante perceber que esta função funciona tanto para quando o Bot está a jogar , como o player e , portanto
-- há condições que têm de ser consideradas como qual o player que está a jogar, de modo a retornar todos os paramêtros acima mencionados
-- de forma inequívoca.
atualizaEstado :: Worms -> (EstadoJogo,Int,Int,Int,[Jogadas],Danos,Danos)
atualizaEstado w@Worms{estadoWorms=estado@Estado{mapaEstado=m,objetosEstado=o,minhocasEstado=lMe},
    jogador=n,armaDrop=aD,randomN=i,supplyDrop=indice,tela=te,jogadasNoTurno=l}
---------------------------------------------------------------------------------------------------
    | null l && (te/=Bots || n==0) = 
        if boolC && testaDrop posDrop o then 
            (adicionaObjeto (Drop {posicaoDrop=posDrop,armaDrop1= arma1,armaDrop2=arma2,
                municaoDrop1=mun1,municaoDrop2=mun2,explodeDrop=False}) novoEstado
            ,novoIndice,chave,aD,[],listaDanosCausados,danosDisparo)
        else (novoEstado,novoIndice,chave,aD,[],listaDanosCausados,danosDisparo)
----------------------------------------------------------------------------------------------------
    | boolC && testaDrop posDrop o = 
            (adicionaObjeto (Drop {posicaoDrop=posDrop,armaDrop1= arma1,armaDrop2=arma2,
                municaoDrop1=mun1,municaoDrop2=mun2,explodeDrop=False}) efetuarJogada
            ,novoIndice,chave,novaArma,novaLista,listaDanosCausados,danosDisparo)
------------------------------------------------------------------------------------------------------
    | otherwise = (efetuarJogada,novoIndice,chave,aD,novaLista,listaDanosCausados,danosDisparo)
            where   efetuarJogada = if jogadaJetpack jogada then efetuaJogada n jogada estado
                                    else efetuaJogada n jogada novoEstado
                    novoEstado = atualizaMapaExplosao listaDanosCausados (avancaEstado estado)
                    ticks = if not(estaViva (encontraIndiceLista1 0 lMe)) then 10
                            else 0
                    (_,jogada) = if te==Bots && n/=0 then 
                                    jogadaTatica ticks novoEstado1
                                 else (n,head l)
                    novoEstado1 = Estado{mapaEstado=atualizaMapa (removeDaLista lMe n) m,objetosEstado=[],
                                minhocasEstado= [encontraIndiceLista1 n lMe]}
                    listaDanosCausados = 
                        juntaListaDanos (map (\c -> case avancaObjeto estado 0 c of 
                                                        Right danos' -> danos'
                                                        _-> []) o)
                    danosDisparo = if (null l && (te/=Bots || n==0)) || not(minhocaTemDisparo (pegaArma jogada) n o) 
                            || not(estaViva (encontraIndiceLista1 n lMe)) then [] 
                        else let estadoDanos=efetuaJogada n jogada estado{objetosEstado=[]}
                             in juntaListaDanos (map (\c -> funcaoDevolveDanosFinaisC (Left c) estadoDanos 0) 
                                                (objetosEstado estadoDanos)
                                                )
                    (arma1,mun1) = procuraArma aD 
                    (arma2,mun2) = procuraArma (if aD+1 == 8 then 0 else aD+1) 
                    novoIndice = if boolC then indice+1 else indice
                    posDrop = encontraIndiceLista1 novoIndice posLivres
                    posLivres = sortMaisAlta $ filter(\c -> ePosicaoEstadoLivre c estado 
                        && ePosicaoEstadoLivre (movePosicao Sul c) estado) (procuraTerrenos m Ar)
                    boolC = i==80
                    chave = if i>=80 then 0 else i+1
                    novaArma = if aD+1 == 8 then 0 else aD+1
                    novaLista | te==Bots && n/=0 = [jogada]
                              | otherwise = if null l then [] else tail l
                    pegaArma :: Jogadas -> TipoArma
                    pegaArma (Move _) = Bazuca
                    pegaArma (Dispara arma4 _) = arma4
              

-- |
-- -> Cada Arma tem um Int associado definidos por nós e , portanto , esta função pega num int e faz um case of desse int
-- -> Associando-o a uma arma e retornando essa mesma arma e a Munição que pode ter no drop dessa tal arma    
procuraArma :: Int -> (TipoArma,Int)
procuraArma n = case n of 
                    0 -> (Bazuca,4)
                    1 -> (Escavadora,10)
                    2 -> (Dinamite,5)
                    3 -> (Nuke,1)
                    4 -> (Jetpack,10)
                    5 -> (Laser,2)
                    6 -> (Pocao,2)
                    _ -> (Mina,2)
-- |

-- |
-- -> Função que dado um Worms e uma lista de danos vai atualizar a lista de pontos desse worms com essa lista de danos,
-- -> tendo em conta o jogador atual , atualiza esse mesmo índice. 
-- Nota:: esta lista não vem filtrada , pelo que é necessário filtra-la pelas posições que são válidas , de modo a não fazer o "encontraPosicaoMatriz1" com uma posição inválida
atualizaPontos :: Worms -> Danos -> [Pontos]
atualizaPontos Worms{pontosEquipa=l} [] = l
atualizaPontos Worms{modojogo=Teams,pontosEquipa=l,jogador=n,estadoWorms=e} lDanos 
    = atualizaIndiceLista j novaLista l
        where novaLista = encontraIndiceLista1 j l + danosParaPontos lDanos1 e
              j = mod n 2
              lDanos1 = filter (\(h,_) -> ePosicaoValida h (dimensaoMatriz (mapaEstado e))) lDanos
atualizaPontos Worms{pontosEquipa=l,jogador=n,estadoWorms=e} lDanos
    = let novaLista= encontraIndiceLista1 n l 
            + danosParaPontos (filter (\(h,_) -> ePosicaoValida h (dimensaoMatriz (mapaEstado e))) lDanos) e
      in atualizaIndiceLista n novaLista l
-- |

-- |
-- -> Função que dado uma lista de danos associa esses danos a um Int , ou seja , tendo em conta os terrenos em que os danos ocorreram , associa uma pontuação feita por essa explosão
danosParaPontos :: Danos -> EstadoJogo -> Pontos
danosParaPontos [] e = 0
danosParaPontos (h@(pos,d):t) e@Estado{mapaEstado=m,minhocasEstado=lMe}
    = let danosTerreno = if posAfetada==Terra || posAfetada== Neve then 10 
                         else if posAfetada == Musgo then 20 else 0
          danosMinhoca = if testaMinhoca pos lMe then 0 else danosCausados h lMe
      in danosTerreno + danosMinhoca + danosParaPontos t e
            where posAfetada = encontraPosicaoMatriz1 pos m 
-- |

-- |
-- -> Função que dado um Par (Posicao,Dano) , procura se uma minhoca se encontra nessa posição e , se isso se verificar , então devolve os danos causados a essa minhoca
danosCausados :: (Posicao,Dano) -> [Minhocas] -> Pontos
danosCausados d [] = 0
danosCausados (pos,d) (Minhoca{vidaMinhoca=Viva k,posicaoMinhoca=Just p}:t) 
    | pos==p = if k-d <0 then k else d
    | otherwise = 0
danosCausados d (_:t) = danosCausados d t
-- |

-- |
-- -> De modo a não deixar o bot fazer jogadas inválidas , esta função torna todas as minhocas do estado ,que não seja a minhoca do BOT com que está a jogar , em pedra 
atualizaMapa :: [Minhocas] -> MapaJogo -> MapaJogo
atualizaMapa [] m = m
atualizaMapa (Minhoca{posicaoMinhoca=Nothing}:t) m = atualizaMapa t m
atualizaMapa (Minhoca{posicaoMinhoca=Just pos}:t) m 
    | ePosicaoValida pos (dimensaoMatriz m) = atualizaMapa t $ atualizaPosicaoMatriz1 pos Pedra m
    | otherwise = atualizaMapa t m
-- |

-- |
-- -> Verifica se a jogada considerada é de jetpack ou não , serve para consultar se nessa jogada se deve ou não fazer a avancaEstado , pois , se a jogada for de jetpack e avançarmos o estado , então estariamos efetivamente a anular a jogada
jogadaJetpack :: Jogadas -> Bool
jogadaJetpack (Dispara Jetpack _) = True
jogadaJetpack _ = False
-- |

-- |
-- -> Um foldr de uma lista de danos com a @juntaDanos@ começando na lista vazia
-- -> Serve para tornar uma [Danos] em Danos (lista de posições dano)
juntaListaDanos :: [Danos] -> Danos
juntaListaDanos = foldr juntaDanos [] 
-- |

{- Função que pega em duas listas de posição dano e retorna uma lista de posições dano
O objetivo é unir essas duas listas.
== __Como Funciona__:
De modo a realizar esta junção , a função volta a executar se a si mesma mas desta vez colocando danos1 à cabeça
e utilizando t e novaLista como os seus parâmetros , sendo (danos1,novaLista) o output da função @juntaAux@
-}
juntaDanos :: Danos -> Danos -> Danos
juntaDanos [] l = l
juntaDanos (h:t) l = let (danos1,novaLista) = juntaAux h l []
                     in danos1 : juntaDanos t novaLista
{-Função que dado um par (Posicao,Dano) e  duaslista de pares posição dano , pega em todos 
os pares da primeira lista de (posição,dano), tais que a posição corresponde à posição do primeiro input,e
soma lhes os danos associados , retornando assim um par onde a primeira componente é uma posição e a soma de todos 
os danos causados nessa posição associados à lista acima referida , e a segunda componente seria o "resto dessa lista",
i.e, os pares posição dano tais que a posição è diferente da do primeiro input.
Podemos portanto inferir que , efetivamente , esta função faz a junção de um dado par com uma lista,como foi referido na
@juntaDanos@.  -}
juntaAux :: (Posicao,Dano) -> Danos  -> Danos -> ((Posicao,Dano),Danos)
juntaAux (pos,danos) [] l = ((pos,danos),l)
juntaAux (pos,danos) ((p1,d1):t) l | pos==p1 = juntaAux (pos,danos+d1) t l
                                   | otherwise= juntaAux (pos,danos) t ((p1,d1):l)

-- |
-- -> Retorna o mesmo Estado mas aplicando Explosao a um mapa dado uma lista de danos com a função @mapaExplosao@
atualizaMapaExplosao :: Danos -> EstadoJogo -> EstadoJogo
atualizaMapaExplosao l Estado{mapaEstado=m,objetosEstado=ob,minhocasEstado=mE}
    = Estado{minhocasEstado=mE,objetosEstado=ob,mapaEstado = mapaExplosao l m}
-- |

-- |
-- -> Dado uma lista de danos e um mapa atualiza todas as posições Ar onde foi causado danos para Explosao
mapaExplosao :: Danos -> MapaJogo -> MapaJogo
mapaExplosao [] m = m
mapaExplosao ((pos,danos):t) m 
    = let novoMapa = if ePosicaoValida pos (dimensaoMatriz m) && (sitioExplosao == Ar || danos>=1000)
                        then atualizaPosicaoMatriz1 pos Explosao m
                     else m
      in mapaExplosao t novoMapa
                where sitioExplosao = encontraPosicaoMatriz1 pos m
-- |

-- |
-- -> Dado uma lista de pontos vai percorrendo essa mesma até chegar ao final e retornar o vencedor
vencedorJogo :: [Pontos] -> Int -> Int -> Int
vencedorJogo [] _ m = m
vencedorJogo [x] _ m = m
vencedorJogo (h:u:t) i m | u>=h = vencedorJogo (u:t) (i+1) (i+1)
                         | otherwise = vencedorJogo (h:t) (i+1) m
-- |

-- |
-- -> Verifica se estão ambas as equipasVivas , se estiverem retorna false
equipasVivas :: [Minhocas] -> Bool
equipasVivas l = ( ( estaViva (encontraIndiceLista1 0 l) || estaViva(encontraIndiceLista1 2 l) )
                                            && 
                    not( estaViva (encontraIndiceLista1 1 l) || estaViva (encontraIndiceLista1 3 l) )
                 )                          || 
                ( ( estaViva (encontraIndiceLista1 1 l) || estaViva(encontraIndiceLista1 3 l) )
                                            && 
                 not(estaViva (encontraIndiceLista1 0 l) || estaViva (encontraIndiceLista1 2 l))
                )
                || (not(estaViva (encontraIndiceLista1 0 l)) && not(estaViva(encontraIndiceLista1 1 l)) 
                        && not(estaViva (encontraIndiceLista1 2 l)) 
                        && not(estaViva(encontraIndiceLista1 3 l))
                    )
-- |

-- |
-- -> Dado uma minhoca retorna True caso esta esteja viva(tem posição e não está morta)
estaViva :: Minhocas -> Bool
estaViva Minhoca{posicaoMinhoca=Nothing} = False
estaViva Minhoca{vidaMinhoca=Morta} = False
estaViva _ = True
-- |