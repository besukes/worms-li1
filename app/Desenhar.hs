
{-|
Module      : Desenhar
Description : Desenha o Jogo nas suas diferentes etapas



Neste módulo pretendemos desenhar todas as coisas que sejam preciso desenhar , Mapas , Minhocas , Terrenos , Botões , Textos ...
Este é o principal que controla o que aparece na tela do utilizador em cada etapa do jogo , dependendo do que o jogador esteja a fazer

--}
module Desenhar where

import Graphics.Gloss
import Worms
import Labs2025_1 (Jogadas(Dispara),EstadoJogo(mapaEstado, minhocasEstado, objetosEstado, Estado),Posicao,
    Dimensao,MapaJogo,Terrenos(..),
    Minhocas(Minhoca,vidaMinhoca,posicaoMinhoca,direcaoMinhoca, jetpackMinhoca, bazucaMinhoca, dinamiteMinhoca, pocaoMinhoca),
    Objetos(..),
    VidaMinhocas(Viva,Morta),TipoArma(..),movePosicao,Direcao(Sul,Nordeste,Este,Sudeste,Oeste,Noroeste,Sudoeste,Norte), minaMinhoca, escavadoraMinhoca, laserMinhoca, nuke)
import Tarefa0_geral ( dimensaoMatriz,encontraIndiceLista1,encontraPosicaoMatriz1,ePosicaoValida,encontraIndiceLista)
import Auxiliares(procuraTerrenos,ePosicaoEstadoLivre)
import Tarefa3Nova(Danos)
import Tempo(vencedorJogo)

-- | margemHUD | 
--
-- -> É um número que é usado na largura do HUD dentro do Jogo 
margemHUD :: Int -> Float
margemHUD resX = 300*scaleX -- base 1280x720
    where scaleX = fromIntegral resX/1280 
-- | linhas' |
--
-- -> Função usada na criação de linhas horizontais , usada para desenhar o mapa
linhas' :: Int -> Picture
linhas' x = Color black $ Line [(-((fromIntegral x - margemHUD x)/2), 0), 
                                ((fromIntegral x - margemHUD x)/2, 0)]
-- | colunas' |
--
-- -> Função usada na criação de linhas verticais , usadas para desenhar o mapa
colunas' :: Int -> Picture
colunas' y =  Color black $ Line [(0, fromIntegral y / 2), (0, -(fromIntegral y / 2))]



-- | desenha |
-- 
-- -> Função que controla a imagem que aparece no ecrâ dependendo da tela onde o utilizador se situa
desenha :: Worms -> Picture
desenha ws@(Worms {tela = telaAtual}) = case telaAtual of
    MenuInicial -> desenhaMenuInicial ws
    MenuJogo -> desenhaMenuJogo ws
    MenuControlos -> desenhaMenuControlos ws
    MenuCreditos -> desenhaMenuCreditos ws
    FimJogo -> desenhaFimJogo ws
    _ -> desenhaJogo ws
-- | desenhaJogo |
--
-- _> Função que desenha o Ecrâ do Jogo base para os 'EstadoTela's : 'PVP' , 'Bots' e 'Tteams'
desenhaJogo :: Worms -> Picture
desenhaJogo w@Worms{estadoWorms = Estado{mapaEstado = mapa, minhocasEstado= _, 
               objetosEstado = _}, tela = te, resolucao = InWindow _ (x,y) _ , imagens = l,jogador=n,
               tipoJogada = armaEscolhida , minhocaJ = Minhoca{vidaMinhoca=vidaMinhoca, posicaoMinhoca=_ , bazucaMinhoca= bazuca
               , dinamiteMinhoca=dinamite, minaMinhoca=mina,jetpackMinhoca=jetpack, escavadoraMinhoca=escavadora, laserMinhoca=laser,
               pocaoMinhoca=pocao,nuke=nuke}, posrato= (mx,my), selecaoDesenhar = desenho,pontosEquipa=pontos,
               numeroMinhocas=num}
               
        = Pictures [desenhaHUD x (fromIntegral y), 
                    translate (-(margemHUD x/2)) 0 
                              (desenhaEstado (x,y) (posX,posY) w (distY,distX) ),
                -- desenha no HUD qual minhoca é que está no turno de jogar
                   if te /= DesenhaMapa then Pictures [
                        if te==Tteams then 
                        Pictures[translate (-posX-(200*escalaX)) (-(100*escalaY)-posY) $ Scale (0.20*escalaX) (0.20*escalaY) $ Color black $ Text 
                                    $ "Turno da Equipa "++ show (mod n 2) --turnodaEquipa
                                ,translate (-posX-(200*escalaX)) (-(450*escalaY)-posY) $ Scale (0.20*escalaX) (0.20*escalaY) $ Color black $ Text 
                                    $ "Pontos da equipa 1: "++ show (encontraIndiceLista1 0 pontos)
                                ,translate (-posX-(200*escalaX)) (-(500*escalaY)-posY) $ Scale (0.20*escalaX) (0.20*escalaY) $ Color black $ Text 
                                    $ "Pontos da equipa 2: "++ show (encontraIndiceLista1 1 pontos)]
                                else Pictures[translate (-posX-(200*escalaX)) (-(100*escalaY)-posY) $ Scale (0.20*escalaX) (0.20*escalaY) $ Color black $ Text 
                                        $ "Turno da Minhoca "++show n,
                                desenhaPontos 0 num pontos (-posX-(200*escalaX),-(450*escalaY)-posY) (escalaX,escalaY)
                                            ] --turnoJogador
                                ,translate (-posX-(200*escalaX)) (-(130*escalaY)-posY) $ Scale (0.15*escalaX) (0.15*escalaY) $ Color black $ Text 
                                  $ "Arma: " ++ case armaEscolhida of
                                        AndarJ -> "Andar"
                                        BazucaJ -> "Bazuca"
                                        DinamiteJ -> "Dinamite"
                                        MinaJ -> "Mina"
                                        JetpackJ -> "Jetpack"
                                        EscavadoraJ -> "Escavadora"
                                        LaserJ -> "Laser"
                                        PocaoCura -> "Pocao de Cura"
                                        NukeJ -> "Arma Destruidora de Mundos",
                                translate (-posX-(200*escalaX)) (-(160*escalaY)-posY) $ Scale (0.15*escalaX) (0.15*escalaY) $ Color black $ Text 
                                    $ "Vida: " ++ case vidaMinhoca of
                                                    Viva v -> show v
                                                    Morta -> "Morta"
                                , translate (-posX-(200*escalaX)) (-(190*escalaY)-posY) $ Scale (0.15*escalaX) (0.15*escalaY) $ Color black $ Text 
                                     "Municoes:"
                                , translate (-posX-(200*escalaX)) (-(250*escalaY)-posY) $ Scale (0.15*escalaX) (0.15*escalaY) $ Color black $ Text 
                                    $ "Bazuca: " ++ show bazuca ++
                                      " | Dinamite: " ++ show dinamite ++
                                      " | Mina: " ++ show mina
                                , translate (-posX-(200*escalaX)) (-(300*escalaY)-posY) $ Scale (0.15*escalaX) (0.15*escalaY) $ Color black $ Text 
                                    $ "Laser: " ++ show laser ++
                                      " | Nuke: " ++ show nuke ++
                                      " | Jetpack: " ++ show jetpack
                                , translate (-posX-(200*escalaX)) (-(350*escalaY)-posY) $ Scale (0.15*escalaX) (0.15*escalaY) $ Color black $ Text 
                                    $ "Escavadora: " ++ show escavadora ++
                                      " | Pocao de Vida: " ++ show pocao ,
                                      botaoImagem (scale escalaX escalaY (encontraIndiceLista1 26 l)) (880*escalaX,-(450*escalaY)) (mx,my) (160*escalaX) (132*escalaY)] 
                   else Pictures [translate (-posX-(200*escalaX)) (-(100*escalaY)-posY) $ Scale (0.20*escalaX) (0.20*escalaY) $ Color black $ Text 
                                  $ "Esta a desenhar com: "++ case desenho of 
                                                              Minhocas -> "Minhocas"
                                                              T terreno -> show terreno
                    , botaoImagem (scale escalaX escalaY (encontraIndiceLista1 26 l)) (880*escalaX,-(450*escalaY)) (mx,my) (160*escalaX) (132*escalaY)
                    , translate (-posX-(200*escalaX)) (-(160*escalaY)-posY) $ Scale (0.20*escalaX) (0.20*escalaY) $ Color black $ Text 
                                    $ "!!Para trocar entre Minhoca"
                    , translate (-posX-(200*escalaX)) (-(200*escalaY)-posY) $ Scale (0.20*escalaX) (0.20*escalaY) $ Color black $ Text 
                                    $ "e Terreno , pressione 1!!"
                    , translate (-posX-(200*escalaX)) (-(290*escalaY)-posY) $ Scale (0.20*escalaX) (0.20*escalaY) $ Color black $ Text 
                                    $ "!!Para trocar o tipo de "
                    , translate (-posX-(200*escalaX)) (-(330*escalaY)-posY) $ Scale (0.20*escalaX) (0.20*escalaY) $ Color black $ Text 
                                    $ "Terreno , pressione 2!!"
                    --------------
                    , translate (-posX-(200*escalaX)) (-(420*escalaY)-posY) $ Scale (0.20*escalaX) (0.20*escalaY) $ Color black $ Text 
                                    $ "!!Para remover uma minhoca "
                    , translate (-posX-(200*escalaX)) (-(460*escalaY)-posY) $ Scale (0.20*escalaX) (0.20*escalaY) $ Color black $ Text 
                                    $ "basta apenas clicar nela!!"
                    ----------------
                    , translate (-posX-(200*escalaX)) (-(550*escalaY)-posY) $ Scale (0.20*escalaX) (0.20*escalaY) $ Color black $ Text 
                                    $ "!!Se sair pode voltar a editar "
                    , translate (-posX-(200*escalaX)) (-(590*escalaY)-posY) $ Scale (0.20*escalaX) (0.20*escalaY) $ Color black $ Text 
                                    $ "o mapa , clicando nele "
                    , translate (-posX-(200*escalaX)) (-(630*escalaY)-posY) $ Scale (0.20*escalaX) (0.20*escalaY) $ Color black $ Text 
                                    $ "no menu jogo!! "
                     ] 
                   ]
    where posX :: Float
          posX = -((fromIntegral x - margemHUD x)/2)
          posY :: Float
          posY = -(fromIntegral y/2)
          distY :: Float
          distY = fromIntegral y / fromIntegral(u1+1)
          distX :: Float
          distX = (fromIntegral x - margemHUD x) / fromIntegral(u2+1)
          (u1,u2) = dimensaoMatriz mapa
          escalaX = fromIntegral x / 1920
          escalaY = fromIntegral y / 1080
desenhaJogo _ = Blank

-- | desenhaEstado | 
--
-- -> Função que desenha o mapa com recurso á 'desenhaEstado'' , 'desenhaLinhas' e 'desenhaColunas' , fazendo o mapa com as respectivas bordas e espaços entre 'Terrenos'
desenhaEstado :: (Int,Int) -> (Float,Float) -> Worms -> (Float,Float) -> Picture
desenhaEstado (resX,resY) (posX,posY) w@Worms{estadoWorms= Estado{mapaEstado=mapa}} (distY,distX)
    = Pictures [desenhaEstado' w (distY,distX) (linhas,colunas),
                desenhaLinhas resX posY [0..fromIntegral (linhas+1)] distY,
                desenhaColunas resY posX [0..fromIntegral (colunas+1)] distX
               ]
        where (linhas,colunas) = dimensaoMatriz mapa
-- | desenhaLinhas |
--
-- -> Função que usa 'linhas'' de forma recursiva para criar as várias linhas que definem o mapa do Jogo.
desenhaLinhas :: Int -> Float -> [Float] -> Float  -> Picture
desenhaLinhas x posInicial l dist
    = Pictures (map (\h -> translate 0 (posInicial + (h*dist)) (linhas' x)) l ) 
-- | desenhaColunas |
--
-- -> Função que usa 'colunas'' da mesma forma que 'desenhaLinhas' de forma a definir as colunas do mapa do Jogo
desenhaColunas :: Int-> Float -> [Float] -> Float  -> Picture
desenhaColunas y posInicial l dist
    = Pictures (map (\h -> translate (posInicial + (h*dist)) 0 (colunas' y)) l ) 

-- | desenhaEstado' | 
--
-- -> Função que usa 'desenhaMapa' , 'desenhaMinhocas' e 'desenhaObjetos'  de forma a desenhar todos os 'Terrenos' , 'Minhocas' e 'Objetos' que existem no mapa do Jogo
desenhaEstado' :: Worms -> (Float,Float) -> Dimensao -> Picture
desenhaEstado' w@Worms{estadoWorms= Estado{minhocasEstado=lMe,objetosEstado=lOb,mapaEstado=mapa},
                listaDanos=l1,imagens=l} dist dime
    = Pictures [desenhaMapa mapa dist dime l l1,
                desenhaMinhocas lMe 0 dist dime w, 
                desenhaObjetos lOb dist dime l
               ]
-- | nukePertence |
-- 
-- -> Função que verifica se :
--
-- == __1__:
--O jogador está com a arma 'nuke' na mão
--
-- == __2__:
--A 'nuke' existente no mapa , é de algum jogador , se sim , então desenha o jogador com um sprite diferente
nukePertence :: [Objetos] -> Int -> Int -> Bool
nukePertence [] i n = i==n
nukePertence (Disparo{tipoDisparo=Nuke,donoDisparo=n}:t) i k = i==n || nukePertence t i k
nukePertence (_:t) i k = nukePertence t i k
-- | encontraImagemMinhoca |
--
-- -> Função que verifica a 'Direcao', arma e 'Minhocas' , e retorna a imagem dessa mesma 'Minhocas' tendo em conta a arma e a 'Direcao' , criando a ilusão de uma minhoca a olhar para alguma direção
encontraImagemMinhoca :: Posicao -> Direcao -> Worms -> Int -> Picture
encontraImagemMinhoca pos dir Worms{estadoWorms=estado@Estado{objetosEstado=ob},gifMinhoca=gif,jogador=jogador
    ,imagens=l,tipoJogada=tipo,jogadasNoTurno=lj,tela=tl} i
    | ePosicaoEstadoLivre (movePosicao Sul pos) estado && null lj
        = if gif==1 && jogador==i then encontraIndiceLista1 41 l else encontraIndiceLista1 (27+inc) l
    | otherwise = 
        case tipo of
            BazucaJ -> if i==jogador then desenhaBazuca lj else encontraIndiceLista1 imagemAndar l
            NukeJ -> if nukePertence ob i jogador then
                        if gif==1 then 
                            encontraIndiceLista1 67 l
                        else encontraIndiceLista1 (57+inc) l 
                    else encontraIndiceLista1 imagemAndar l
            PocaoCura -> if i==jogador then 
                            case gif of 
                                0 -> if direcaoDir dir then encontraIndiceLista1 (43+inc) l
                                     else encontraIndiceLista1 (73+inc) l
                                _ -> if direcaoDir dir then encontraIndiceLista1 112 l
                                     else encontraIndiceLista1 113 l
                         else encontraIndiceLista1 imagemAndar l
            EscavadoraJ -> if i==jogador then
                            imagemEscavadora (direcaoDir dir)
                          else encontraIndiceLista1 imagemAndar l
            JetpackJ -> if ePosicaoEstadoLivre (movePosicao Sul pos) estado then
                            encontraIndiceLista1 (128+inc) l
                        else encontraIndiceLista1 imagemAndar l
            _ -> encontraIndiceLista1 imagemAndar l
        where imagemAndar = if direcaoDir dir then ngif else ngif1
              ngif = if gif==1 && i==jogador then 39 else 10+inc
              ngif1 = if gif==1 && i==jogador then 40 else 32+inc
              indiceBazuca d = if direcaoDir d then 10+inc else 32+inc
              direcaoDir :: Direcao -> Bool 
              direcaoDir k = k==Nordeste || k==Sudeste || k==Este
              desenhaBazuca :: [Jogadas] -> Picture
              desenhaBazuca ((Dispara Bazuca d):_) = 
                    Rotate (rotacaoImagem d (direcaoDir d)) $ Pictures 
                            [encontraIndiceLista1 (indiceBazuca d) l,
                            Rotate (rotacaoBazuca (direcaoDir d)) (encontraIndiceLista1 42 l)
                            ]
              desenhaBazuca _ = Pictures [encontraIndiceLista1 imagemAndar l,
                                    encontraIndiceLista1 y l]
              imagemEscavadora b | gif==1 = encontraIndiceLista1(118 + if b then 3 else 0) l
                                 | otherwise = if inc==4 then 
                                                if direcaoDir dir then encontraIndiceLista1 120 l
                                                else encontraIndiceLista1 119 l
                                        else encontraIndiceLista1 (52+inc+if b then 0 else 70) l

              y = if direcaoDir dir then 42 else 56
              inc = case tl of
                        Tteams -> mod i 2
                        _ -> i
-- | rotacaoBazuca |
-- 
-- -> Função criada para inverter a imagem da bazuca caso esteja a olhar para as direções contrárias ás 'Nordeste' , 'Sudeste' e 'Este'
rotacaoBazuca :: Bool -> Float
rotacaoBazuca bool | bool = 0
                   | otherwise= -180
-- | rotacaoImagem | 
--
-- -> Função criada para rodar a imagem dependendo da 'Direcao' do 'Disparo' da 'Minhocas'
rotacaoImagem :: Direcao -> Bool -> Float
rotacaoImagem d b = case d of
                    Este -> 0
                    Oeste -> 0
                    Nordeste -> -45
                    Noroeste -> 45
                    Norte -> if b then -90 else 90
                    Sul -> if b then 90 else -90
                    Sudeste -> 45
                    Sudoeste -> -45

-- | desenhaMinhocas |
--
-- -> Função responsável por desenhar ,as diferentes 'Minhocas' que existem num estado , no mapa do Jogo
desenhaMinhocas :: [Minhocas] -> Int -> (Float,Float) -> Dimensao -> Worms -> Picture
desenhaMinhocas (Minhoca{posicaoMinhoca=Just pos ,vidaMinhoca=Viva _,direcaoMinhoca=dir}:t) 
    n distancias dimensao w
        = Pictures [desenhaPosicao pos distancias dimensao imagemF,desenhaMinhocas t (n+1) distancias 
                    dimensao w]
            where imagemF = encontraImagemMinhoca pos dir w n
desenhaMinhocas (Minhoca{posicaoMinhoca=Just pos ,vidaMinhoca=Morta}:t) n distancias dimensao w@Worms{imagens=l}
    = Pictures [desenhaPosicao pos distancias dimensao imagem,desenhaMinhocas t (n+1) distancias dimensao 
                w]
        where imagem = encontraIndiceLista1 102 l
desenhaMinhocas (Minhoca{posicaoMinhoca=Nothing}:t) n dis d w
    = desenhaMinhocas t (n+1) dis d w
desenhaMinhocas _ _ _ _  _ = Blank
-- | calculaRotacao |
-- 
-- -> Função criada com o intuito de prever a rotação em graus dos diferentes tipos de 'Direcao' que uma 'Minhocas' ou 'Disparo' podem ter.
calculaRotacao :: Direcao -> Float
calculaRotacao Oeste = -180 --(-180)
calculaRotacao Norte = -90 --(-90)
calculaRotacao Sul = -270 --(-270)
calculaRotacao Este = 0 --(0)
calculaRotacao Nordeste = -45 --(-45)
calculaRotacao Sudeste = -315 --(-315)
calculaRotacao Noroeste = -135 --(-135)
calculaRotacao Sudoeste = -225 --(-225)
-- | calculaRotacaoDinamite |
--
-- -> Função designada para prever a rotação em graus de um 'Disparo' de 'Dinamite'
calculaRotacaoDinamite :: Direcao -> Float
calculaRotacaoDinamite Oeste = -90 --(-180)
calculaRotacaoDinamite Norte = 0 --(-90)
calculaRotacaoDinamite Sul = -180 --(-270)
calculaRotacaoDinamite Este = 90 --(0)
calculaRotacaoDinamite Nordeste = 45 --(-45)
calculaRotacaoDinamite Sudeste = 135 --(-315)
calculaRotacaoDinamite Noroeste = -45 --(-135)
calculaRotacaoDinamite Sudoeste = -135 --(-225)
-- | desenhaObjetos |
-- 
-- -> Função criada para desenhar no mapa do Jogo , os diferentes 'Objetos' de um estado existente
desenhaObjetos :: [Objetos] -> (Float,Float) -> Dimensao -> [Picture] -> Picture
desenhaObjetos (Barril{posicaoBarril=pos}:t) dist dime l = Pictures [desenhaPosicao pos dist dime (encontraIndiceLista1 9 l),desenhaObjetos t dist dime l]
desenhaObjetos (Disparo{posicaoDisparo = pos , tipoDisparo = Mina,tempoDisparo=u}:t) dist@(dy,dx) dime@(i,j) l 
    = Pictures [desenhaPosicao pos dist dime  (encontraIndiceLista1 8 l)
                ,desenhaPosicao pos dist dime p
                ,desenhaObjetos t dist dime l]
        where p =case u of
                 Just b -> translate (-(7*scaleX)) (-(20*scaleY)) (Color white $ Scale 0.25 0.25 $ Text $ show b)
                 _ -> Blank
              resX = dx*fromIntegral j
              resY = dy*fromIntegral i
              scaleX = resX/1280
              scaleY = resY/720
desenhaObjetos (Disparo{posicaoDisparo = pos , direcaoDisparo = dir , tipoDisparo = Bazuca}:t) dist dime l
    = Pictures [desenhaPosicao pos dist dime (Rotate (calculaRotacao dir) (encontraIndiceLista1 38 l))
                ,desenhaObjetos t dist dime l]
desenhaObjetos (Disparo{posicaoDisparo = pos , direcaoDisparo = dir , tipoDisparo = Dinamite,tempoDisparo=u}:t) 
    dist@(dy,dx) dime@(i,j) l
        = Pictures [desenhaPosicao pos dist dime (Rotate (calculaRotacaoDinamite dir) (encontraIndiceLista1 7 l))
                    ,desenhaPosicao pos dist dime p
                    ,desenhaObjetos t dist dime l]
    where p = case u of
                Just b -> translate (-(7*scaleX)) (-(20*scaleY)) (Color white $ Scale 0.25 0.25 $ Text $ show b)
                _ -> Blank
          resX = dx*fromIntegral j
          resY = dy*fromIntegral i
          scaleX = resX/1280
          scaleY = resY/720
desenhaObjetos (Disparo{posicaoDisparo = pos , direcaoDisparo = dir , tipoDisparo = Nuke,tempoDisparo=u}:t) 
    dist@(dy,dx) dime@(i,j) l 
        = Pictures[desenhaPosicao pos dist dime (Rotate (if dir == Norte then 180 else 0) 
                                                (encontraIndiceLista1 17 l))
                    ,desenhaPosicao pos dist dime p
                    ,desenhaObjetos t dist dime l] 
    where p = case u of
                Just b -> translate (-(7*scaleX)) (-(20*scaleY)) (Color white $ Scale 0.25 0.25 $ Text $ show b)
                _ -> Blank
          resX = dx*fromIntegral j
          resY = dy*fromIntegral i
          scaleX = resX/1280
          scaleY = resY/720
desenhaObjetos (Drop{posicaoDrop=pos}:t) dist dime l 
    = Pictures [desenhaPosicao pos dist dime (encontraIndiceLista1 66 l),desenhaObjetos t dist dime l]
desenhaObjetos _ _ _ _ = Blank
-- | desenhaMapa |
-- 
-- -> Função criada com o intuito de desenhar todos os 'Terrenos' de um estado existente no mapa do Jogo , usando como recurso a função 'desenhaTerrenos'
desenhaMapa :: MapaJogo -> (Float,Float) -> Dimensao -> [Picture] -> Danos -> Picture
desenhaMapa m dis dime l l1 = Pictures [desenhaTerrenos Ar m dis dime l l1, 
            desenhaTerrenos Agua m dis dime l l1,desenhaTerrenos Pedra m dis dime l l1, 
            desenhaTerrenos Terra m dis dime l l1,desenhaTerrenos Explosao m dis dime l l1,
            desenhaTerrenos Lava m dis dime l l1,desenhaTerrenos Musgo m dis dime l l1,
            desenhaTerrenos Neve m dis dime l l1]
-- | desenhaTerrenos| 
--
-- -> Função criada para desenhar um tipo de 'Terrenos' de um estado existente , no mapa do Jogo , usando como recurso (somente na 'Terra') a função 'desenhaTerras' e a 'desenhaPosicao'
desenhaTerrenos :: Terrenos -> MapaJogo -> (Float,Float) -> Dimensao -> [Picture] -> Danos -> Picture
desenhaTerrenos terreno mapa dist@(dy,dx) dime@(i,j) l lDanos
    = case terreno of
        Terra -> Pictures (map (\h -> desenhaTerras h mapa dist dime l) (procuraTerrenos mapa Terra))
        Explosao -> Pictures (map (\h -> desenhaPosicao h dist dime (encontraIndiceLista1 37 l)) (procuraTerrenos mapa Explosao)
            ++ map (\(pos,danos) -> desenhaPosicao pos dist dime 
                    (translate (-(25*scaleX)) (-(10*scaleY)) (Color black (Scale 0.25 0.25 (Text (show danos))) ) )
                    ) lDanos )
        t -> Pictures (map (\h -> desenhaPosicao h dist dime (encontraIndiceLista1 (im t) l)) 
                        (procuraTerrenos mapa t))
    where resX = dx*fromIntegral j
          resY = dy*fromIntegral i 
          scaleX = resX/1280
          scaleY = resY/720
          im t = case t of
                Ar -> 5
                Agua -> 2
                Pedra -> 4
                Lava -> 3
                Musgo -> 82
                Neve-> 117
                _ -> 0

-- | desenhaTerras |
-- 
-- -> Função responsável por desenhar os 'Terrenos' do tipo 'Terra' e fazer a ilusão de relva nos 'Terrenos' onde por cima exista 'Ar' , usando como recurso a 'desehaPosicao'
desenhaTerras :: Posicao -> MapaJogo -> (Float,Float) -> Dimensao -> [Picture] -> Picture
desenhaTerras (x,y) m dist dime l | ePosicaoValida (x-1,y) dime && encontraPosicaoMatriz1 (x-1,y) m == Ar 
                                        = desenhaPosicao (x,y) dist dime (encontraIndiceLista1 1 l)
                                  | otherwise
                                        = desenhaPosicao (x,y) dist dime (encontraIndiceLista1 0 l)
-- | desenhaAguas |
-- 
-- -> Função responsável por desenhar os 'Terrenos' do tipo 'Agua',  usando como recurso a 'desenhaPosicao'
desenhaAguas :: Posicao -> MapaJogo -> (Float,Float) -> Dimensao -> [Picture] -> Picture
desenhaAguas (x,y) _ dist dime l = desenhaPosicao (x,y) dist dime (encontraIndiceLista1 2 l)
-- | desenhaPosicao |
-- 
-- -> Função responsável por desenhar as quadriculas que fazem um mapa , dependendo da dimensão do mapa e da resolução do utilizador
desenhaPosicao :: Posicao -> (Float,Float) -> Dimensao -> Picture -> Picture
desenhaPosicao (p1,p2) (dLinhas,dColunas) (l,c) imagem
    | p1>l || p2>c || p1<0 || p2<0 = Blank
    | otherwise = translate (fromIntegral difX*dColunas - k1) 
                            (fromIntegral difY*dLinhas + k2) 
                            (Scale (dColunas/80) (dLinhas/80) imagem)
        where k1 = if even c then 0 else dColunas/2
              k2 = if even l then 0 else dLinhas/2
              difX = p2 - div c 2
              difY = div l 2 - p1

-- | desenhaHUD | 
--
-- -> Função que desenha o HUD base do jogo , somente o retângulo azul, tendo em conta as dimensões do ecrã do utilizador
desenhaHUD :: Int -> Float -> Picture
desenhaHUD larguraTotal alturaTotal = 
    let
       -- pega na metade positiva do ecra e sutrai os pixeis que queremos 
        posicaoCentroX = (fromIntegral larguraTotal - margemDireita) / 2
        -- background do hud , cor e rtngulo
        hudBackground = Color (light (light blue)) (rectangleSolid margemDireita alturaTotal)
    in
        translate posicaoCentroX 0 hudBackground
            where margemDireita = margemHUD larguraTotal
-- | desenhaMenuInicial |
--
-- -> Função que desenha o primeira ecrâ que o utilizador ve ao entrar no Jogo 
-- 
-- /__AQUI ENCONTRA OS BOTÕES PARA__/
--
-- Aumentar e Diminuir o volume do fundo
--
-- Sair do Jogo
--
-- Entrar no 'MenuJogo'
--
-- Entrar no 'MenuCreditos'
--
-- Entrar no 'MenuControlos'
desenhaMenuInicial :: Worms -> Picture
desenhaMenuInicial (Worms {posrato = (mx,my), imagens = imgs, resolucao = InWindow _ (x,y) _, volume = vol}) =
    Pictures 
      [fundoMenu (floatY, floatX) (encontraIndiceLista1 21 imgs)
      , botaoImagem (scale escalaX escalaY (encontraIndiceLista1 23 imgs)) (0,0) (mx,my) (400*escalaX) (132*escalaY)
      , botaoImagem (scale escalaX escalaY (encontraIndiceLista1 24 imgs)) (0,-(132*escalaY)) (mx,my) (420*escalaX) (132*escalaY)
      , botaoImagem (scale escalaX escalaY (encontraIndiceLista1 25 imgs)) (0,-(264*escalaY)) (mx,my) (400*escalaX) (132*escalaY)
      , rectitulo (encontraIndiceLista1 22 imgs) (0,300) (floatX,floatY)
      , botaoImagem (scale escalaX escalaY (encontraIndiceLista1 64 imgs)) (860*escalaX,-(450*escalaY)) (mx,my) (80*escalaX) (80*escalaY)
      , translate (650*escalaX) (-(450*escalaY)) $ Scale (0.20*escalaX) (0.20*escalaY) $ Color white $ Text 
          $ "Volume: " ++ show novoVolume ++ "%"
      , botaoImagem (scale escalaX escalaY (encontraIndiceLista1 65 imgs)) (600*escalaX,-(450*escalaY)) (mx,my) (80*escalaX) (80*escalaY)
      , botaoImagem (scale escalaX escalaY (encontraIndiceLista1 92 imgs)) (-(850*escalaX),-(450*escalaY)) (mx,my) (200*escalaX) (100*escalaY)


      ]
        where floatX = fromIntegral x
              floatY = fromIntegral y
              escalaX = floatX / 1920
              escalaY = floatY / 1080
              volumeescala :: Double = fromIntegral vol / 128
              novoVolume :: Int = round(volumeescala*100)
desenhaMenuInicial _ = Blank


-- | desenhaMenuJogo |
-- 
-- -> Função que desenha os botões de: 
--
-- Trocar de mapa
-- 
-- Trocar de Modo de Jogo
--
-- Aumentar ou Diminuir o Número de 'Minhocas'
--
-- Start e Voltar para o 'MenuInicial'

desenhaMenuJogo :: Worms -> Picture
desenhaMenuJogo w@(Worms {posrato = (mx,my), imagens = imgs, resolucao = InWindow _ (x,y) _ , modojogo = n, mapaSelecionado = k,
    estadosJogo=l}) =
    Pictures 
      [fundoMenu (floatY, floatX) (encontraIndiceLista1 21 imgs)
      , botaoImagem (scale escalaX escalaY (encontraIndiceLista1 26 imgs)) (880*escalaX,-(450*escalaY)) (mx,my) (160*escalaX) (132*escalaY)
      , translate (500*escalaX) (200*escalaY) $ color white $ rectangleWire (600*escalaX) (500*escalaY)
      , translate (-(300*escalaX)) (-(250*escalaY)) $ color white $ rectangleWire (1000 * escalaX) (400*escalaY)
      , translate (-(300*escalaX)) (200*escalaY) $ color white $ rectangleWire (1000*escalaX) (500*escalaY)
      , translate (500*escalaX) (-(250*escalaY)) $ color white $ rectangleWire (600*escalaX) (400*escalaY)
      , botaoImagem (scale escalaX escalaY (encontraIndiceLista1 65 imgs)) (350*escalaX,0) (mx,my) (300*escalaX) (100*escalaY)
      , botaoImagem (scale escalaX escalaY (encontraIndiceLista1 64 imgs)) (650*escalaX,0) (mx,my) (300*escalaX) (100*escalaY)
      , botaoImagem (scale escalaX escalaY (encontraIndiceLista1 26 imgs)) ( -(750 * escalaX) , -(250 * escalaY)) (mx,my) (100*escalaX) (250*escalaY)
      , botaoImagem (scale escalaX escalaY (Rotate 180 (encontraIndiceLista1 26 imgs))) (150 * escalaX, -(250 * escalaY))(mx, my)(100 * escalaX)(250 * escalaY)
      , botaoImagem (scale (0.7*escalaX) (0.7*escalaY) (encontraIndiceLista1 26 imgs)) (-(350*escalaX),0) (mx,my) (80*escalaX) (80*escalaY)
      , botaoImagem (scale (0.7*escalaX) (0.7*escalaY) (Rotate 180 (encontraIndiceLista1 26 imgs))) (-(250* escalaX), 0)(mx, my)(80 * escalaX)(80 * escalaY)
      ,  if n == PvP then scale 1.5 1.5 (rectitulo (encontraIndiceLista1 78 imgs) (-200 , -175 ) (floatX,floatY))
         else if n == PvE then scale 1.5 1.5 (rectitulo (encontraIndiceLista1 79 imgs) (-200 , -175 ) (floatX,floatY))
         else scale 1.5 1.5 (rectitulo (encontraIndiceLista1 80 imgs) (-200 , -175 ) (floatX,floatY))
      ,  scale 0.7 0.7 (rectitulo (encontraIndiceLista1 20 imgs) (-425 , -150 ) (floatX,floatY))
      , desenhaMapaMenuJogo w l
      , scale 1.25 1.5 (rectitulo (encontraIndiceLista1 83 imgs)  (-700 , 0) (floatX,floatY))
      , botaoImagem (scale escalaX escalaY (encontraIndiceLista1 84 imgs)) (508*escalaX ,-(350*escalaY)) (mx,my) (300*escalaX) (100*escalaY)

      -- MINHOCAS
      , desenhaMinhocasFonte w 0
      , if encontraIndiceLista k l == Nothing then 
        botaoImagem  (scale escalaX escalaY (encontraIndiceLista1 116 imgs))
         (-(300*escalaX), (240*escalaY))
          (mx,my)
           (800*escalaX)
            (375*escalaY)
        else blank
      ]
    where floatX = fromIntegral x
          floatY = fromIntegral y
          escalaX = floatX / 1920
          escalaY = floatY / 1080
desenhaMenuJogo _ = Blank
-- |desenhaMinhocasFonte |
-- 
-- -> Função auxiliar á 'desenhaMenuJogo' 
-- 
-- Desenhar as Fontes para as Minhocas do 'MenuJogo' , e as respetivas imagems para identificar as minhocas
-- 
-- == __Caso 'Teams'__: 
-- Desenha /OBRIGATÓRIAMENTE/ quatro 'Minhocas' , duas com vermelho e duas com azul , para identificar as equipas
--
-- == __Caso 'PvP'__:
-- Desenha /no Mínimo/ uma 'Minhocas e /no Máximo/ cinco 'Minhocas' 
--
-- == __Caso 'PvE'__: 
-- Desenha /no Mínimo/ duas 'Minhocas' e /no Máximo/ cinco 'Minhocas'
desenhaMinhocasFonte :: Worms -> Int -> Picture
desenhaMinhocasFonte w@(Worms { imagens = imgs, resolucao = InWindow _ (x,y) _ , numeroMinhocas = k, modojogo = modo}) numero 

    | (modo == Teams && numero == 2) = Pictures [rectitulo (encontraIndiceLista1 (124+numero) imgs ) (500, 410-(fromIntegral numero * 80)) (floatX, floatY),
                                                     rectitulo(encontraIndiceLista1 (25+numero) imgs) (250,410-(fromIntegral numero *80)) (floatX,floatY),
                                                     translate (500*scaleX) ((370-(fromIntegral numero * 80))*scaleY)$ color white $ Line [(-(300*scaleX),0),(300*scaleX,0)]
                                                    , desenhaMinhocasFonte w (numero +1 )]
    | (modo == Teams && numero == 3) = Pictures [rectitulo (encontraIndiceLista1 (124+numero) imgs ) (500, 410-(fromIntegral numero * 80)) (floatX, floatY),
                                                     rectitulo(encontraIndiceLista1 (25+numero) imgs) (250,410-(fromIntegral numero *80)) (floatX,floatY),
                                                     translate (500*scaleX) ((370-(fromIntegral numero * 80))*scaleY)$ color white $ Line [(-(300*scaleX),0),(300*scaleX,0)]
                                                    , desenhaMinhocasFonte w (numero +1 )]                
                         
    | numero == k = Pictures[]
    | numero < k = Pictures [rectitulo (encontraIndiceLista1 (107+numero) imgs ) (500, 410-(fromIntegral numero * 80)) (floatX, floatY),
     rectitulo(encontraIndiceLista1 (27+numero) imgs) (250,410-(fromIntegral numero *80)) (floatX,floatY), 
     translate (500*scaleX) ((370-(fromIntegral numero * 80))*scaleY) 
            $ color white $ Line [(-(300*scaleX),0),(300*scaleX,0)] 
        , desenhaMinhocasFonte w (numero + 1) ]
    | otherwise = Blank
 where floatX = fromIntegral x
       floatY = fromIntegral y
       scaleX = floatX/1920
       scaleY = floatY/1080
desenhaMinhocasFonte _ _ = error ""
-- | desenhaMapaMenuJogo |
--
-- -> Função que cria uma "imagem" de um mapa para demonstrar ao jogador como é antes de entrar no jogo
--
-- ==__Caso Mapa Existente__:
-- Demonstra o mapa como ele é 
--
-- ==__Caso Mapa Personalizado__:
-- Mostra um botão que permite criar o seu pŕoprio mapa , com as suas minhocas , é possivel alterar este mapa depois da sua criação
desenhaMapaMenuJogo :: Worms -> [EstadoJogo] -> Picture
desenhaMapaMenuJogo Worms{mapaSelecionado=n,modojogo =modo,mapaDesbloqueado=maxMapa,imagens=im,
    resolucao = InWindow _ (x,y) _} lEstados
    = let e = encontraIndiceLista n lEstados
          le = translate (-(69*scaleX2) -(resX/2)) 0 $ color (makeColor 231 224 227 0.8) 
                $ rectangleSolid (25*scaleX2) (resY+160*scaleY2)
          ld = translate (69*scaleX2 +(resX/2)) 0 $ color (makeColor 231 224 227 0.8) 
                $ rectangleSolid (25*scaleX2) (resY+160*scaleY2)
          lh = translate 0 (-(90*scaleY2) -(resY/2)) $ color (makeColor 231 224 227 0.8) 
                $ rectangleSolid (resX+162*scaleX2) (25*scaleY2)
          lc = translate 0 (90*scaleY2 +(resY/2)) $ color (makeColor 231 224 227 0.8) 
            $ rectangleSolid (resX+162*scaleX2) (25*scaleY2)
          u = case e of
                Just Estado{mapaEstado=m} -> m 
                Nothing -> []
          d@(i,j) = dimensaoMatriz u
          bloqueado = if n>maxMapa && n<=5 && modo==PvE then Scale 0.15 0.2 (encontraIndiceLista1 81 im )
                      else Blank
          dist = (resY/ fromIntegral i ,resX /fromIntegral j )
          mapaDesenhado | bloqueado== Blank = 
                            if null u then translate (-(330*scaleX)) (scaleY) $ color white 
                                $ scale (0.4*scaleX) (0.4*scaleY) $ Text "Criar Estado Personalizado"
                            else desenhaMapa u dist d im []
                        | otherwise =  
                            Pictures [desenhaMapa u dist d im [],Scale 1.2 1.2 $
                            color (makeColor 0 0 0 0.7 ) (rectangleSolid resX resY)]
          resX = fromIntegral x - margemHUD x
          resY = fromIntegral y
          scaleX = fromIntegral x/1280
          scaleY = fromIntegral y/720
          scaleX2 = fromIntegral x /1920
          scaleY2 = fromIntegral y/1080
      in translate (-(200*scaleX)) (160*scaleY) $ scale 0.5 0.30 $ 
        Pictures[mapaDesenhado , bloqueado, le, lh, ld, lc] -- fazer desbloqueado
desenhaMapaMenuJogo _ _ = Blank
-- | desenhaMenuControlos |
-- 
-- -> Função responsável por mostrar os controlos do jogador 
--
-- ==__Caso 'Personalizado'__:
-- Aparecem botões onde o jogador pode trocar as teclas onde interage com as armas existentes
-- 
-- ==__Caso 'TrocarArma'__:
-- Só aparecem os textos normais que permitem o utilizador saber quais são os comandos para jogar
desenhaMenuControlos :: Worms -> Picture
desenhaMenuControlos (Worms {posrato = (mx,my), imagens = imgs, resolucao = InWindow _ (x,y) _,
    tipoControlos=tipo,teclasAtribuidas=l}) =
    Pictures 
      [fundoMenu (floatY, floatX) (encontraIndiceLista1 21 imgs)
      , botaoImagem (scale escalaX escalaY (encontraIndiceLista1 26 imgs)) 
            (880*escalaX,-(450*escalaY)) (mx,my) (160*escalaX) (132*escalaY)
      , rectitulo (encontraIndiceLista1 24 imgs) (0, 400) (floatX,floatY)
      , translate (-(900*escalaX)) (-(430*escalaY)) $ scale (0.2*escalaX) (0.2*escalaY) $
        color white $ Text "As armas sao usadas ao clicar nas teclas de movimentaçao"
      , rectitulo (encontraIndiceLista1 24 imgs) (0, 400) (floatX,floatY)
      , translate (-(900*escalaX)) (-(460*escalaY)) $ scale (0.2*escalaX) (0.2*escalaY) $
        color white $ Text "com uma arma selecionada"
      , color white $ line [(-(floatX/2),330*escalaY),(floatX/2,330*escalaY)]
      -- retangulo para mover para cima
      , scale 0.7 0.7 $ rectitulo (encontraIndiceLista1 88 imgs) (-1050, 218) (floatX,floatY)
     -- , translate (-900*escalaX) (105*escalaY) $ scale 0.2 0.2 $ color white $ Text "Mover Para Cima"
      , translate (-(430*escalaX)) (120*escalaY) $ scale (0.6*escalaX) (0.6*escalaY) $ color white $ Text "W"
      , retanguloControlo
--------------------------------------------------------------------------------------
      , scale 0.7 0.7 $ rectitulo (encontraIndiceLista1 89 imgs) (-1050, 44) (floatX,floatY)
     -- , translate (-900*escalaX) (-45*escalaY) $ scale 0.2 0.2 $ color white $ Text "Mover Para Baixo"
      , translate (-(426*escalaX)) escalaY $ scale (0.6*escalaX) (0.6*escalaY) $ color white $ Text "S"
      , translate 0 (-(120*escalaY)) retanguloControlo
      ----------------------------
      , scale 0.69 0.69 $ rectitulo (encontraIndiceLista1 91 imgs) (-1015,-130) (floatX,floatY)
     -- , translate (-900*escalaX) (-195*escalaY) $ scale 0.2 0.2 $ color white $ Text "Mover Para Esquerda"
      , translate (-(426*escalaX)) (-(118*escalaY)) $ scale (0.6*escalaX) (0.6*escalaY) $ color white $ Text "A"
      , translate 0 (-(240*escalaY)) retanguloControlo
      ---------------------------------
      , scale 0.7 0.7 $ rectitulo (encontraIndiceLista1 90 imgs) (-1030,-290) (floatX,floatY)
      , translate (-(426*escalaX)) (-(242*escalaY)) $ scale (0.6*escalaX) (0.6*escalaY) $ color white $ Text "D"
      , translate 0 (-(360*escalaY)) retanguloControlo
-------------------------------------------------------------------------------------------------------
      , scale 0.7 0.7 $ rectitulo (encontraIndiceLista1 103 imgs) (-1010,-474) (floatX,floatY)
      , translate (-(426*escalaX)) (-(362*escalaY)) $ scale (0.6*escalaX) (0.6*escalaY) $ color white $ Text "E"
      , translate 0 (-(480*escalaY)) retanguloControlo
-------------------------------------------------------------------------------------------------------
      , scale 0.7 0.7 $ rectitulo (encontraIndiceLista1 104 imgs) (-24,218) (floatX,floatY)
      , translate (240*escalaX) (120*escalaY) $ scale (0.6*escalaX) (0.6*escalaY) $ color white $ Text "Q"
      , translate (670*escalaX) 0 retanguloControlo
-------------------------------------------------------------------------------------------------------
      , translate (-(20*escalaX)) 0 $ scale 0.7 0.7 $ rectitulo (encontraIndiceLista1 105 imgs) 
                    (-24,44) (floatX,floatY)
      , translate (240*escalaX) escalaY $ scale (0.6*escalaX) (0.6*escalaY) $ color white $ Text "Z"
      , translate (670*escalaX) (-(120*escalaY)) retanguloControlo
-------------------------------------------------------------------------------------------------------
      , scale 0.7 0.7 $ rectitulo (encontraIndiceLista1 106 imgs) (-24,-130) (floatX,floatY)
      , translate (240*escalaX) (-(118*escalaY)) $ scale (0.6*escalaX) (0.6*escalaY) $ color white $ Text "C"
      , translate (670*escalaX) (-(240*escalaY)) retanguloControlo
--------------------------------------------------------------------------------------------------------
      , translate(-(100*escalaX)) (270*escalaY) $ scale (0.8*escalaX) (0.8*escalaY)
                (encontraIndiceLista1 87 imgs)
      , if tipo == Personalizado then 
            Pictures[translate (225*escalaX) (255*escalaY) $ Scale (0.4*escalaX) (0.4*escalaY) (encontraIndiceLista1 85 imgs),
                    desenhaControlosPersonalizados l retanguloControlo (floatX,floatY) imgs]
        else Pictures [translate (225*escalaX) (293*escalaY) $ Scale (0.4*escalaX) (0.4*escalaY) (encontraIndiceLista1 86 imgs)
                    ,translate (-64*escalaX) 0 $ scale 0.7 0.7 $ rectitulo (encontraIndiceLista1 101 imgs) (-24,-290) (floatX,floatY)
                    ,translate (240*escalaX) (-(242*escalaY)) $ scale (0.6*escalaX) (0.6*escalaX) 
                        $ color white $ Text "2"
                    ,translate (670*escalaX) (-(360*escalaY)) retanguloControlo
                      ]
      , let (arma,estaATrocar) = estaMudarTeclas l imgs
        in if not estaATrocar then Blank else 
            Pictures[color (makeColor 0 0 0 0.9) $ rectangleSolid floatX floatY
                    ,translate (10*escalaX) (20*escalaY) $ scale (0.9*escalaX) (0.9*escalaX) $
                        (encontraIndiceLista1 115 imgs)
                    , rectitulo arma (34,-40) (floatX,floatY)]
      , if tipo == Personalizado then 
        Pictures [botaoImagem  (scale escalaX escalaY (encontraIndiceLista1 116 imgs)) (270*escalaX, (-(210*escalaY))) (mx,my) (100*escalaX) (100*escalaY)
         ,botaoImagem  (scale escalaX escalaY (encontraIndiceLista1 116 imgs)) (270*escalaX, (-(330*escalaY))) (mx,my) (100*escalaX) (100*escalaY)
         ,botaoImagem  (scale escalaX escalaY (encontraIndiceLista1 116 imgs)) (900*escalaX, (150*escalaY)) (mx,my) (100*escalaX) (100*escalaY)
         ,botaoImagem  (scale escalaX escalaY (encontraIndiceLista1 116 imgs)) (900*escalaX, (30*escalaY)) (mx,my) (100*escalaX) (100*escalaY)
         ,botaoImagem  (scale escalaX escalaY (encontraIndiceLista1 116 imgs)) (900*escalaX, (-(90*escalaY))) (mx,my) (100*escalaX) (100*escalaY)
         ,botaoImagem  (scale escalaX escalaY (encontraIndiceLista1 116 imgs)) (900*escalaX, (-(210*escalaY))) (mx,my) (100*escalaX) (100*escalaY)
         ,botaoImagem  (scale escalaX escalaY (encontraIndiceLista1 116 imgs)) (900*escalaX, (-(330*escalaY))) (mx,my) (100*escalaX) (100*escalaY)
         ,botaoImagem  (scale escalaX escalaY (encontraIndiceLista1 116 imgs)) (600*escalaX, (-(440*escalaY))) (mx,my) (100*escalaX) (100*escalaY)
         ,botaoImagem  (scale escalaX escalaY (encontraIndiceLista1 116 imgs)) (900*escalaX, (260*escalaY)) (mx,my) (100*escalaX) (100*escalaY)]
        else blank
      ]
    where floatX = fromIntegral x
          floatY = fromIntegral y
          escalaX = floatX / 1920
          escalaY = floatY / 1080
          retanguloControlo = Pictures[color white $ translate (-(650*escalaX)) (150*escalaY) 
            $ rectangleWire (600*escalaX) (100*escalaY),
                    color white $ line [(-(450*escalaX),200*escalaY),(-(450*escalaX),100*escalaY)]]
desenhaMenuControlos _ = Blank
-- | estaMudarTeclas |
--
-- -> Função responsável por verificar se o jogador quer trocar alguma tecla que interage com as armas
estaMudarTeclas :: [([Char],TipoJogada,Bool)] -> [Picture] -> (Picture,Bool)
estaMudarTeclas [] _= (Blank,False)
estaMudarTeclas ((_,tipo,bool):t) i | bool = (encontraIndiceLista1 n i,True)
                                    | otherwise = estaMudarTeclas t i
        where n = case tipo of 
                    BazucaJ -> 93
                    DinamiteJ -> 95
                    NukeJ -> 100
                    MinaJ -> 94
                    LaserJ -> 98
                    JetpackJ -> 97
                    EscavadoraJ -> 96
                    PocaoCura -> 99
                    _ -> 114
-- | desenhaControlosPersonalizados|
--
-- -> Função que desenha os botões e textos quando o 'TipoControlo' é 'Personalizado'
desenhaControlosPersonalizados :: [([Char],TipoJogada,Bool)] -> Picture -> (Float,Float) -> [Picture] -> Picture
desenhaControlosPersonalizados [] _ _ _= Blank
desenhaControlosPersonalizados (h:t) p c@(floatX,floatY) imgs
 = case h of
    (lChar,BazucaJ,_) -> 
        Pictures[scale 0.7 0.7 $ rectitulo (encontraIndiceLista1 93 imgs) (-240,-300) (floatX,floatY)
            ,translate (244*escalaX) (-(242*escalaY)) $ scale (0.6*escalaX) (0.6*escalaY) 
                    $ color white $ Text [head lChar]
            ,translate (670*escalaX) (-(360*escalaY)) p
            ,desenhaControlosPersonalizados t p c imgs]
    (lChar,DinamiteJ,_) ->
        Pictures[scale 0.7 0.7 $ rectitulo (encontraIndiceLista1 95 imgs) (-210,-470) (floatX,floatY)
            ,translate (244*escalaX) (-(362*escalaY)) $ scale (0.6*escalaX) (0.6*escalaY) 
                    $ color white $ Text [head lChar]
            ,translate (670*escalaX) (-(480*escalaY)) p
            ,desenhaControlosPersonalizados t p c imgs]
    (lChar,NukeJ,_) ->
        Pictures[scale 0.7 0.7 $ rectitulo (encontraIndiceLista1 100 imgs) (640,220) (floatX,floatY)
            ,translate (880*escalaX) (120*escalaY) $ scale (0.6*escalaX) (0.6*escalaY) 
                    $ color white $ Text [head lChar]
            ,translate (1300*escalaX) 0 p
            ,desenhaControlosPersonalizados t p c imgs]
---------------------------------------------------------------------------------------------
    (lChar,MinaJ,_) -> 
        Pictures[scale 0.7 0.7 $ rectitulo (encontraIndiceLista1 94 imgs) (640,48) (floatX,floatY)
            ,translate (880*escalaX) escalaY $ scale (0.6*escalaX) (0.6*escalaY) 
                    $ color white $ Text [head lChar]
            ,translate (1300*escalaX) (-(120*escalaY)) p
            ,desenhaControlosPersonalizados t p c imgs]
    (lChar,LaserJ,_) ->
        Pictures[scale 0.7 0.7$ rectitulo (encontraIndiceLista1 98 imgs) (640,-126) (floatX,floatY)
            ,translate (880*escalaX) (-(120*escalaY)) $ scale (0.6*escalaX) (0.6*escalaY)  
                    $ color white $ Text [head lChar]
            ,translate (1300*escalaX) (-(240*escalaY)) p
            ,desenhaControlosPersonalizados t p c imgs]
    (lChar,JetpackJ,_) ->
        Pictures[scale 0.7 0.7 $ rectitulo (encontraIndiceLista1 97 imgs) (670,-300) (floatX,floatY)
            ,translate (880*escalaX) (-(240*escalaY)) $ scale (0.6*escalaX) (0.6*escalaY) 
                    $ color white $ Text [head lChar]
            ,translate (1300*escalaX) (-(360*escalaY)) p
            ,desenhaControlosPersonalizados t p c imgs]
    (lChar,EscavadoraJ,_) -> 
        Pictures[scale 0.7 0.7 $ rectitulo (encontraIndiceLista1 96 imgs) (730,-470) (floatX,floatY)
            ,translate (880*escalaX) (-(360*escalaY)) $ scale (0.6*escalaX) (0.6*escalaY) 
                    $ color white $ Text [head lChar]
            ,translate (1300*escalaX) (-(480*escalaY)) p
            ,desenhaControlosPersonalizados t p c imgs]
    (lChar,PocaoCura,_) ->
        Pictures[scale 0.7 0.7 $ rectitulo (encontraIndiceLista1 99 imgs) (340,-630) (floatX,floatY)
            ,translate (574*escalaX) (-(470*escalaY)) $ scale (0.6*escalaX) (0.6*escalaY) 
                    $ color white $ Text [head lChar]
            ,translate (1000*escalaX) (-(590*escalaY)) p
            ,desenhaControlosPersonalizados t p c imgs]
    (lChar,_,_) -> Pictures[scale 0.7 0.7 $ rectitulo (encontraIndiceLista1 114 imgs) (780,380) (floatX,floatY)
            ,translate (880*escalaX) (230*escalaY) $ scale (0.6*escalaX) (0.6*escalaY) 
                    $ color white $ Text [head lChar]
            ,translate (1300*escalaX) (110*escalaY) p
            ,desenhaControlosPersonalizados t p c imgs]
 where escalaX = floatX /1920
       escalaY = floatY/1080


-- | desenhaMenuCreditos |
--
-- -> Função que desenha as imagems que existem no 'MenuCreditos' , demonstram os criadores do Jogo , e os donos do efeitos sonoros
desenhaMenuCreditos :: Worms -> Picture
desenhaMenuCreditos (Worms {posrato = (mx,my), imagens = imgs, resolucao = InWindow _ (x,y) _}) =
    Pictures 
      [fundoMenu (floatY, floatX) (encontraIndiceLista1 21 imgs)
      , rectitulo (encontraIndiceLista1 25 imgs) (0,400) (floatX,floatY)
      , botaoImagem (scale escalaX escalaY (encontraIndiceLista1 26 imgs)) (880*escalaX,-(450*escalaY)) (mx,my) (160*escalaX) (132*escalaY)
      , scale (0.5*escalaX) (0.5*escalaY) $ rectitulo (encontraIndiceLista1 62 imgs) (0,-350) (floatX,floatY)
      , scale (0.5*escalaX) (0.5*escalaY) $ rectitulo (encontraIndiceLista1 63 imgs) (0,-500) (floatX,floatY)
      , scale (0.5*escalaX) (0.5*escalaY) $ rectitulo (encontraIndiceLista1 133 imgs) (0 , 250) (floatX,floatY)
      ]
        where floatX = fromIntegral x
              floatY = fromIntegral y
              escalaX = floatX / 1920
              escalaY = floatY / 1080
desenhaMenuCreditos _ = Blank
-- | desenhaFimJogo |
-- 
-- -> Função criada com intuito de quando o Jogo acaba , aparece o Vencedor e os pontos de cada 'Minhocas'
--
-- ==__Caso 'Teams'__: 
-- Aparece a pontuação das equipas e qual ganhou
--
-- ==__Caso 'PvP'__:
-- Aparece a pontuação das 'Minhocas' e qual ganhou
-- 
-- ==__Caso 'PvE'__:
-- Aparece se o Jogador , ou o Bot , venceu
desenhaFimJogo :: Worms -> Picture
desenhaFimJogo Worms{pontosEquipa=l,resolucao= InWindow _ (x,y) _,modojogo=modo,nukeUsada=(b,j),
    numeroMinhocas=m, imagens = imgs, posrato = (mx,my)}
    | b = if modo==PvE then
            if j /=0 then 
                Pictures[translate(-(260*scaleX)) (50*scaleY) $ scale (0.2*scaleX) (0.2*scaleY) $ color white
                    $ Text "A nuke foi detonada , a inteligencia artificial",
                    translate(-(110*scaleX)) (20*scaleY) $ scale (0.2*scaleX) (0.2*scaleY) $ color white
                    $ Text "foi mais forte e pervaleceu.",
                    translate(-150*scaleX) (-(60*scaleY)) $ scale (0.4*scaleX) (0.4*scaleY) $ color red
                    $ Text "DERROTA",
                    botaoImagem (scale escalaX escalaY (encontraIndiceLista1 26 imgs)) (880*escalaX,-(450*escalaY)) (mx,my) (160*escalaX) (132*escalaY)]
            else Pictures[translate(-(390*scaleX)) (50*scaleY) $ scale (0.3*scaleX) (0.3*scaleY) $ color white
                    $ Text "Ganhaste a guerra....mas a que custo???",
                    translate(-(70*scaleX)) (20*scaleY) $ scale (0.2*scaleX) (0.2*scaleY) $ color white
                    $ Text "nem sempre o fim justifica os meios...",
                    translate(-(136*scaleX)) (-(60*scaleY)) $ scale (0.4*scaleX) (0.4*scaleY) $ color red
                    $ Text "VITORIA"
                    ,botaoImagem (scale escalaX escalaY (encontraIndiceLista1 26 imgs)) (880*escalaX,-(450*escalaY)) (mx,my) (160*escalaX) (132*escalaY)]
          else Pictures[translate(-(360*scaleX)) (50*scaleY) $ scale (0.3*scaleX) (0.3*scaleY) $ color white
                    $ Text "Uma nuke foi detonada , todos perderam.",
                    translate(-(50*scaleX)) (20*scaleY) $ scale (0.2*scaleX) (0.2*scaleY) $ color white
                    $ Text "ninguem vence numa guerra nuclear...",
                    translate(-(130*scaleX)) (-(60*scaleY)) $ scale (0.4*scaleX) (0.4*scaleY) $ color red
                    $ Text "EMPATE",
                    botaoImagem (scale escalaX escalaY (encontraIndiceLista1 26 imgs)) (880*escalaX,-(450*escalaY)) (mx,my) (160*escalaX) (132*escalaY)]
    | otherwise = 
        if m<=1 then 
            Pictures[translate(-(140*scaleX)) (50*scaleY) $ scale (0.2*scaleX) (0.2*scaleY) $ color white
                    $ Text "Nao houve jogo...",
                        translate(-(360*scaleX)) (20*scaleY) $ scale (0.2*scaleX) (0.2*scaleY) $ color white
                            $ Text "para a proxima vez coloca minhocas no mapa",
                        translate(-(160*scaleX)) (-(60*scaleY)) $ scale (0.4*scaleX) (0.4*scaleY) $ color red
                            $ Text "Derrota????",
                            botaoImagem (scale escalaX escalaY (encontraIndiceLista1 26 imgs)) (880*escalaX,-(450*escalaY)) (mx,my) (160*escalaX) (132*escalaY)]
        else
        case modo of
            PvE -> if vencedorJogo l 0 0 == 0 then 
                        Pictures[translate(-(320*scaleX)) (50*scaleY) $ scale (0.2*scaleX) (0.2*scaleX) $ color white
                            $ Text "Parabens , Venceste a inteligencia artificial",
                        translate(-(260*scaleX)) (20*scaleY) $ scale (0.2*scaleX) (0.2*scaleX) $ color white
                            $ Text "e desbloqueaste um novo MAPA",
                        translate(-(130*scaleX)) (-(60*scaleY)) $ scale (0.4*scaleX) (0.4*scaleX) $ color green
                            $ Text "VITORIA",
                            botaoImagem (scale escalaX escalaY (encontraIndiceLista1 26 imgs)) (880*escalaX,-(450*escalaY)) (mx,my) (160*escalaX) (132*escalaY)]
                    else Pictures[translate(-(220*scaleX)) (50*scaleY) $ scale (0.3*scaleX) (0.3*scaleX) $ color white
                            $ Text "A inteligencia artificial foi superior,",
                        translate(-(190*scaleX)) (20*scaleY) $ scale (0.2*scaleX) (0.2*scaleX) $ color white
                            $ Text "foste derrotado por uma maquina...",
                        translate(-(130*scaleX)) (-(60*scaleY)) $ scale (0.4*scaleX) (0.4*scaleX) $ color red
                                $ Text "DERROTA",
                                botaoImagem (scale escalaX escalaY (encontraIndiceLista1 26 imgs)) (880*escalaX,-(450*escalaY)) (mx,my) (160*escalaX) (132*escalaY)]
            Teams -> if m /=4 then
                        Pictures[translate(-(140*scaleX)) (50*scaleY) $ scale (0.2*scaleX) (0.2*scaleY) $ color white
                                $ Text "Nao houve jogo,para jogares em equipa",
                        translate(-(360*scaleX)) (20*scaleY) $ scale (0.2*scaleX) (0.2*scaleY) $ color white
                            $ Text "coloca 4 minhocas no mapa",
                        translate(-(160*scaleX)) (-(60*scaleY)) $ scale (0.4*scaleX) (0.4*scaleY) $ color red
                            $ Text "Derrota????",
                            botaoImagem (scale escalaX escalaY (encontraIndiceLista1 26 imgs)) (880*escalaX,-(450*escalaY)) (mx,my) (160*escalaX) (132*escalaY)]
                --------------------------------------------------------
                     else Pictures[translate(-(560*scaleX)) (250*scaleY) $ scale (0.2*scaleX) (0.2*scaleY) $ color white
                            $ Text $ "A equipa 1 obteve uma pontuacao de " ++ (show(encontraIndiceLista1 0 l)),
                    translate(-(560*scaleX)) (150*scaleY) $ scale (0.2*scaleX) (0.2*scaleY) $ color white
                            $ Text $ "A equipa 2 obteve uma pontuacao de " ++ (show(encontraIndiceLista1 1 l)),
                    translate(-(450*scaleX)) (-(10*scaleY)) $ scale (0.4*scaleX) (0.4*scaleY) $ color green
                                $ Text $ "Parabens à equipa " ++ show(vencedorJogo l 0 0 +1) ++ " pela vitoria.",
                                botaoImagem (scale escalaX escalaY (encontraIndiceLista1 26 imgs)) (880*escalaX,-(450*escalaY)) (mx,my) (160*escalaX) (132*escalaY)]
                ------------------------------------------------------------
            _ -> Pictures[desenhaJogadores 1 m l (280*scaleY) (scaleX,scaleY),
                translate (-(390*scaleX)) (-(100*scaleY)) $ scale (0.3*scaleX) (0.3*scaleY) $ color yellow
                            $ Text $ "Parabens ao jogador " ++ show(vencedorJogo l 0 0 +1) ++ " pela vitoria.",
                            botaoImagem (scale escalaX escalaY (encontraIndiceLista1 26 imgs)) (880*escalaX,-(450*escalaY)) (mx,my) (160*escalaX) (132*escalaY)]
        where scaleX = resX/1280
              scaleY = resY/720
              resX=fromIntegral x
              resY = fromIntegral y
              escalaX = resX/1920
              escalaY = resY/1080
desenhaFimJogo _ = Blank
-- | desenhaJogadores |
-- 
-- -> Função que desenha os 'Pontos' de cada Jogador na tela 'FimJogo'
desenhaJogadores :: Int -> Int -> [Pontos] -> Float -> (Float,Float) -> Picture
desenhaJogadores _ _ [] _ _ = Blank
desenhaJogadores n m (h:t) f (scaleX,scaleY) 
    | n>m = Blank
    | otherwise 
        = Pictures[translate (-(560*scaleX)) f $ scale (0.2*scaleX) (0.2*scaleY) $ color white
            $ Text $ "O jogador " ++ show n ++  " obteve uma pontuacao de: " ++ show h
                    ++ " Pontos",
                desenhaJogadores (n+1) m t (f-50*scaleY) (scaleX,scaleY)]
-- | desenhaPontos |
--
-- -> Função que desenha os 'Pontos' de cada Jogador no HUD do Jogo
desenhaPontos :: Int -> Int -> [Pontos] -> (Float,Float) -> (Float,Float) -> Picture
desenhaPontos n maxN l (f1,f2) (escalaX,escalaY)
    | n>=maxN = Blank
    | otherwise = Pictures[translate f1 f2 $ Scale (0.20*escalaX) (0.20*escalaY) $ Color black 
        $ Text $ "Pontos do jogador " ++ show(n+1) ++ ": " ++ show (encontraIndiceLista1 n l),
        desenhaPontos (n+1) maxN l (f1,f2-50*escalaY) (escalaX,escalaY)]
        

-- | fundoMenu |
-- 
-- -> Função base que desenha a imagem de fundo
fundoMenu :: (Float , Float) -> Picture -> Picture
fundoMenu (altura,largura) pic = Scale escalaX escalaY pic
  where
    escalaX = largura / larguraImagem
    escalaY = altura / alturaImagem
    larguraImagem = 1920    
    alturaImagem  = 1080
-- | rectítulo |
--
-- -> Função que desenha uma imagem de acordo com a posição e o ecrâ, ajusta automáticamente á resolução do Utilizador
rectitulo :: Picture -> (Float, Float) -> (Float,Float) -> Picture
rectitulo pic (bx,by) (resX,resY) 
    = let scaleX = resX/1920
          scaleY = resY/1080
      in Scale scaleX scaleY (Translate bx by  pic) 

-- |botaoImagem |
-- 
-- -> Função que desenha uma imagem que serve como base dos botões , tem uma mudança de cor quando o utilizador passa o mouse por cima , simulando o efeito de Hover                                          
botaoImagem :: Picture -> (Float, Float) -> (Float, Float) -> Float -> Float -> Picture
botaoImagem pic (bx,by) (mx,my) w h =
    Translate bx by $ Pictures
        [ Color corEmhover $ rectangleSolid w h  
        , pic                                            
        ]
  where
    -- esta cena é bue importante , é o code RGB e alpha do hover do rato  bué top --
    corEmhover = if dentrodoBotao (bx,by) (mx,my) w h
                 then makeColor 0 50 0 0.1
                 else makeColor 1 1 1 0        

-- | dentrodoBotao |
--
-- -> Função usada para 
-- 
-- ==__Caso botãoImagem__:
-- Verificar se a posição do mouse do Utilizador é igual á do botão , para simular o efeito de Hover
--
-- ==__Caso 'reageEventos'__:
-- Verificar se a posição do mouse do Utilizador é igual á do botão para simular um clique , e fazer o que está na sua função
dentrodoBotao :: (Float, Float) -> (Float, Float) -> Float -> Float -> Bool
dentrodoBotao (bx,by) (mx,my) w h =
  let hw = w / 2
      hh = h / 2
  in mx >= (bx - hw) && mx <= (bx + hw) && my >= (by - hh) && my <= (by + hh)
