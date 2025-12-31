module Eventos where

import Graphics.Gloss.Interface.Pure.Game

import Worms
import Labs2025_1
import Auxiliares
import Desenhar 
import Tarefa4Nova(temMunicao)
import Data.Char(toLower,toUpper,isLower)
import Tempo(vencedorJogo)

estadoVazio :: EstadoJogo
estadoVazio = Estado
    { mapaEstado =
        [[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar]
        ,[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar]
        ,[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar]
        ,[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar]
        ,[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar]
        ,[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar]
        ,[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar]
        ,[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar]
        ,[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar]
        ,[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar]
        ]
    , objetosEstado =
        []
    , minhocasEstado =
        []
    }

podeJogar :: Maybe Minhocas -> (Minhocas,Bool)
podeJogar Nothing = (Minhoca{posicaoMinhoca= Just (-1,-1),vidaMinhoca=Morta,dinamiteMinhoca=0,bazucaMinhoca=0,
                     jetpackMinhoca=0,escavadoraMinhoca=0,minaMinhoca=0,laserMinhoca=0,pocaoMinhoca=0,nuke=0,
                     direcaoMinhoca=Este,minhocaQueimada=NaoArde},False)
podeJogar (Just minhoca@Minhoca{posicaoMinhoca= pos,vidaMinhoca= vida})
    | pos == Nothing || vida == Morta = (minhoca,False)
    | otherwise = (minhoca,True)
atualizaDirecaoMinhoca :: Direcao -> Minhocas -> Minhocas
atualizaDirecaoMinhoca dir m@Minhoca{} = m{direcaoMinhoca=dir}

pertencePersonalizados :: Char -> [([Char],TipoJogada,Bool)] -> (Bool,TipoJogada)
pertencePersonalizados _ [] = (False,AndarJ)
pertencePersonalizados w ((l,t,_):t1) | elem w l = (True,t)
                                      | otherwise = pertencePersonalizados w t1
trocaTeclas :: Char -> [([Char],TipoJogada,Bool)] -> [([Char],TipoJogada,Bool)] -> [([Char],TipoJogada,Bool)]
trocaTeclas _ [] i = i
trocaTeclas c ((l,j,bool):t) i | bool = if elem c l then (l,j,False):(retira j i)
                                    else (novaLista,j,False):trocaComandos l c (retira j i)
                                 | otherwise = trocaTeclas c t i
    where novaLista = if isLower c then [toUpper c,c] else [c,toLower c]
          retira :: TipoJogada ->  [([Char],TipoJogada,Bool)] -> [([Char],TipoJogada,Bool)]
          retira _ [] = []
          retira tipo (h1@(_,tp1,_):t1) | tipo== tp1 = t1
                                        | otherwise = h1:retira tipo t1
trocaComandos :: [Char] -> Char ->  [([Char],TipoJogada,Bool)] ->[([Char],TipoJogada,Bool)]
trocaComandos _ _ [] = []
trocaComandos l c (h@(lChar,j,_):t1) | elem c lChar = (l,j,False):t1
                                     | otherwise = h:trocaComandos l c t1

colocaMinhoca :: EstadoJogo -> [Minhocas] -> Posicao -> EstadoJogo
colocaMinhoca e@Estado{minhocasEstado=lMe} l@(m:_) p 
    | null lMe = if ePosicaoEstadoLivre p e then e{minhocasEstado=[m{posicaoMinhoca= Just p}]}
                 else if testaMinhoca p lMe then
                            e
                      else e{minhocasEstado=removeMinhoca p lMe}
    | otherwise = if ePosicaoEstadoLivre p e then e{minhocasEstado=lMe ++ [mi{posicaoMinhoca= Just p}]}
                  else if testaMinhoca p lMe then
                            e
                      else e{minhocasEstado=removeMinhoca p lMe}
        where mi = encontraIndiceLista1 (length lMe) l
colocaMinhoca e _ _ = e
removeMinhoca :: Posicao -> [Minhocas] -> [Minhocas]
removeMinhoca p
    = filter (\Minhoca{posicaoMinhoca=p1} -> case p1 of 
                    Nothing -> True
                    Just pos -> p/=pos
             )

reageEventos :: Event -> Worms -> Worms
reageEventos (EventKey (Char '1') Down _ _) w@Worms { tela = tl,selecaoDesenhar= tipo,tipoControlos=TrocarArma} 
    = case tl of
        DesenhaMapa -> w{selecaoDesenhar=case tipo of
                                            Minhocas -> T Ar
                                            T _ -> Minhocas}
        _ -> w
reageEventos (EventKey (Char '2') Down _ _) w@Worms { tela = DesenhaMapa,selecaoDesenhar= tipo} 
    = w{selecaoDesenhar=case tipo of
            T terreno -> novoTerreno terreno
            Minhocas -> Minhocas}
        where novoTerreno t = case t of
                                Ar -> T Terra
                                Terra -> T Pedra
                                Pedra -> T Musgo
                                Musgo -> T Agua
                                Agua -> T Neve
                                Neve -> T Lava
                                Lava -> T Ar
                                Explosao -> T Ar
reageEventos (EventKey (Char '2') Down _ _) w@Worms { tela = tl , tipoJogada = armaAtual ,jogador=n,
  tipoControlos=TrocarArma} 
    = case tl of 
        Bots ->  novoWorms
        PVP -> w {tela=tl,tipoJogada=trocaArma,jogador=n}
        Tteams -> w{tela=tl,tipoJogada=trocaArma,jogador=n}
        _ -> w
    where novoWorms = if n==0 then w {tela=Bots,tipoJogada=trocaArma,jogador=n} else w
          trocaArma = case armaAtual of 
                            AndarJ -> BazucaJ
                            BazucaJ -> DinamiteJ
                            DinamiteJ -> MinaJ
                            MinaJ -> LaserJ 
                            LaserJ -> NukeJ
                            NukeJ -> JetpackJ
                            JetpackJ -> EscavadoraJ
                            EscavadoraJ -> PocaoCura
                            PocaoCura -> AndarJ
reageEventos (EventKey (MouseButton LeftButton) Up _ (mx,my)) ws@(Worms {tela = PVP , resolucao = InWindow _ (x,y) _ })
    | dentrodoBotao (880*escalaX,-(450*escalaY)) (mx,my) (160*escalaX) (132*escalaY) 
        = ws { tela = MenuJogo }
    | otherwise = ws
 where escalaX = fromIntegral x /1920
       escalaY = fromIntegral y /1080
reageEventos (EventKey (MouseButton LeftButton) Up _ (mx,my)) ws@(Worms {tela = Bots , resolucao = InWindow _ (x,y) _ })
    | dentrodoBotao (880*escalaX,-(450*escalaY)) (mx,my) 160 132 
        = ws { tela = MenuJogo }
    | otherwise = ws
 where escalaX = fromIntegral x /1920
       escalaY = fromIntegral y /1080
reageEventos (EventKey (MouseButton LeftButton) Up _ (mx,my)) ws@(Worms {tela = Tteams , resolucao = InWindow _ (x,y) _ })
    | dentrodoBotao (880*escalaX,-(450*escalaY)) (mx,my) 160 132 
        = ws { tela = MenuJogo }
    | otherwise = ws
 where escalaX = fromIntegral x /1920
       escalaY = fromIntegral y /1080
reageEventos (EventKey (MouseButton LeftButton) Up _ (mx,my)) ws@(Worms {tela = FimJogo , resolucao = InWindow _ (x,y) _ ,
    modojogo=modo,pontosEquipa=l,mapaDesbloqueado=m,mapaSelecionado=u})
    | dentrodoBotao (880*escalaX,-(450*escalaY)) (mx,my) 160 132 
        = if playerGanhou && u<5 && modo==PvE 
                then ws {jogador = 0 , tempo = 0,turno=2,tela = MenuJogo,jogadasNoTurno = [],
                listaDanos=[],tipoJogada=AndarJ,gifMinhoca=0,selecaoDesenhar=T Ar,pontosEquipa=[0,0,0,0,0], 
                saida = False,botaoPressionado=False,nukeUsada=(False,0),
                mapaDesbloqueado = if m+1>5 then m else m+1} 
          else ws {jogador = 0 , tempo = 0,turno=2,tela = MenuJogo,jogadasNoTurno = [],
                listaDanos=[],tipoJogada=AndarJ,gifMinhoca=0,selecaoDesenhar=T Ar,pontosEquipa=[0,0,0,0,0], 
                saida = False,botaoPressionado=False,nukeUsada=(False,0)}
    | otherwise = ws
 where escalaX = fromIntegral x /1920
       escalaY = fromIntegral y /1080
       playerGanhou = vencedorJogo l 0 0 == 0


reageEventos (EventMotion (mx,my)) ws@(Worms {tela = DesenhaMapa , resolucao = InWindow _ (x,y) _,
    estadoWorms=estado@Estado{mapaEstado=m,minhocasEstado=lMe},selecaoDesenhar= tipo,minhocasJogo = l,
    botaoPressionado=b}) 
    | not b = ws{posrato=(mx,my)}
    | clicouDentroDoMapa = ws{estadoWorms= novaSituacao,posrato=(mx,my),
        numeroMinhocas=length(minhocasEstado novaSituacao)}
    | otherwise = ws{posrato=(mx,my)}
    where clicouDentroDoMapa = mx <= (fromIntegral x - margemHUD x)/2 && mx>= -(fromIntegral x/2)
                && my>= -(fromIntegral y/2) && my<= fromIntegral y /2
          novaSituacao = case tipo of
                T terreno -> if testaMinhoca pos lMe then 
                        estado{mapaEstado = atualizaPosicaoMatriz1 pos terreno m}
                             else estado
                Minhocas -> if length (minhocasEstado estado) > 4 then 
                                if not(testaMinhoca pos lMe) then colocaMinhoca estado l pos
                                        else estado
                                else colocaMinhoca estado l pos
          pos = calculaPosicaoClique (mx,my) (x,y) (dimensaoMatriz m)
-- Este eventMotion é para saber a posição do rato na tela , mais uma vez , é para ficar bonito , podemos tirar
reageEventos (EventMotion (mx,my)) ws = ws { posrato = (mx,my) }

reageEventos (EventKey (MouseButton LeftButton) Up _ (mx,my)) 
    ws@(Worms {tela = MenuInicial , resolucao = InWindow _ (x,y) _, volume = vol, saida = _}) 
    | dentrodoBotao (0,0) (mx,my) (400*escalaX) (132*escalaY) = ws { tela = MenuJogo }       
    | dentrodoBotao (0,-(132*escalaY))  (mx,my) (420*escalaX) (132*escalaY) = ws { tela = MenuControlos }  
    | dentrodoBotao (0,-(264*escalaY))  (mx,my) (400*escalaX) (132*escalaY) = ws { tela = MenuCreditos }  
    | dentrodoBotao (860*escalaX,-(450*escalaY)) (mx,my) (80*escalaX) (80*escalaY) && vol < 128 
        = ws { volume = min 128 (vol + 8) }    
    | dentrodoBotao (600*escalaX,-(450*escalaY)) (mx,my) (80*escalaX) (80*escalaY) && vol > 0 
        = ws { volume = max 0 (vol - 8) }  
    | dentrodoBotao (-(850*escalaX), -(450*escalaY)) (mx,my) (200*escalaX) (100*escalaY) 
      = ws {saida = True}
    | otherwise = ws
 where escalaX = fromIntegral x / 1920
       escalaY = fromIntegral y / 1080

reageEventos (EventKey (MouseButton LeftButton) Up _ (mx,my)) ws@Worms{tela=DesenhaMapa,selecaoDesenhar=_,
 estadoWorms=estado,resolucao=InWindow _ (x,y) _,estadosJogo=e,mapaSelecionado=n}
    | dentrodoBotao (880*escalaX,-(450*escalaY)) (mx,my) (160*escalaX) (132*escalaY) 
        = if encontraIndiceLista n e == Nothing then 
            ws { tela = MenuJogo ,estadosJogo=e ++ [estado],posrato=(mx,my),botaoPressionado=False,
                numeroMinhocas=length (minhocasEstado estado)}
          else ws { tela = MenuJogo ,estadosJogo=atualizaIndiceLista n estado e,posrato=(mx,my),
                botaoPressionado=False,numeroMinhocas=length (minhocasEstado estado)}
    | otherwise = ws{botaoPressionado=False}
        where escalaX = fromIntegral x/1920
              escalaY = fromIntegral y/1080
reageEventos (EventKey (MouseButton LeftButton) Down _ (mx,my)) ws@Worms{tela=DesenhaMapa,selecaoDesenhar=s}
    = case s of 
        Minhocas -> minhocasPersonalizado (mx,my) ws
        _ -> ws {botaoPressionado=True}

reageEventos (EventKey (MouseButton LeftButton) Up _ (mx,my)) 
    ws@(Worms {tela = MenuControlos , resolucao = InWindow _ (x,y) _,tipoControlos=tipo,teclasAtribuidas= l}) 
    | dentrodoBotao (225*escalaX,274*escalaY) (mx,my) (150*escalaX) (70*escalaY) 
        = if tipo==TrocarArma then ws {tipoControlos=Personalizado} else ws {tipoControlos=TrocarArma}
    | dentrodoBotao (880*escalaX,-(450*escalaY)) (mx,my) (160*escalaX) (132*escalaY) 
        = ws { tela = MenuInicial }
    ---------trocar bazuca
    | dentrodoBotao (270*escalaX,-(210*escalaY)) (mx,my) (100*escalaX) (100*escalaY) 
    && tipo == Personalizado
        = ws {teclasAtribuidas = mudarControlo BazucaJ l}
    ------------trocar dinamite
    | dentrodoBotao (270*escalaX,-(330*escalaY)) (mx,my) (100*escalaX) (100*escalaY) 
    && tipo == Personalizado
        = ws {teclasAtribuidas = mudarControlo DinamiteJ l} 
    -------------trocar nuke
    | dentrodoBotao (900*escalaX,150*escalaY) (mx,my) (100*escalaX) (100*escalaY) 
    && tipo == Personalizado
        = ws {teclasAtribuidas = mudarControlo NukeJ l} 
    ------------trocar mina
    | dentrodoBotao (900*escalaX,30*escalaY) (mx,my) (100*escalaX) (100*escalaY) 
    && tipo == Personalizado
        = ws {teclasAtribuidas = mudarControlo MinaJ l}
    ----------------------trocar laser
    | dentrodoBotao (900*escalaX,-(90*escalaY)) (mx,my) (100*escalaX) (100*escalaY) 
    && tipo == Personalizado
        = ws {teclasAtribuidas = mudarControlo LaserJ l} 
    -----------------------trocar jetpack
    | dentrodoBotao (900*escalaX,-(210*escalaY)) (mx,my) (100*escalaX) (100*escalaY) 
    && tipo == Personalizado
        = ws {teclasAtribuidas = mudarControlo JetpackJ l} 
    -----------------trocar escavadora
    | dentrodoBotao (900*escalaX,-(330*escalaY)) (mx,my) (100*escalaX) (100*escalaY) 
    && tipo == Personalizado
        = ws {teclasAtribuidas = mudarControlo EscavadoraJ l}
    --trocar pocao cura
    | dentrodoBotao (600*escalaX,-(440*escalaY)) (mx,my) (100*escalaX) (100*escalaY) 
    && tipo == Personalizado
        = ws {teclasAtribuidas = mudarControlo PocaoCura l} 
    ----------------trocar andar
    | dentrodoBotao (900*escalaX,260*escalaY) (mx,my) (100*escalaX) (100*escalaY) 
    && tipo == Personalizado
        = ws {teclasAtribuidas = mudarControlo AndarJ l} 
    | otherwise = ws
 where escalaX = fromIntegral x / 1920
       escalaY = fromIntegral y / 1080

reageEventos (EventKey (MouseButton LeftButton) Up _ (mx,my)) ws@(Worms {tela = MenuCreditos , resolucao = InWindow _ (x,y) _}) 
    | dentrodoBotao (880*escalaX,-(450*escalaY)) (mx,my) (160*escalaX) (132*escalaY) = ws { tela = MenuInicial }       
    | otherwise = ws
 where escalaX = fromIntegral x / 1920
       escalaY = fromIntegral y / 1080
--Esta função Eventkey M2 up é para quando clicas , se estiveres com o rato no botão , abres o modo de jogo--
reageEventos (EventKey (MouseButton LeftButton) Up _ (mx,my)) ws@(Worms {estadoWorms = _, tela = MenuJogo , resolucao = InWindow _ (x,y) _ , tipoJogada = _,
 modojogo = modo , estadosJogo = l , mapaSelecionado = n,minhocasJogo=lM,numeroMinhocas=num,mapaDesbloqueado=mB})  
    | dentrodoBotao (880*escalaX,-(450*escalaY)) (mx,my) (160*escalaX) (132*escalaY) = ws { tela = MenuInicial }
    | dentrodoBotao (-(750*escalaX), -(250*escalaY)) (mx,my) (100*escalaX) (250*escalaY) 
        && modo == PvP = ws { modojogo = Teams,numeroMinhocas=4}
    | dentrodoBotao (-(750*escalaX), -(250*escalaY)) (mx,my) (100*escalaX) (250*escalaY) 
        && modo == PvE = ws { modojogo = PvP,numeroMinhocas=2}
    | dentrodoBotao (-(750*escalaX), -(250*escalaY)) (mx,my) (100*escalaX) (250*escalaY) 
        && modo == Teams = ws { modojogo = PvE,numeroMinhocas=2}
    | dentrodoBotao (150*escalaX, -(250*escalaY)) (mx,my) (100*escalaX) (250*escalaY) 
        && modo == PvP = ws { modojogo = PvE,numeroMinhocas=2}
    | dentrodoBotao (150*escalaX, -(250*escalaY)) (mx,my) (100*escalaX) (250*escalaY) 
        && modo == PvE = ws { modojogo = Teams,numeroMinhocas=4}
    | dentrodoBotao (150*escalaX, -(250*escalaY)) (mx,my) (100*escalaX) (250*escalaY) 
        && modo == Teams = ws { modojogo = PvP,numeroMinhocas=2}
    | dentrodoBotao (-(250*escalaX), 0) (mx,my) (80*escalaX) (80*escalaY) 
        = if n >= length l then ws {mapaSelecionado = 0}
          else ws{mapaSelecionado=n+1}
    | dentrodoBotao (-(350*escalaX), 0) (mx,my) (80*escalaX) (80*escalaY) 
        = if n <= 0 then ws {mapaSelecionado = length l }
          else ws{mapaSelecionado=n-1}
    | dentrodoBotao (350*escalaX,0) (mx,my) (300*escalaX) (100*escalaY) 
        = if num == 1 then ws {numeroMinhocas = 1} else 
            if modo==Teams || (modo==PvE && num==2) then ws else  ws {numeroMinhocas = num -1}
    | dentrodoBotao (650*escalaX, 0) (mx,my) (300*escalaX) (100*escalaY) 
        = if num == 5 || modo==Teams then ws else ws{numeroMinhocas = num + 1}
    --- BOTÃO START
    | dentrodoBotao (508*escalaX, -(350*escalaY)) (mx,my) (300*escalaX) (100*escalaY) 
        = let novaTela = case modo of
                            PvP -> PVP 
                            PvE -> Bots
                            Teams -> Tteams
              e = encontraIndiceLista n l
              u = case e of
                    Nothing -> True
                    Just es -> modo==Teams && n>5 && length(minhocasEstado es) <4
          in if (novaTela == Bots && n>mB && n<6 ) || u then ws
             else ws {tela=novaTela,estadoWorms = calculaEstadoJogo n l lM num}
    -- desenhaMapa
    | dentrodoBotao (-(300*escalaX),240*escalaY) (mx,my) (800*escalaX) (375*escalaY)
            = case encontraIndiceLista n l of 
                Nothing -> ws{estadoWorms=estadoVazio,tela=DesenhaMapa}
                Just es -> if n>5 then ws{estadoWorms=es,tela=DesenhaMapa}
                           else ws
    | otherwise = ws
 where escalaX = fromIntegral x / 1920
       escalaY = fromIntegral y / 1080


reageEventos (EventKey (Char d) Down _ _) w@(Worms {estadoWorms = estado@Estado{minhocasEstado=lMe,
    objetosEstado=lOb,mapaEstado=mapa},jogador = n ,jogadasNoTurno = jogadas, tipoJogada = funcao,
    tipoControlos=tipo,tela=tl}) 
        | tl==DesenhaMapa && n>=4 = w{jogador=0}
        | notElem d lChar = if tipo == Personalizado then controlosPersonalizados d w else w
        | not podeJogarMinhoca = w {jogador = if n+1== length lMe then 0 else n+1}
        | (ePosicaoEstadoLivre novaPos estado || not(ePosicaoValida novaPos dime) ) 
        && funcao==AndarJ && ePosicaoValida posAbaixo dime
        && not(ePosicaoEstadoLivre posAbaixo estado)  
            = w {estadoWorms = Estado{minhocasEstado=novaLista,objetosEstado=lOb,mapaEstado=mapa} ,
                  jogadasNoTurno = Move dir:jogadas,tipoJogada = funcao}
        | temDisparo = 
            w {estadoWorms = Estado{minhocasEstado=novaLista,objetosEstado=lOb,
                mapaEstado=mapa} ,jogadasNoTurno = Dispara armaAtual dir:jogadas,tipoJogada = funcao}
        | otherwise = w
            where novaPos = movePosicao dir pos
                  dime = dimensaoMatriz mapa
                  posAbaixo = movePosicao Sul pos
                  pos = encontraPosicao minhoca
                  (temDisparo,armaAtual) 
                    = case funcao of
                        AndarJ -> (False,Bazuca)
                        BazucaJ -> (temMunicao minhoca Bazuca,Bazuca)
                        MinaJ -> (temMunicao minhoca Mina,Mina)
                        JetpackJ -> (temMunicao minhoca Jetpack && ePosicaoEstadoLivre novaPos estado
                                    ,Jetpack)
                        EscavadoraJ -> (temMunicao minhoca Escavadora
                            && not(ePosicaoEstadoLivre posAbaixo estado) ,Escavadora)
                        DinamiteJ -> (temMunicao minhoca Dinamite,Dinamite)
                        LaserJ -> (temMunicao minhoca Laser,Laser)
                        PocaoCura -> (temMunicao minhoca Pocao,Pocao)
                        NukeJ -> (temMunicao minhoca Nuke,Nuke)
                  (minhoca,podeJogarMinhoca) = podeJogar (encontraIndiceLista n lMe)
                  dir :: Direcao = calculaDirMovimento d 
                  lChar = ['w','a','d','q','e','z','c','s',
                            'W','A','D','Q','E','Z','C','S']
                  novaLista = atualizaIndiceLista n novaMinhoca lMe
                  novaMinhoca = atualizaDirecaoMinhoca dir minhoca
reageEventos _ e = e


calculaDirMovimento :: Char -> Direcao
calculaDirMovimento u = case u of
                        'w' -> Norte
                        'W' -> Norte
                        'S' -> Sul
                        's' -> Sul
                        'a' -> Oeste
                        'A' -> Oeste
                        'd' -> Este
                        'D' -> Este
                        'q' -> Noroeste
                        'Q' -> Noroeste
                        'e' -> Nordeste
                        'E' -> Nordeste
                        'z' -> Sudoeste
                        'Z' -> Sudoeste
                        _ -> Sudeste

controlosPersonalizados :: Char -> Worms -> Worms
controlosPersonalizados u w@Worms { tela = tl,jogador=n,
        tipoControlos=Personalizado,teclasAtribuidas=listaTeclas} 
    | pertenceControlosPersonalizados
        = case tl of
            Bots ->  novoWorms
            PVP -> w {tela=tl,tipoJogada=trocaArma,jogador=n}
            Tteams -> w{tela=tl,tipoJogada=trocaArma,jogador=n}
            MenuControlos -> w {teclasAtribuidas=trocaTeclas u listaTeclas listaTeclas}
            _ -> w
    | otherwise = case tl of
                    MenuControlos ->w {teclasAtribuidas = trocaTeclas u listaTeclas listaTeclas}
                    _ -> w
        where novoWorms = if n==0 then w {tela=Bots,tipoJogada=trocaArma,jogador=n} else w
              (pertenceControlosPersonalizados,trocaArma) = pertencePersonalizados u listaTeclas
controlosPersonalizados _ w = w

calculaPosicaoClique :: (Float,Float) -> (Int,Int) -> Dimensao -> Posicao
calculaPosicaoClique (cX,cY) (x,y) (l,c) 
    = let calculaPosX :: Float -> Int -> Int
          calculaPosX u j | dentrodoBotao (cX,0) (u,0) distX distY = j
                          | otherwise = calculaPosX (u+distX) (j+1)
          calculaPosY :: Float -> Int -> Int
          calculaPosY k i | dentrodoBotao (0,cY) (0,k) distX distY = i
                          | otherwise = calculaPosY (k-distY) (i+1)
      in (calculaPosY inY 0 , calculaPosX inX 0)
  where resX = fromIntegral x
        resY = fromIntegral y
        inX = -(resX/2)
        inY = resY/2
        distX = (resX-margemHUD x)/ fromIntegral c
        distY = resY / fromIntegral l
calculaEstadoJogo :: NumMapa -> [EstadoJogo] -> [Minhocas] -> Int -> EstadoJogo
calculaEstadoJogo m e u n 
    | m>5 = let estado = encontraIndiceLista1 m e
            in estado{minhocasEstado=estadoPersonalizado (minhocasEstado estado) u}
    | otherwise = let l = case m of 
                            0 -> [(1,17),(6,10),(3,2),(7,4),(4,9)]
                            1 -> [(4,12),(6,5),(2,5),(6,18),(8,0)]
                            2 -> [(4,0),(7,7),(5,12),(5,18),(1,9)]
                            3 -> [(1,4),(2,14),(8,15),(7,10),(7,5)]
                            4 -> [(3,6),(7,14),(6,7),(10,6),(10,17)]
                            _ -> [(10,13),(13,27),(8,2),(9,24),(7,19)]
                  in adicionaMinhocas l (encontraIndiceLista1 m e) u n

adicionaMinhocas :: [Posicao] -> EstadoJogo -> [Minhocas] -> Int -> EstadoJogo
adicionaMinhocas _ e _ 0 = e
adicionaMinhocas (h:t) e@Estado{minhocasEstado=l} (m:t1) n 
    = adicionaMinhocas t (e{minhocasEstado= l ++ [m{posicaoMinhoca=Just h}]})t1 (n-1)
adicionaMinhocas _ e _ _ = e

estadoPersonalizado :: [Minhocas] -> [Minhocas] -> [Minhocas]
estadoPersonalizado (Minhoca{posicaoMinhoca=x}:t) (m:t1)
    = m{posicaoMinhoca=x}:estadoPersonalizado t t1
estadoPersonalizado _ _ = []

mudarControlo :: TipoJogada -> [([Char],TipoJogada,Bool)] -> [([Char],TipoJogada,Bool)]
mudarControlo _ [] = []
mudarControlo t ((lChar,tipo,bool):t1) | t==tipo = ((lChar,tipo,True):t1)
                                       | otherwise = (lChar,tipo,bool):mudarControlo t t1
        
minhocasPersonalizado :: (Float,Float) -> Worms -> Worms
minhocasPersonalizado (mx,my) ws@(Worms {resolucao = InWindow _ (x,y) _,
    estadoWorms=estado@Estado{mapaEstado=m,minhocasEstado=lMe},selecaoDesenhar= tipo,minhocasJogo = l}) 
    | clicouDentroDoMapa = ws{estadoWorms= novaSituacao,posrato=(mx,my),
        numeroMinhocas=length(minhocasEstado novaSituacao)}
    | otherwise = ws{posrato=(mx,my)}
    where clicouDentroDoMapa = mx <= (fromIntegral x - margemHUD x)/2 && mx>= -(fromIntegral x/2)
                && my>= -(fromIntegral y/2) && my<= fromIntegral y /2
          novaSituacao = case tipo of
                T terreno -> if testaMinhoca pos lMe then 
                        estado{mapaEstado = atualizaPosicaoMatriz1 pos terreno m}
                             else estado
                Minhocas -> if length (minhocasEstado estado) > 4 then 
                                if not(testaMinhoca pos lMe) then colocaMinhoca estado l pos
                                        else estado
                                else colocaMinhoca estado l pos
          pos = calculaPosicaoClique (mx,my) (x,y) (dimensaoMatriz m)
minhocasPersonalizado (mx,my) w = w{posrato=(mx,my)}