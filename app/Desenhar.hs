module Desenhar where

import Graphics.Gloss
import Worms
import Labs2025_1 (EstadoJogo(mapaEstado, minhocasEstado, objetosEstado, Estado),Posicao,
    Dimensao,MapaJogo,Terrenos(Terra,Agua,Pedra,Ar,Lava,Explosao),
    Minhocas(Minhoca,vidaMinhoca,posicaoMinhoca,direcaoMinhoca),
    Objetos(Barril,posicaoBarril, Disparo, posicaoDisparo, direcaoDisparo, 
                tipoDisparo, tempoDisparo, donoDisparo),
    VidaMinhocas(Viva,Morta),TipoArma(Mina,Bazuca),movePosicao,Direcao(Sul,Nordeste,Este,Sudeste,Oeste,Noroeste,Sudoeste,Norte))
import Tarefa0_geral ( dimensaoMatriz,encontraIndiceLista1,encontraPosicaoMatriz1,ePosicaoValida)
import Auxiliares(procuraTerrenos,ePosicaoEstadoLivre)
import Tarefa3Nova(Danos)



margemHUD :: Int -> Float
margemHUD resX = 300*scaleX -- base 1280x720
    where scaleX = fromIntegral resX/1280 
{-desenha as linhas do mapa -}
linhas' :: Int -> Picture
linhas' x = Color black $ Line [(-((fromIntegral x - margemHUD x)/2), 0), 
                                ((fromIntegral x - margemHUD x)/2, 0)]
{-desenha as colunas do mapa -}
colunas' :: Int -> Picture
colunas' y =  Color black $ Line [(0, fromIntegral y / 2), (0, -(fromIntegral y / 2))]




desenha :: Worms -> Picture
desenha ws@(Worms {tela = telaAtual}) = case telaAtual of
    MenuInicial -> desenhaMenuInicial ws
    MenuJogo -> desenhaMenuJogo ws
    MenuControlos -> desenhaMenuControlos ws
    MenuCreditos -> desenhaMenuCreditos ws
    PVP -> desenhaJogo ws
    Bots -> desenhaJogo ws

desenhaJogo :: Worms -> Picture
desenhaJogo (Worms{estadoWorms = estado@Estado{mapaEstado = mapa, minhocasEstado= _, 
               objetosEstado = _}, resolucao = InWindow _ (x,y) _ , imagens = l,jogador=n,
               listaDanos = lDanos , arma = armaEscolhida
               }
        )
        = Pictures [desenhaHUD x (fromIntegral y), 
                    translate (-(margemHUD x/2)) 0 
                              (desenhaEstado (x,y) (posX,posY) estado (distY,distX) l lDanos),
                -- desenha no HUD qual minhoca é que está no turno de jogar
                    translate (-posX-135) (-100-posY) $ Scale 0.20 0.20 $ Color black $ Text 
                        $ "Turno da Minhoca "++show n, --turnoJogador
                    translate (-posX-135) (-130-posY) $ Scale 0.15 0.15 $ Color black $ Text 
                        $ "Arma: " ++ case armaEscolhida of
                                        AndarJ -> "Andar"
                                        BazucaJ -> "Bazuca"
                                        DinamiteJ -> "Dinamite"
                                        MinaJ -> "Mina"
                                        JetpackJ -> "Jetpack"
                                        EscavadoraJ -> "Escavadora"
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
          turnoJogador = encontraIndiceLista1 (36+n) l
desenhaJogo _ = Blank


desenhaEstado :: (Int,Int) -> (Float,Float) -> EstadoJogo -> (Float,Float) -> [Picture] -> Danos -> Picture
desenhaEstado (resX,resY) (posX,posY) estado@Estado{mapaEstado=mapa} (distY,distX) l l1
    = Pictures [desenhaEstado' estado (distY,distX) (linhas,colunas) l l1,
                desenhaLinhas resX posY [0..fromIntegral (linhas+1)] distY,
                desenhaColunas resY posX [0..fromIntegral (colunas+1)] distX
               ]
        where (linhas,colunas) = dimensaoMatriz mapa
desenhaLinhas :: Int -> Float -> [Float] -> Float  -> Picture
desenhaLinhas x posInicial l dist
    = Pictures (map (\h -> translate 0 (posInicial + (h*dist)) (linhas' x)) l ) 
desenhaColunas :: Int-> Float -> [Float] -> Float  -> Picture
desenhaColunas y posInicial l dist
    = Pictures (map (\h -> translate (posInicial + (h*dist)) 0 (colunas' y)) l ) 


desenhaEstado' :: EstadoJogo -> (Float,Float) -> Dimensao -> [Picture] -> Danos -> Picture
desenhaEstado' estado@Estado{minhocasEstado=lMe,objetosEstado=lOb,mapaEstado=mapa} dist dime l l1
    = Pictures [desenhaMapa mapa dist dime l l1,
                desenhaMinhocas lMe 0 dist dime l estado, 
                desenhaObjetos lOb dist dime l
               ]
desenhaMinhocas :: [Minhocas] -> Int -> (Float,Float) -> Dimensao -> [Picture] -> EstadoJogo -> Picture
desenhaMinhocas (Minhoca{posicaoMinhoca=Just pos ,vidaMinhoca=Viva _,direcaoMinhoca=dir}:t) 
    n distancias dimensao l estado
        = Pictures [desenhaPosicao pos distancias dimensao imagem,desenhaMinhocas t (n+1) distancias 
                    dimensao l estado]
            where imagem = if ePosicaoEstadoLivre (movePosicao Sul pos) estado then 
                                encontraIndiceLista1 (27+n) l
                           else imagemDireitaOuEsquerda
                  imagemDireitaOuEsquerda = case dir of
                                                Nordeste -> encontraIndiceLista1 (10+n) l
                                                Este -> encontraIndiceLista1 (10+n) l
                                                Sudeste -> encontraIndiceLista1 (10+n) l
                                                _ -> encontraIndiceLista1 (32+n) l
desenhaMinhocas (Minhoca{posicaoMinhoca=Just pos ,vidaMinhoca=Morta}:t) n distancias dimensao l estado
    = Pictures [desenhaPosicao pos distancias dimensao imagem,desenhaMinhocas t (n+1) distancias dimensao 
                l estado]
        where imagem = encontraIndiceLista1 7 l
desenhaMinhocas (Minhoca{posicaoMinhoca=Nothing}:t) n dis d l estado = desenhaMinhocas t (n+1) dis d l estado
desenhaMinhocas _ _ _ _  _ _= Blank

desenhaObjetos :: [Objetos] -> (Float,Float) -> Dimensao -> [Picture] -> Picture
desenhaObjetos (Barril{posicaoBarril=pos}:t) dist dime l = Pictures [desenhaPosicao pos dist dime (encontraIndiceLista1 9 l),desenhaObjetos t dist dime l]
desenhaObjetos (Disparo{posicaoDisparo = pos , direcaoDisparo = _ , tipoDisparo = Mina , tempoDisparo = _ , donoDisparo = _}:t) dist dime l 
     = Pictures [desenhaPosicao pos dist dime (encontraIndiceLista1 8 l),desenhaObjetos t dist dime l]
desenhaObjetos (Disparo{posicaoDisparo = pos , direcaoDisparo = Este , tipoDisparo = Bazuca , tempoDisparo = _ , donoDisparo = _}:t) dist dime l
        = Pictures [desenhaPosicao pos dist dime (encontraIndiceLista1 38 l),desenhaObjetos t dist dime l]
desenhaObjetos (Disparo{posicaoDisparo = pos , direcaoDisparo = Oeste , tipoDisparo = Bazuca , tempoDisparo = _ , donoDisparo = _}:t) dist dime l
        = Pictures [desenhaPosicao pos dist dime (Rotate (-180) $ encontraIndiceLista1 38 l),desenhaObjetos t dist dime l]
desenhaObjetos (Disparo{posicaoDisparo = pos , direcaoDisparo = Norte , tipoDisparo = Bazuca , tempoDisparo = _ , donoDisparo = _}:t) dist dime l
        = Pictures [desenhaPosicao pos dist dime (Rotate (-90) $ encontraIndiceLista1 38 l),desenhaObjetos t dist dime l]
desenhaObjetos (Disparo{posicaoDisparo = pos , direcaoDisparo = Sul , tipoDisparo = Bazuca , tempoDisparo = _ , donoDisparo = _}:t) dist dime l
        = Pictures [desenhaPosicao pos dist dime (Rotate (-270) $ encontraIndiceLista1 38 l),desenhaObjetos t dist dime l]
desenhaObjetos (Disparo{posicaoDisparo = pos , direcaoDisparo = Nordeste , tipoDisparo = Bazuca , tempoDisparo = _ , donoDisparo = _}:t) dist dime l
        = Pictures [desenhaPosicao pos dist dime (Rotate (-45) $ encontraIndiceLista1 38 l),desenhaObjetos t dist dime l]
desenhaObjetos (Disparo{posicaoDisparo = pos , direcaoDisparo = Sudeste , tipoDisparo = Bazuca , tempoDisparo = _ , donoDisparo = _}:t) dist dime l
        = Pictures [desenhaPosicao pos dist dime (Rotate (-315) $ encontraIndiceLista1 38 l),desenhaObjetos t dist dime l]
desenhaObjetos (Disparo{posicaoDisparo = pos , direcaoDisparo = Noroeste , tipoDisparo = Bazuca , tempoDisparo = _ , donoDisparo = _}:t) dist dime l
        = Pictures [desenhaPosicao pos dist dime (Rotate (-135) $ encontraIndiceLista1 38 l),desenhaObjetos t dist dime l]
desenhaObjetos (Disparo{posicaoDisparo = pos , direcaoDisparo = _ , tipoDisparo = Bazuca , tempoDisparo = _ , donoDisparo = _}:t) dist dime l
        = Pictures [desenhaPosicao pos dist dime (Rotate (-225) $ encontraIndiceLista1 38 l),desenhaObjetos t dist dime l]
desenhaObjetos _ _ _ _ = Blank

desenhaMapa :: MapaJogo -> (Float,Float) -> Dimensao -> [Picture] -> Danos -> Picture
desenhaMapa m dis dime l l1 = Pictures [desenhaTerrenos Ar m dis dime l l1, desenhaTerrenos Agua m dis dime l l1,
                                    desenhaTerrenos Pedra m dis dime l l1, desenhaTerrenos Terra m dis dime l l1,
                                    desenhaTerrenos Explosao m dis dime l l1]

desenhaTerrenos :: Terrenos -> MapaJogo -> (Float,Float) -> Dimensao -> [Picture] -> Danos -> Picture
desenhaTerrenos terreno mapa dist dime l lDanos
    = case terreno of
        Ar -> Pictures (map (\h -> desenhaPosicao h dist dime (encontraIndiceLista1 5 l)) (procuraTerrenos mapa Ar))
        Terra -> Pictures (map (\h -> desenhaTerras h mapa dist dime l) (procuraTerrenos mapa Terra))
        Agua ->  Pictures (map (\h -> desenhaAguas h mapa dist dime l) (procuraTerrenos mapa Agua))
        Pedra -> Pictures (map (\h -> desenhaPosicao h dist dime (encontraIndiceLista1 4 l)) (procuraTerrenos mapa Pedra))
        Lava ->  Pictures (map (\h -> desenhaPosicao h dist dime (encontraIndiceLista1 3 l)) (procuraTerrenos mapa Lava))
        Explosao -> Pictures (map (\h -> desenhaPosicao h dist dime (encontraIndiceLista1 37 l)) (procuraTerrenos mapa Explosao)
            ++ map (\(pos,danos) -> desenhaPosicao pos dist dime (Color black 
                    (Scale 0.25 0.25 (Text (show danos)) ) ) ) lDanos )
        _ -> Blank


desenhaTerras :: Posicao -> MapaJogo -> (Float,Float) -> Dimensao -> [Picture] -> Picture
desenhaTerras (x,y) m dist dime l | ePosicaoValida (x-1,y) dime && encontraPosicaoMatriz1 (x-1,y) m == Ar 
                                        = desenhaPosicao (x,y) dist dime (encontraIndiceLista1 1 l)
                                  | otherwise
                                        = desenhaPosicao (x,y) dist dime (encontraIndiceLista1 0 l)
desenhaAguas :: Posicao -> MapaJogo -> (Float,Float) -> Dimensao -> [Picture] -> Picture
desenhaAguas (x,y) _ dist dime l = desenhaPosicao (x,y) dist dime (encontraIndiceLista1 2 l)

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

desenhaMenuInicial :: Worms -> Picture
desenhaMenuInicial (Worms {posrato = (mx,my), imagens = imgs, resolucao = InWindow _ (x,y) _}) =
    Pictures 
      [fundoMenu (floatY, floatX) (encontraIndiceLista1 21 imgs)
      , botaoImagem (scale escalaX escalaY (encontraIndiceLista1 23 imgs)) (0,0) (mx,my) (400*escalaX) (132*escalaY)
      , botaoImagem (scale escalaX escalaY (encontraIndiceLista1 24 imgs)) (0,-(132*escalaY)) (mx,my) (420*escalaX) (132*escalaY)
      , botaoImagem (scale escalaX escalaY (encontraIndiceLista1 25 imgs)) (0,-(264*escalaY)) (mx,my) (400*escalaX) (132*escalaY)
      , rectitulo (encontraIndiceLista1 22 imgs) (0,300) (floatX,floatY)
      
      ]
        where floatX = fromIntegral x
              floatY = fromIntegral y
              escalaX = floatX / 1920
              escalaY = floatY / 1080
desenhaMenuInicial _ = Blank


-- isto desenha TUDO do menu --
desenhaMenuJogo :: Worms -> Picture
desenhaMenuJogo (Worms {posrato = (mx,my), imagens = imgs, resolucao = InWindow _ (x,y) _}) =
    Pictures 
      [fundoMenu (floatY, floatX) (encontraIndiceLista1 21 imgs)
      , botaoImagem (scale escalaX escalaY (encontraIndiceLista1 18 imgs)) (-(350*escalaX),0) (mx,my) (400*escalaX) (132*escalaY)
      , botaoImagem (scale escalaX escalaY (encontraIndiceLista1 19 imgs)) (350*escalaX,0) (mx,my) (400*escalaX) (132*escalaY)
      , rectitulo (encontraIndiceLista1 20 imgs) (0,300) (floatX,floatY)
      , botaoImagem (scale escalaX escalaY (encontraIndiceLista1 26 imgs)) (880*escalaX,-(450*escalaY)) (mx,my) (160*escalaX) (132*escalaY)
      
      ]
    where floatX = fromIntegral x
          floatY = fromIntegral y
          escalaX = floatX / 1920
          escalaY = floatY / 1080
desenhaMenuJogo _ = Blank

desenhaMenuControlos :: Worms -> Picture
desenhaMenuControlos (Worms {posrato = (mx,my), imagens = imgs, resolucao = InWindow _ (x,y) _}) =
    Pictures 
      [fundoMenu (floatY, floatX) (encontraIndiceLista1 21 imgs)
      , rectitulo (encontraIndiceLista1 2 imgs) (0,300) (floatX,floatY)
      , botaoImagem (scale escalaX escalaY (encontraIndiceLista1 26 imgs)) (880*escalaX,-(450*escalaY)) (mx,my) (160*escalaX) (132*escalaY)
      ]
    where floatX = fromIntegral x
          floatY = fromIntegral y
          escalaX = floatX / 1920
          escalaY = floatY / 1080
desenhaMenuControlos _ = Blank

desenhaMenuCreditos :: Worms -> Picture
desenhaMenuCreditos (Worms {posrato = (mx,my), imagens = imgs, resolucao = InWindow _ (x,y) _}) =
    Pictures 
      [fundoMenu (floatY, floatX) (encontraIndiceLista1 21 imgs)
      , rectitulo (encontraIndiceLista1 3 imgs) (0,300) (floatX,floatY)
      , botaoImagem (scale escalaX escalaY (encontraIndiceLista1 26 imgs)) (880*escalaX,-(450*escalaY)) (mx,my) (160*escalaX) (132*escalaY)
      ]
        where floatX = fromIntegral x
              floatY = fromIntegral y
              escalaX = floatX / 1920
              escalaY = floatY / 1080
desenhaMenuCreditos _ = Blank

-- alberto , isto desenha o fundo--
fundoMenu :: (Float , Float) -> Picture -> Picture
fundoMenu (altura,largura) pic = Scale escalaX escalaY pic
  where
    escalaX = largura / larguraImagem
    escalaY = altura / alturaImagem
    larguraImagem = 1920    
    alturaImagem  = 1080
-- auto explicativo ?? desenha o rectangulo do titulo -- 
rectitulo :: Picture -> (Float, Float) -> (Float,Float) -> Picture
rectitulo pic (bx,by) (resX,resY) 
    = let scaleX = resX/1920
          scaleY = resY/1080
      in Scale scaleX scaleY (Translate bx by  pic) 

-- botoes , com imagens --                                          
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


--  verifica se o rato está dentro da area do botao --
dentrodoBotao :: (Float, Float) -> (Float, Float) -> Float -> Float -> Bool
dentrodoBotao (bx,by) (mx,my) w h =
  let hw = w / 2
      hh = h / 2
  in mx >= (bx - hw) && mx <= (bx + hw) && my >= (by - hh) && my <= (by + hh)
