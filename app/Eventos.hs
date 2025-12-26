module Eventos where

import Graphics.Gloss.Interface.Pure.Game

import Worms
import Labs2025_1
import Auxiliares
import Desenhar 

podeJogar :: Maybe Minhocas -> (Minhocas,Bool)
podeJogar Nothing = (Minhoca{posicaoMinhoca= Just (-1,-1),vidaMinhoca=Morta,dinamiteMinhoca=0,bazucaMinhoca=0,
                     jetpackMinhoca=0,escavadoraMinhoca=0,minaMinhoca=0,laserMinhoca=0,pocaoMinhoca=0,nuke=0,
                     direcaoMinhoca=Este},False)
podeJogar (Just minhoca@Minhoca{posicaoMinhoca= pos,vidaMinhoca= vida,dinamiteMinhoca=m1,bazucaMinhoca=m2,
            jetpackMinhoca=m3,escavadoraMinhoca=m4,minaMinhoca=m5,laserMinhoca=m6,pocaoMinhoca=m7,nuke=m8,
            direcaoMinhoca=dir})
    | pos == Nothing || vida == Morta = (minhoca,False)
    | otherwise = (Minhoca{posicaoMinhoca= pos,vidaMinhoca=vida,dinamiteMinhoca=m1,
                      bazucaMinhoca=m2,jetpackMinhoca=m3,escavadoraMinhoca=m4,minaMinhoca=m5,laserMinhoca=m6,
                      pocaoMinhoca=m7,nuke=m8,direcaoMinhoca=dir},True)
atualizaDirecaoMinhoca :: Direcao -> Minhocas -> Minhocas
atualizaDirecaoMinhoca dir Minhoca{posicaoMinhoca= pos,vidaMinhoca=vida,dinamiteMinhoca=m1,
                      bazucaMinhoca=m2,jetpackMinhoca=m3,escavadoraMinhoca=m4,minaMinhoca=m5,
                      laserMinhoca=m6,pocaoMinhoca=m7,nuke=m8,direcaoMinhoca=_}
    = Minhoca{posicaoMinhoca= pos,vidaMinhoca=vida,dinamiteMinhoca=m1,
              bazucaMinhoca=m2,jetpackMinhoca=m3,escavadoraMinhoca=m4,minaMinhoca=m5,
              laserMinhoca=m6,pocaoMinhoca=m7,nuke=m8,direcaoMinhoca=dir}

reageEventos :: Event -> Worms -> Worms
reageEventos (EventKey (Char '2') Down _ _) w@Worms { tela = Bots , arma = AndarJ } = w { tela = Bots , arma = BazucaJ }
reageEventos (EventKey (Char '2') Down _ _) w@Worms { tela = Bots , arma = BazucaJ } = w { tela = Bots , arma = DinamiteJ }
reageEventos (EventKey (Char '2') Down _ _) w@Worms { tela = Bots , arma = DinamiteJ } = w { tela = Bots , arma = MinaJ }
reageEventos (EventKey (Char '2') Down _ _) w@Worms { tela = Bots , arma = MinaJ } = w { tela = Bots , arma = JetpackJ }
reageEventos (EventKey (Char '2') Down _ _) w@Worms { tela = Bots , arma = JetpackJ } = w { tela = Bots , arma = EscavadoraJ }
reageEventos (EventKey (Char '2') Down _ _) w@Worms { tela = Bots , arma = EscavadoraJ } = w { tela = Bots , arma = AndarJ }


-- Este eventMotion é para saber a posição do rato na tela , mais uma vez , é para ficar bonito , podemos tirar
reageEventos (EventMotion (mx,my)) ws = ws { posrato = (mx,my) }
reageEventos (EventKey (MouseButton LeftButton) Up _ (mx,my)) ws@(Worms {tela = MenuInicial , resolucao = InWindow _ (x,y) _}) 
    | dentrodoBotao (0,0) (mx,my) (400*escalaX) (132*escalaY) = ws { tela = MenuJogo }       
    | dentrodoBotao (0,-(132*escalaY))  (mx,my) (420*escalaX) (132*escalaY) = ws { tela = MenuControlos }  
    | dentrodoBotao (0,-(264*escalaY))  (mx,my) (400*escalaX) (132*escalaY) = ws { tela = MenuCreditos }  
    | otherwise = ws
 where escalaX = fromIntegral x / 1920
       escalaY = fromIntegral y / 1080
reageEventos (EventKey (MouseButton LeftButton) Up _ (mx,my)) ws@(Worms {tela = MenuControlos , resolucao = InWindow _ (x,y) _}) 
    | dentrodoBotao (880*escalaX,-(450*escalaY)) (mx,my) (160*escalaX) (132*escalaY) = ws { tela = MenuInicial }       
    | otherwise = ws
 where escalaX = fromIntegral x / 1920
       escalaY = fromIntegral y / 1080
reageEventos (EventKey (MouseButton LeftButton) Up _ (mx,my)) ws@(Worms {tela = MenuCreditos , resolucao = InWindow _ (x,y) _}) 
    | dentrodoBotao (880*escalaX,-(450*escalaY)) (mx,my) (160*escalaX) (132*escalaY) = ws { tela = MenuInicial }       
    | otherwise = ws
 where escalaX = fromIntegral x / 1920
       escalaY = fromIntegral y / 1080
--Esta função Eventkey M2 up é para quando clicas , se estiveres com o rato no botão , abres o modo de jogo--
reageEventos (EventKey (MouseButton LeftButton) Up _ (mx,my)) ws@(Worms {tela = MenuJogo , resolucao = InWindow _ (x,y) _ , arma = _}) 
    | dentrodoBotao (-(350*escalaX),0) (mx,my) (400*escalaX) (132*escalaY) = ws { tela = PVP , arma = AndarJ }       
    | dentrodoBotao (350*escalaX,0)  (mx,my) (400*escalaX) (132*escalaY) = ws { tela = Bots , arma = AndarJ }  
    | dentrodoBotao (880*escalaX,-(450*escalaY)) (mx,my) (160*escalaX) (132*escalaY) = ws { tela = MenuInicial }
    | otherwise = ws
 where escalaX = fromIntegral x / 1920
       escalaY = fromIntegral y / 1080
reageEventos (EventKey (Char d) Down _ _) 
    w@(Worms {estadoWorms = estado@Estado{minhocasEstado=lMe,objetosEstado=lOb,mapaEstado=mapa} ,resolucao = res,
        framerate = fr,imagens = l,jogador = n , tempo = temp,turno=t , tela=te , 
        posrato = (x,y),jogadasNoTurno = jogadas ,listaDanos=lDanos , arma = AndarJ}) 
            | elem d lChar && podeJogarMinhoca && ePosicaoEstadoLivre novaPos estado
                && not(ePosicaoEstadoLivre posAbaixo estado) && ePosicaoValida posAbaixo (dimensaoMatriz mapa) = 
                        Worms {estadoWorms = Estado{minhocasEstado=novaLista,objetosEstado=lOb,mapaEstado=mapa} ,resolucao = res,
                            framerate = fr,imagens = l,jogador = n , tempo = temp,turno=t , 
                            tela=te , posrato = (x,y),jogadasNoTurno = Move dir:jogadas,
                            listaDanos=lDanos, arma = AndarJ}
            | otherwise = w
                        where novaPos = movePosicao dir (encontraPosicao minhoca)
                              posAbaixo = movePosicao Sul pos
                              pos = encontraPosicao minhoca
                              (minhoca,podeJogarMinhoca) = podeJogar (encontraIndiceLista n lMe)
                              dir :: Direcao = case d of
                                                  'w' -> Norte
                                                  'a' -> Oeste
                                                  'd' -> Este
                                                  'q' -> Noroeste
                                                  'e' -> Nordeste
                                                  'z' -> Sudoeste
                                                  _ -> Sudeste
                              lChar = ['w','a','d','q','e','z','c',
                                       'W','A','D','Q','E','Z','C']
                              novaLista = atualizaIndiceLista n novaMinhoca lMe
                              novaMinhoca = atualizaDirecaoMinhoca dir minhoca
reageEventos _ e = e


