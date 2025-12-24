module Eventos where

import Graphics.Gloss.Interface.Pure.Game

import Worms
import Labs2025_1
import Auxiliares
import Tarefa3Nova
import Desenhar 

podeJogar :: Maybe Minhocas -> (Minhocas,Bool)
podeJogar Nothing = (Minhoca{posicaoMinhoca= Just (-1,-1),vidaMinhoca=Morta,dinamiteMinhoca=0,bazucaMinhoca=0,
                     jetpackMinhoca=0,escavadoraMinhoca=0,minaMinhoca=0,laserMinhoca=0,pocaoMinhoca=0,nuke=0},False)
podeJogar (Just minhoca@Minhoca{posicaoMinhoca= pos,vidaMinhoca= vida,dinamiteMinhoca=m1,bazucaMinhoca=m2,
            jetpackMinhoca=m3,escavadoraMinhoca=m4,minaMinhoca=m5,laserMinhoca=m6,pocaoMinhoca=m7,nuke=m8})
    | pos == Nothing || vida == Morta = (minhoca,False)
    | otherwise = (Minhoca{posicaoMinhoca= pos,vidaMinhoca=vida,dinamiteMinhoca=m1,
                      bazucaMinhoca=m2,jetpackMinhoca=m3,escavadoraMinhoca=m4,minaMinhoca=m5,laserMinhoca=m6,pocaoMinhoca=m7,nuke=m8},True)
alteraPosMinhoca :: Posicao -> Minhocas -> Minhocas
alteraPosMinhoca pos Minhoca{posicaoMinhoca= _,vidaMinhoca= vida,dinamiteMinhoca=m1,bazucaMinhoca=m2,
            jetpackMinhoca=m3,escavadoraMinhoca=m4,minaMinhoca=m5,laserMinhoca=m6,pocaoMinhoca=m7,nuke=m8}
        =  Minhoca{posicaoMinhoca= Just pos,vidaMinhoca= vida,dinamiteMinhoca=m1,bazucaMinhoca=m2,
            jetpackMinhoca=m3,escavadoraMinhoca=m4,minaMinhoca=m5,laserMinhoca=m6,pocaoMinhoca=m7,nuke=m8}

reageEventos :: Event -> Worms -> Worms
-- Este eventMotion é para saber a posição do rato na tela , mais uma vez , é para ficar bonito , podemos tirar
reageEventos (EventMotion (mx,my)) ws = ws { posrato = (mx,my) }
reageEventos (EventKey (MouseButton LeftButton) Up _ (mx,my)) ws@(Worms {tela = MenuInicial}) 
    | dentrodoBotao (0,0) (mx,my) 400 132 = ws { tela = MenuJogo }       
    | dentrodoBotao (0,-132)  (mx,my) 420 132 = ws { tela = MenuControlos }  
    | dentrodoBotao (0,-264)  (mx,my) 400 132 = ws { tela = MenuCreditos }  
    | otherwise = ws
reageEventos (EventKey (MouseButton LeftButton) Up _ (mx,my)) ws@(Worms {tela = MenuControlos}) 
    | dentrodoBotao (880,-450) (mx,my) 160 132 = ws { tela = MenuInicial }       
    | otherwise = ws
reageEventos (EventKey (MouseButton LeftButton) Up _ (mx,my)) ws@(Worms {tela = MenuCreditos}) 
    | dentrodoBotao (880,-450) (mx,my) 160 132 = ws { tela = MenuInicial }       
    | otherwise = ws
--Esta função Eventkey M2 up é para quando clicas , se estiveres com o rato no botão , abres o modo de jogo--
reageEventos (EventKey (MouseButton LeftButton) Up _ (mx,my)) ws@(Worms {tela = MenuJogo}) 
    | dentrodoBotao (-350,0) (mx,my) 400 132 = ws { tela = PVP }       
    | dentrodoBotao (350,0)  (mx,my) 400 132 = ws { tela = Bots }  
    | dentrodoBotao (880,-450) (mx,my) 160 132 = ws { tela = MenuInicial }
    | otherwise = ws

reageEventos (EventKey (Char d) Down _ _) w@(Worms {estadoWorms = estado@Estado{minhocasEstado=lMe,objetosEstado=lOb,mapaEstado=mapa} ,resolucao = res,
                                                    framerate = fr, gravidade = g ,imagens = l,jogador = n , tempo = _,turno=t , tela=te , posrato = (x,y)
                                                   }) 
                | notElem d lChar = w
                | podeJogarMinhoca && t <= 0 = 
                    if ePosicaoEstadoLivre novaPos estado && not(ePosicaoEstadoLivre (movePosicao Sul pos) estado) then
                            Worms {estadoWorms = Estado{minhocasEstado= atualizaIndiceLista n novaMinhoca lMe,objetosEstado=lOb,mapaEstado=mapa} ,resolucao = res,
                                    framerate = fr, gravidade = g ,imagens = l,jogador = novoJogador , tempo = 0 ,turno=2, tela=te, posrato = (x,y)}
                    else Worms {estadoWorms = avancaEstado Estado{minhocasEstado=lMe,objetosEstado=lOb,mapaEstado=mapa} ,resolucao = res,
                                                            framerate = fr, gravidade = g ,imagens = l,jogador = novoJogador, tempo = 0,turno=0, tela=te, posrato = (x,y)}
               | t==0 = Worms {estadoWorms = avancaEstado Estado{minhocasEstado=lMe,objetosEstado=lOb,mapaEstado=mapa} ,resolucao = res,
                                                            framerate = fr, gravidade = g ,imagens = l,jogador = novoJogador, tempo = 0,turno=0, tela=te, posrato = (x,y)}
               | otherwise = Worms {estadoWorms = Estado{minhocasEstado=lMe,objetosEstado=lOb,mapaEstado=mapa} ,resolucao = res,
                                        framerate = fr, gravidade = g ,imagens = l,jogador = n, tempo = 0,turno=t-1 , tela=te, posrato = (x,y)} 
                        where novaPos = movePosicao dir (encontraPosicao minhoca)
                              pos = encontraPosicao minhoca
                              novoJogador = if n+1 == length lMe then 0 else n+1
                              novaMinhoca = alteraPosMinhoca novaPos minhoca
                              (minhoca,podeJogarMinhoca) = podeJogar (encontraIndiceLista n lMe)
                              dir :: Direcao = case d of
                                                  'w' -> Norte
                                                  'a' -> Oeste
                                                  'd' -> Este
                                                  'q' -> Noroeste
                                                  'e' -> Nordeste
                                                  'z' -> Sudoeste
                                                  _ -> Sudeste
                              lChar = ['w','a','d','q','e','z']


reageEventos _ e = e


