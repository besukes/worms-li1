module Eventos where

import Graphics.Gloss.Interface.Pure.Game

import Worms
import Labs2025_1
import Auxiliares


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


-- | Função que altera o estado do jogo no Gloss.
reageEventos :: Event -> Worms -> Worms
reageEventos (EventKey (Char 'w') Down _ _) (Worms {estadoWorms = estado@Estado{minhocasEstado=lMe,objetosEstado=lOb,mapaEstado=mapa} ,resolucao = res,
                                                            framerate = fr, gravidade = g ,imagens = l,jogador = n , tempo = t
                                                           } 
             ) | podeJogarMinhoca = 
                    if ePosicaoEstadoLivre novaPos estado && not(ePosicaoEstadoLivre (movePosicao Sul pos) estado) then
                            Worms {estadoWorms = Estado{minhocasEstado= atualizaIndiceLista n novaMinhoca lMe,objetosEstado=lOb,mapaEstado=mapa} ,resolucao = res,
                                    framerate = fr, gravidade = g ,imagens = l,jogador = novoJogador , tempo = 0}
                    else Worms {estadoWorms = Estado{minhocasEstado=lMe,objetosEstado=lOb,mapaEstado=mapa} ,resolucao = res,
                                                            framerate = fr, gravidade = g ,imagens = l,jogador = novoJogador , tempo = 0}
               | otherwise = Worms {estadoWorms = Estado{minhocasEstado=lMe,objetosEstado=lOb,mapaEstado=mapa} ,resolucao = res,
                                        framerate = fr, gravidade = g ,imagens = l,jogador = novoJogador , tempo = 0} 
                        where novaPos = movePosicao Norte pos
                              pos = encontraPosicao minhoca
                              novoJogador = if n+1 == length lMe then 0 else n+1
                              novaMinhoca = alteraPosMinhoca novaPos minhoca
                              (minhoca,podeJogarMinhoca) = podeJogar (encontraIndiceLista n lMe)
reageEventos (EventKey (Char 'a') Down _ _) (Worms {estadoWorms = estado@Estado{minhocasEstado=lMe,objetosEstado=lOb,mapaEstado=mapa} ,resolucao = res,
                                                            framerate = fr, gravidade = g ,imagens = l,jogador = n , tempo = 0
                                                           } 
             ) | podeJogarMinhoca = 
                    if ePosicaoEstadoLivre novaPos estado && not(ePosicaoEstadoLivre (movePosicao Sul pos) estado) then
                            Worms {estadoWorms = Estado{minhocasEstado= atualizaIndiceLista n novaMinhoca lMe,objetosEstado=lOb,mapaEstado=mapa} ,resolucao = res,
                                    framerate = fr, gravidade = g ,imagens = l,jogador = novoJogador , tempo = 0        }
                    else Worms {estadoWorms = Estado{minhocasEstado=lMe,objetosEstado=lOb,mapaEstado=mapa} ,resolucao = res,
                                                            framerate = fr, gravidade = g ,imagens = l,jogador = novoJogador, tempo = 0}
               | otherwise = Worms {estadoWorms = Estado{minhocasEstado=lMe,objetosEstado=lOb,mapaEstado=mapa} ,resolucao = res,
                                        framerate = fr, gravidade = g ,imagens = l,jogador = novoJogador, tempo = 0} 
                        where novaPos = movePosicao Oeste (encontraPosicao minhoca)
                              pos = encontraPosicao minhoca
                              novoJogador = if n+1 == length lMe then 0 else n+1
                              novaMinhoca = alteraPosMinhoca novaPos minhoca
                              (minhoca,podeJogarMinhoca) = podeJogar (encontraIndiceLista n lMe)
reageEventos (EventKey (Char 'd') Down _ _) (Worms {estadoWorms = estado@Estado{minhocasEstado=lMe,objetosEstado=lOb,mapaEstado=mapa} ,resolucao = res,
                                                            framerate = fr, gravidade = g ,imagens = l,jogador = n , tempo = 0
                                                           } 
             ) | podeJogarMinhoca = 
                    if ePosicaoEstadoLivre novaPos estado && not(ePosicaoEstadoLivre (movePosicao Sul pos) estado) then
                            Worms {estadoWorms = Estado{minhocasEstado= atualizaIndiceLista n novaMinhoca lMe,objetosEstado=lOb,mapaEstado=mapa} ,resolucao = res,
                                    framerate = fr, gravidade = g ,imagens = l,jogador = novoJogador , tempo = 0}
                    else Worms {estadoWorms = Estado{minhocasEstado=lMe,objetosEstado=lOb,mapaEstado=mapa} ,resolucao = res,
                                                            framerate = fr, gravidade = g ,imagens = l,jogador = novoJogador , tempo = 0}
               | otherwise = Worms {estadoWorms = Estado{minhocasEstado=lMe,objetosEstado=lOb,mapaEstado=mapa} ,resolucao = res,
                                        framerate = fr, gravidade = g ,imagens = l,jogador = novoJogador,tempo = 0} 
                        where novaPos = movePosicao Este pos
                              pos = encontraPosicao minhoca
                              novoJogador = if n+1 == length lMe then 0 else n+1
                              novaMinhoca = alteraPosMinhoca novaPos minhoca
                              (minhoca,podeJogarMinhoca) = podeJogar (encontraIndiceLista n lMe)
reageEventos _ e = e
