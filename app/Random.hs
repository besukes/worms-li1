module Random where 
import Worms
import Labs2025_1
type Random a = a
type Limite = Int

-- Modulo não utilizado mas seria para questões de gerar números aleatoriamente


randomPosGen :: [Posicao] -> Int -> Posicao
randomPosGen l n = encontraIndiceLista1 n l

geraChave :: Worms -> Random Int
geraChave Worms{estadoWorms = Estado{objetosEstado=ob,mapaEstado=m},framerate = fr,jogador=j,turno=tur,
   jogadasNoTurno = l , listaDanos = u,gifMinhoca = gif , supplyDrop = t ,randomN = chave1}
     | fr >= 60 = if chave2<0 then chave2*(-1) else chave2
     | otherwise = if chave3<0 then chave3*(-1) else chave3
        where (dim1,dim2) = dimensaoMatriz m
              chave2 = if gif==1 then t*fr + chave1 + tur + j - dim1 - dim2 + gif
                        else chave1 + length l - tur + div fr 100 + length ob
              chave3 = chave1 + j -length u + gif*length ob + chave1 - length l - tur + div fr 3

randomNumGen :: Random Int -> Limite -> Random Int
randomNumGen chave lim 
        | chave >= lim = if even chave then randomNumGen (div chave 2) lim
                         else randomNumGen (chave*3 +1) lim
        | otherwise = chave