--implementacion de elem o pertenece
pert :: Eq a => a -> [a] -> Bool
pert _ [] = False
pert e (x:xs)
  | e == x    = True
  | otherwise = pert e xs

--length reimplementacion
tam :: [a] -> Int
tam [] = 0
tam (x:xs) = 1 + tam (xs)

--tail reimplementacion
cola :: [a] -> [a]
cola (_:xs) = xs
cola []     = [] --ojo con esta espec

-- < Sum i  : 0<=i<#xs : tam.(xs!i) >
-- suma de los tamaños de cada subsegmento inicial de la lista

sum_tam_sub_segm_i :: [Int] -> Int
sum_tam_sub_segm_i xs
 | xs==[] = 0
-- | xs==[x] = 1
 | otherwise = tam xs + sum_tam_sub_segm_i (cola xs) -- debia sumar el tamanio no uno

-- confusion fue mezclar sintaxis de pattern matching con guardas

-------------------------------------------


-- Sinónimos de tipo
type Altura = Int
type NumCamiseta = Int

-- Tipos algebraicos sin parámetros (enumerados)
data Zona = Arco | Defensa | Mediocampo | Delantera
  deriving (Show, Eq)

data TipoReves = DosManos | UnaMano
  deriving (Show, Eq)

data Modalidad = Carretera | Pista | Monte | BMX
  deriving (Show, Eq)

data PiernaHabil = Izquierda | Derecha
  deriving (Show, Eq)

-- Sinónimo
type ManoHabil = PiernaHabil

-- Deportista es un tipo algebraico con constructores paramétricos
data Deportista = Ajedrecista
                | Ciclista Modalidad
                | Velocista Altura
                | Tenista TipoReves ManoHabil Altura
                | Futbolista Zona NumCamiseta PiernaHabil Altura
  deriving (Show, Eq)

contar_velocistas :: [Deportista] -> Int
contar_velocistas [] = 0
contar_velocistas (Velocista _ : xs) = 1 + contar_velocistas xs
contar_velocistas (_ : xs) = contar_velocistas xs 
--no suma nada en caso de otros deportistas pero es necesaria esta linea
--porque la lista de entradas tiene deportistas de todas las clases


contar_futbolistas :: [Deportista] -> Zona -> Int
contar_futbolistas [] _ = 0
contar_futbolistas (Futbolista Arco _ _ _ : xs) Arco = 1 + contar_futbolistas xs Arco
contar_futbolistas (Futbolista Defensa _ _ _ : xs) Defensa = 1 + contar_futbolistas xs Defensa
contar_futbolistas (Futbolista Mediocampo _ _ _ : xs) Mediocampo = 1 + contar_futbolistas xs Mediocampo
contar_futbolistas (Futbolista Delantera _ _ _ : xs) Delantera = 1 + contar_futbolistas xs Delantera
contar_futbolistas (_ : xs) z = contar_futbolistas xs z
-- este ultimo es un comodin que hace pasar al siguiente sin contar nada.
