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

-- Laboratorio 7 - Tipos Numerados

data Carrera = Matematica | Fisica | Computacion | Astronomia
 deriving Show
-- si esto GHCi no sabe cómo convertir tu tipo de dato Carrera a texto para 
-- mostrarlo en la consola. la consola intenta imprimir el resultado usando la función print, 
-- la cual exige que el tipo de dato pertenezca a la clase Show.
titulo :: Carrera -> String
titulo Matematica = "Matematica"
titulo Fisica = "Fisica"
titulo Computacion = "Computacion"
titulo Astronomia = "Astronomia"


-- definicion del tipo nota basica con sus constructores
data NotaBasica = Do | Re | Mi | Fa| Sol | La | Si
 deriving (Eq, Show, Ord, Bounded)

-- funcion que relaciona las notas en cifrado latino con el cifrado americano 
-- (o sistema de notacion anglosajon)
-- definicion por pattern mattching
cifradoAmericano :: NotaBasica -> Char
cifradoAmericano Do = 'C'
cifradoAmericano Re = 'D'
cifradoAmericano Mi = 'E'
cifradoAmericano Fa = 'F'
cifradoAmericano Sol = 'G'
cifradoAmericano La = 'A'
cifradoAmericano Si = 'B'

cifradoLatino :: Char -> NotaBasica
cifradoLatino 'C'= Do
cifradoLatino 'D'= Re
cifradoLatino 'E'= Mi
cifradoLatino 'F'= Fa
cifradoLatino 'G'= Sol
cifradoLatino 'A'= La
cifradoLatino 'B'= Si

-- Laboratorio 8 - Clases de tipos
-- Sin equipar al tipo de datos NotaBasica con un medio (u operador) de equivalencia
-- no podremos ejecutar por ejemplo Do==Do
-- haciendo al tipo miembro de la clase Ord podemos hacer Do < Re ?
-- haciendo al tipo miembro de la clase Bounded podemos hacer minBounded::NotaBasica y max
-- asi indicamos al interprete que infiera automaticamente la definicion completa de 
-- la clase cifraAmericano

-------------------------------------------

-- Laboratorio 9 - polimorfismo

sumatoriaLista :: [Int]->Int
sumatoriaLista []=0
sumatoriaLista (x:xs) = x + sumatoriaLista xs

-- polimorfismo parametrico sirve para generalizar el tipo de parametros a tomar
-- usar a como nombre generico de tipo es muy amplio, no restringe nada
-- por ello no sabe sumar (+) cualquier cosa salvo los numeros del tipo
-- Int, Integer, Float y Doble. La manera de incorporar esta restriccion es
-- hacer que la funcion tenga un tipo Num
-- sumatoriaLista' :: [a]->a
sumatoriaLista' :: Num a => [a]->a
sumatoriaLista' [] = 0
sumatoriaLista' (x:xs) = x + sumatoriaLista' xs

-- menor valor de una lista de tipo a recursiva
--minimoElemento :: Num a => [a]->a
minimoElemento1 :: Ord a => [a]->a
-- Para encontrar el menor valor de una lista polimórfica [a], necesitas la 
-- restricción de clase Ord a => en lugar de Num a =>.
-- la solución en Haskell es especificar que el tipo a sea ordenable (Ord), lo que 
-- habilita <, >, <=, >= y la función min, sin obligar a que a sea un número.
-- considerando entonces que tenemos la funcion nativa min hacemos 1:
minimoElemento1 [x]= x
minimoElemento1 (x:xs) = min x (minimoElemento1 xs)

-- implementacion 2 con guardas
minimoElemento2 [x]= x
minimoElemento2 (x:xs)
 | x < minimoElemento2 xs = x
 | otherwise = minimoElemento2 xs
--aqui no podria hacer x+1 porque no precisamente es numerico a y a+1 no se sabe
-- x:[] el minimoElemento de la lista [x] es x
-- y:[x] el minimoElemento de la lista [y,x] es x si x<y o y si y<x
-- para [z,y,x] hago z < minimoElemento([y,x])

-- implemenacion 3 con Bounded (para cubrir []):
-- si se exige que minimoElemento [] devuelva algo (el elemento neutro 
-- del mínimo), hay que agregar ambas restricciones:
minimoElemento3 :: (Ord a, Bounded a) => [a] -> a
minimoElemento3 []     = maxBound
minimoElemento3 (x:xs) = min x (minimoElemento3 xs)
-- (Se usa maxBound en la lista vacía porque cualquier elemento x de la 
-- lista será menor o igual a maxBound, haciendo que min x maxBound sea
-- siempre x).

--Uso de la fucion minimoElementoX para determinar la nota mas grave de una melodia:
--ghci> minimoElemento3 [Fa,La,Mi,Do,Re]
--Do
-- La funcion anterior la puedo reescribir usando un sinonimo de tipo:
type Melodia = [NotaBasica]
-- y especificando la funcion mediante una llamada directa a la funcion 
-- polimorfica minimoElementoX 
notaMasGrave :: Melodia -> NotaBasica
notaMasGrave m = minimoElemento1 m 
--ghci> notaMasGrave [Fa,La,Mi,Sol]
--Mi

-- Laboratorio 10
-- Sinonimos de tipo.
-- Tipos algebraicos (cuyos constructores tiene parametros)
-- Estos parametros permiten agregar informacion generando potencialmente
-- infinitos valores dentro del tipo. Ejemplo para el caso deportistas:

-- Son sinónimos de tipo:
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

-- Sinónimo - caso un nuevo tipo basado en otro sinonimo (no tipo nativo)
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
