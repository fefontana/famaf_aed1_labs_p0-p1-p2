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

-- Ajedrecista (que no lleva ningún dato extra)
-- los demás constructores necesitan recibir parámetros (argumentos) 
-- para poder existir. Funcionan como pequeñas cajas que guardan información adentro:
-- Para crear un Ciclista, hay que pasarle una Modalidad 
-- (ej. Ciclista Ruta).

-- Programar funciones que por ejemplo reciban un Deportista, 
-- requiere usar pattern matching poniendo paréntesis alrededor del 
-- constructor y sus parámetros para "abrir la caja" y leer los datos 
-- de adentro. En este caso la lista de deportistas se analiza en este orden:
-- Tomo la cabeza la lista, si coincide con un velocista cuento y sigo
-- recursivamente; si no coincide con velocista no hace nada mas que
-- seguir con el proximo. Notar que esto se hace escribiendo este patron
-- al final y _ representa cualquiera por lo si estuviera al ppio se
-- come todo.
contar_velocistas :: [Deportista] -> Int
contar_velocistas [] = 0
contar_velocistas (Velocista _ : xs) = 1 + contar_velocistas xs
contar_velocistas (_ : xs) = contar_velocistas xs 
--no suma nada en caso de otros deportistas pero es necesaria esta linea
--porque la lista de entradas tiene deportistas de todas las clases


--ghci> messi= Futbolista Delantera 10 Izquierda 170
--ghci> contar_futbolistas [messi] Delantera 
--1
contar_futbolistasPorZona :: [Deportista] -> Zona -> Int
contar_futbolistasPorZona [] _ = 0
contar_futbolistasPorZona (Futbolista Arco _ _ _ : xs) Arco = 1 + contar_futbolistasPorZona xs Arco
contar_futbolistasPorZona (Futbolista Defensa _ _ _ : xs) Defensa = 1 + contar_futbolistasPorZona xs Defensa
contar_futbolistasPorZona (Futbolista Mediocampo _ _ _ : xs) Mediocampo = 1 + contar_futbolistasPorZona xs Mediocampo
contar_futbolistasPorZona (Futbolista Delantera _ _ _ : xs) Delantera = 1 + contar_futbolistasPorZona xs Delantera
contar_futbolistasPorZona (_ : xs) z = contar_futbolistasPorZona xs z
-- este ultimo es un comodin que hace pasar al siguiente sin contar nada.


--ghci> Arco
--Arco
--ghci> a1 = Arco
--ghci> a2 = Arco
--ghci> a1 == a2
--True
-- Como se derivo Eq en Zona,  se puede simplificar las cuatro líneas repetidas de codigo
-- en contar_futbolistas en una sola usando una guarda:

contar_futbolistas :: [Deportista] -> Zona -> Int
contar_futbolistas [] _ = 0
contar_futbolistas (Futbolista z1 _ _ _ : xs) z2
  | z1 == z2  = 1 + contar_futbolistas xs z2
  | otherwise = contar_futbolistas xs z2
contar_futbolistas (_ : xs) z = contar_futbolistas xs z

-- El tipo del constructor Ciclista es Modalidad -> Deportista.
-- En Haskell, los constructores con parámetros funcionan exactamente igual que una función:
-- reciben los argumentos definidos en su declaración (en este caso, una Modalidad) y devuelven 
-- un valor del tipo algebraico al que pertenecen (Deportista).
--ghci> :t Ciclista 
--Ciclista :: Modalidad -> Deportista
--ghci> c1 = Ciclista 
--ghci> :t c1
--c1 :: Modalidad -> Deportista
--ghci> c1 = Ciclista BMX
--ghci> :t c1
--c1 :: Deportista

-- filter es una función de orden superior en Haskell que recorre una lista y devuelve 
-- una nueva lista únicamente con los elementos que cumplen una condición.
-- filter :: (a -> Bool) -> [a] -> [a]
-- Primer argumento (a -> Bool): Una función (llamada predicado) que toma un elemento de la lista y devuelve True (si pasa el filtro) o False (si se descarta).
-- Segundo argumento [a]: La lista original de elementos.
-- Resultado [a]: Una lista nueva del mismo tipo, conservando el orden original pero solo con los elementos que dieron True.

-- La idea ahora es poder hacer uso de filter con una funcion auxiliar esFutbolistaDeZona
-- para reescribir la funcion contar_futbolistas
-- filter (esFutbolistaDeZona z) xs:

esFutbolistaDeZona :: Zona -> Deportista -> Bool
esFutbolistaDeZona zonaBuscada (Futbolista zonaDeportista _ _ _) = zonaBuscada == zonaDeportista
esFutbolistaDeZona _ _ = False

contar_futbolistasConFilter :: [Deportista] -> Zona -> Int
contar_futbolistasConFilter xs z = length (filter (esFutbolistaDeZona z) xs)

--ghci> messi= Futbolista Delantera 10 Izquierda 170
--ghci> c1 = Ciclista BMX
--ghci> contar_futbolistasConFilter [c1,messi] Delantera
--1
--ghci> filter (esFutbolistaDeZona Delantera) [c1,messi]
--[Futbolista Delantera 10 Izquierda 170]