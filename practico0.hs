--Observar el problema en la definicion de la funcion pert.
--realmente no sabe como comparar que dos elementos cualesquiera sean iguales
--porque comparar numeros si sabe, o letras/palabras tambien porque usa el
--orden lexicografico como relacion de orden
--
--Si solo se tratara de comprar enteros bastaria con la siguiente firma o signature
--pert :: Int -> [Int] -> Bool
--pero en el caso polimorfico la solucion es hacer pertenecer la funcion
--a la clase de tipos Eq

--veamos esto:

--Haskell es un lenguaje tipado.
--su sistema de tipos es estatico de modo que el tipo de cualquier expresion
--se conoce en tiempo de compilacion resultando en codigo mas seguro.
--
--Ej un programa que intente hacer 2/True captura este error en tiempo de 
--compilacion en lugar de que el programa falle en tiempo de ejecucion.
--
--El hecho de que en Haskell todo tiene un tipo, le permite al compilador
--razonar sobre el programa antes de compilarlo.
--
--Ademas Haskell posee inferencia de tipos en vez de tipado manifiesto o
--anotacion explisita de tipos donde se declara manualmente el tipo de cada
--variable, parametro o funcion en el codigo.
--
--Ej en C: int x = 5
--
--En haskell es el compilador quien trabaja en la inferencia ya que deduce 
--automáticamente los tipos analizando cómo se usan los valores y las 
--funciones en el código.
--Por ejemplo escribir lo siguiente sin declarar su tipo: 
--doble x = x * 2
--GHC deduce por sí solo que su firma es Num a => a -> a.
--
--Aunque Haskell tiene inferencia completa, escribir las firmas de tipo 
--(como esCero :: Int -> Bool) se considera una buena práctica para documentar 
--el código y ayudar al compilador a dar mejores mensajes de error.
--
--En Haskell una clase de tipos es una especie de interfaz que define 
--un comportamiento. No son como las clases de los lenguajes OO.
--Un tipo en Haskell puede ser una instancia de esa clase de tipos si soporta 
--ese comportamiento. 
--Ejemplo: El tipo Int es una instancia de la clase Eq, ya que la clase de 
--tipos Eq define el comportamiento de cosas que se pueden equiparar. 
--
--No es posible hacer una función polimórfica (para cualquier tipo a) que compruebe pertenencia en una lista sin la restricción Eq a o sin pasarle una función de comparación.
--Para saber si un elemento está adentro de una lista, Haskell necesita algún mecanismo para comparar si dos valores son iguales. Sin embargo, tenés dos alternativas para escribir la firma sin poner Eq a =>:
--1. Usar un tipo concreto (por ejemplo, Int o Char)
--Si tu función trabaja solo con un tipo específico que ya sabe compararse por igualdad, no necesitás escribir Eq en la firma:
--2. Pasar la función de igualdad como parámetro (Orden superior)
--Si querés que funcione para cualquier tipo a (incluso tipos que no tienen Eq, como funciones) sin usar la clase de tipos Eq, podés recibir como primer argumento una función (a -> a -> Bool) que diga cómo comparar dos elementos:
--
--pert :: a -> [a] -> Bool
pert :: (Eq a) => a -> [a] -> Bool
pert _ [] = False
pert e (x:xs)
  | e == x    = True
  | otherwise = pert e xs

-- Notar que en la definicion NO usamos un tipo real
-- usamos una varible de tipo
-- a representa el tipo de un parametro de cualquier tipo
-- [a] representa el tipo de un parametro o el tipo de devuelve la funcion.
-- es como el tipo generico de otros lenguajes
-- Una funcion asi definida con variables de tipo se denomina polimorfica
-- generalmente se usan las letras a,b,c.. etc para referirnos a estos tipos
-- polimorficos pero se pueden usar nombres mas largos que NO empiecen en 
-- mayusculas ya que esta convencion es para declarar tipos nativos.
-- Ej. Int, Integer, Float, Char, Bool,...
-- 
-- Notar el simbolo => en la definicion anterior.
-- Lo que esta antes del simbolo => es una restriccion de clase.
-- Podemos leer la declaración de tipo anterior como: 
-- la función de igualdad toma dos parámetros que son del mismo tipo y devuelve
-- un Bool. El tipo de estos dos parámetros debe ser miembro de la clase Eq 
-- (esto es la restricción de clase).
-- La clase de tipos Eq proporciona una interfaz para las comparaciones de 
-- igualdad. Cualquier tipo que tenga sentido comparar dos valores de ese tipo 
-- por igualdad debe ser miembro de la clase Eq.
--
--
--esCero verifica si un entero es igual a 0.
esCero :: Int -> Bool
esCero n
 | n==0 = True
 | otherwise = False


--esPositivo verifica si un entero es estrictamente mayor a 0.
esPositivo :: Int -> Bool
esPositivo n
 | n>0 = True
 | otherwise = False


--esPositivo verifica si un entero es estrictamente mayor a 0 sin condicional.
esPositivo' :: Int -> Bool
esPositivo' n = n>0


--Ejecutar estas funciones con numeros negativos da error. ¿Por que?

--No instance for ‘Num (Int -> Bool)’ arising from a use of ‘-’
--(maybe you haven't applied a function to enough arguments?)
--In the expression: esPositivo' - 1
--In an equation for ‘it’: it = esPositivo' - 1


-- ¿Por qué ocurre este error?
--Por la precedencia del signo menos ocurre un fallo de tipos.
--Como no se puede hacer una resta aritmética con una función (Int -> Bool), 
--GHC arroja el error No instance for 'Num (Int -> Bool)'.

--En Haskell, cuando escribís esPositivo -1, el compilador no lo lee 
--como "aplicar esPositivo al número -1", sino que intenta restarle el 
--número 1 a la función esPositivo (esPositivo - 1).

--Solucion:

--ghci> esPositivo' (-1)
--False
--ghci> esCero (-2)
--False

--los conjuntos se pueden definir por extensión o por comprensión
--a si mismo las listas extensiva o intensivamente
--ojo que son DOS puntos suspensivos, NO TRES.
--[1..10] da los numeros del 1 al 10
--[1,3..20] da los impares hasta 20... es decir detecta el paso
--
--sintaxis: [x*2 | x<-[1..10], x > 5]
--
-- funcion de salida, conjunto de entrada, predicado, x es la variable.
-- analogo a cuantificadores teoricos vistos seria como una "listatoria":
-- termino, rango, ...
--esVocal verifica si un caracter es una vocal en minuscula.

esLetraMin :: Char -> Bool
esLetraMin c = pert c ['a'..'z']

esLetraMay :: Char -> Bool
esLetraMay c = pert c ['A'..'Z']

-- definicion de conjuntos por comprensión
-- generacion de listas por comprension (intensiva vs extensiva)

esVocal :: Char -> Bool
esVocal c = pert c "aeiou"

--ghci> esVocal 'w'
--False

noesVocal c = not (esVocal c)

--ghci> noesVocal 'a'
--False

-- valorAbsoluto :: Int -> Int devuelve el valor absoluto de un entero ingresado.
valorAbsoluto :: Int -> Int
valorAbsoluto n  | n >= 0 = n  | otherwise = -n

todosPositivos :: [Int] -> Bool
-- verifica que todos los valores de una lista sean positivos.
todosPositivos [] = True -- necesariamente debe ser neutro para no invalidar la recursion
todosPositivos (x:xs) = x>=0 && todosPositivos xs

hayPares :: [Int] -> Bool
-- da verdadero si alguno de los valores de la lista de enteros dada es par.
--hayPares [] = True
--mal porque ocurre esto, no importa el resultado de casa evaluacion 
--al final el caso base, absorve y destruye todo. 
--ghci> hayPares [1,1,1,1]
--True
--ghci> hayPares [2,2,2,2]
--True

hayPares [] = False
hayPares (x:xs) = (x `mod` 2 == 0) || hayPares xs
-- obs al ser cuantif existencial es operador es || y no &&
-- el neutro es True y no False como en paratodo

-- paratodo :: [Bool] -> Bool
-- verifica que todos los elementos de una lista sean True.
paratodo [] = True
paratodo (x:xs) = x == True && paratodo xs

-- si se desactiva el caso base ocurre esto:
-- ghci> paratodo  [True,True,False]
-- False
-- ghci> paratodo  [True,True]
-- *** Exception: practico0.hs:157:1-42: Non-exhaustive patterns in function paratodo
-- al ser una def recursivo es necesario el caso base pero q ademas sea neutro

-- existe :: [Bool] -> Bool
-- verifica que existe algun elemento True en la lista.
existe [] = False
existe (x:xs) = x == True || existe xs

--

-- Lista de figuras usando el tipo de datos Figura. Para esto usaremos
-- estructuras de datos que nos permitan expresar propiedades sobre listas.
-- Una Figura aqui es una tupla que contiene informacion sobre una 
-- figura geometrica: forma, el color y el tamanio es lo que la caracteriza.
-- Utilizaremos los predicados rojo, amarillo, azul , verde para determinar 
-- si la figura tiene un color particular;
-- los predicados triangulo, cuadrado, rombo, circulo para determinar su forma
-- la funcion tam para devolver el tamanio de la figura (un valor numerico)
-- Tarea: definir los predicados y la funcion tam correspondientes.

data Color = Rojo | Amarillo | Azul | Verde
 deriving (Show, Eq)

data Forma = Triangulo | Cuadrado | Rombo | Circulo
 deriving (Show, Eq)

type Figura = (Forma, Color, Int)

-- Predicados de Forma

triangulo :: Figura -> Bool
triangulo (f, _, _) = f == Triangulo

cuadrado :: Figura -> Bool
cuadrado (f, _, _) = f == Cuadrado

rombo :: Figura -> Bool
rombo (f, _, _) = f == Rombo

circulo :: Figura -> Bool
circulo (f, _, _) = f == Circulo

-- Función de Tamaño

tam :: Figura -> Int
tam (_, _, t) = t


-- Predicados de Color

rojo :: Figura -> Bool
rojo (_, c, _) = c == Rojo
-- rojo (f,c,t) = c == Rojo
-- tambien sirve

amarillo :: Figura -> Bool
amarillo (_, c, _) = c == Amarillo

azul :: Figura -> Bool
azul (_, c, _) = c == Azul

verde :: Figura -> Bool
verde (_, c, _) = c == Verde


-- funcion tam, que tome una Figura y devuelva su tamanio.

-- tam :: Figura -> Int

-- En tu archivo .hs:

fig1 :: Figura
fig1 = (Triangulo, Rojo, 5)

fig2 :: Figura
fig2 = (Circulo, Azul, 12)

listaFiguras :: [Figura]
listaFiguras = [(Triangulo, Rojo, 5), (Circulo, Azul, 12), (Cuadrado, Rojo, 3)]

todasFigurasRojas :: [Figura] -> Bool
todasFigurasRojas [] = True
todasFigurasRojas (x:xs) = rojo x && todasFigurasRojas xs

algunaFiguraRoja :: [Figura] -> Bool
algunaFiguraRoja [] = False
algunaFiguraRoja (x:xs) = rojo x || algunaFiguraRoja xs

alMenosUnRombo :: [Figura] -> Bool
alMenosUnRombo [] = False
alMenosUnRombo (x:xs) = rombo x || alMenosUnRombo xs

sumaFig :: [ Figura  ] -> Int
sumaFig [] = 0
sumaFig ( x : xs ) = tam x + sumaFig xs
sumaFig22 :: [ Figura ] -> Bool
sumaFig22 xs= sumaFig xs == 22

--ghci> let lf2= (Rombo,Azul,2):listaFiguras 
--ghci> sumaFig lf2
--22
--ghci> lf2
--[(Rombo,Azul,2),(Triangulo,Rojo,5),(Circulo,Azul,12),(Cuadrado,Rojo,3)]
--ghci> sumaFig22 lf2
--True
