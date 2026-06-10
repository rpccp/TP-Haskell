module Documento
  ( Doc,
    vacio,
    linea,
    texto,
    foldDoc,
    (<+>),
    indentar,
    mostrar,
    imprimir,
  )
where

data Doc
  = Vacio
  | Texto String Doc
  | Linea Int Doc
  deriving (Eq, Show)

vacio :: Doc
vacio = Vacio

linea :: Doc
linea = Linea 0 Vacio

texto :: String -> Doc
texto t | '\n' `elem` t = error "El texto no debe contener saltos de línea"
texto [] = Vacio
texto t = Texto t Vacio

-- Documento vacio como caso base; documento Texto y documento Linea como casos recursivos.
-- Hacemos recursion en el documento "anidado"
foldDoc :: b -> (String -> b -> b) -> (Int -> b -> b) -> Doc -> b
foldDoc fVacio fTexto fLinea doc =
  case doc of
    Vacio -> fVacio
    Texto s d -> fTexto s (rec d)
    Linea n d -> fLinea n (rec d)
  where
    rec = foldDoc fVacio fTexto fLinea

-- NOTA: Se declara `infixr 6 <+>` para que `d1 <+> d2 <+> d3` sea equivalente a `d1 <+> (d2 <+> d3)`
-- También permite que expresiones como `texto "a" <+> linea <+> texto "c"` sean válidas sin la necesidad de usar paréntesis.
infixr 6 <+>

-- El invariante de Doc se satisface debido a que, suponiendo documentos de entrada validos:
-- Si d1 es Vacio, foldDoc simplemente devuelve d2.

-- Si d1 es un texto, foldDoc le aplica concatenarTexto, que toma el string del texto como s y el documento d2 como d2, y:
-- (1) si d2 es un Texto, concatena el string de este con s, y devuelve el documento con esta modificacion.
-- (2) si d2 no es un Texto, nuestra funcion devuelve Texto s d2.

-- Si d1 es una Linea, foldDoc le aplica concatenarLinea, que toma el entero >= 0 de Linea como n1 y el documento d2 como d2, y:
-- (1) si d2 es una Linea, toma el entero >= 0 como n2, suma n1 y n2 y devuelve el documento con esta modificacion.
-- (2) si d2 no es una Linea, la funcion devuelve Linea n1 d2.

-- Entonces, siempre que (<+>) reciba documentos validos, va a devolver documentos que mantengan el invariante.
(<+>) :: Doc -> Doc -> Doc
d1 <+> d2 = foldDoc d2 concatenarTexto concatenarLinea d1

concatenarTexto :: String -> Doc -> Doc
concatenarTexto s1 d2 =
  case d2 of
    Texto s2 doc2 -> Texto (s1 ++ s2) doc2
    _ -> Texto s1 d2

concatenarLinea :: Int -> Doc -> Doc
concatenarLinea n1 d2 =
  case d2 of
    Linea n2 doc2 -> Linea n1 (Linea n2 doc2)
    _ -> Linea n1 d2

-- El invariante de Doc se satisface debido a que, suponiendo documentos de entrada validos:
-- Observamos que foldDoc se va a aplicar recursivamente a cada documento "anidado" al documento de entrada.
-- Luego, a medida que la funcion se encuentra con distintos tipos de Doc:
-- Si el documento es Vacio, no lo toca y termina. (Caso base)
-- Si el documento es un Texto, tampoco lo toca y continua avanzando. (Caso recursivo)
-- Pero si el documento es una Linea, le suma i al entero asociado, y continua avanzando al siguiente documento "anidado"
indentar :: Int -> Doc -> Doc
indentar i = foldDoc Vacio Texto (\e recd -> Linea (i + e) recd)

mostrar :: Doc -> String
mostrar = foldDoc "" (++) (\n recXs -> "\n" ++ nEspacios n ++ recXs)
  where
    nEspacios n = replicate n ' '

-- | Función dada que imprime un documento en pantalla

-- ghci> imprimir (Texto "abc" (Linea 2 (Texto "def" Vacio)))
-- abc
--   def

imprimir :: Doc -> IO ()
imprimir d = putStrLn (mostrar d)