module PPON where

import Documento

data PPON
  = TextoPP String
  | IntPP Int
  | ObjetoPP [(String, PPON)]
  deriving (Eq, Show)

pponAtomico :: PPON -> Bool
pponAtomico ppon =
  case ppon of
    TextoPP s -> True
    IntPP i -> True
    ObjetoPP _ -> False

-- En caso de ser ObjetoPP, recorremos la lista anidada con recurison y nos fijamos si todos los PPONes son atomicos
pponObjetoSimple :: PPON -> Bool
pponObjetoSimple ppon =
  case ppon of
    ObjetoPP xs -> and (foldr (\(s, pp) rec -> pponAtomico pp : rec) [] xs)
    _ -> True

-- Recorremos la lista de Doc recursivamente y vamos insertando el separador
intercalar :: Doc -> [Doc] -> Doc
intercalar _ [] = vacio
intercalar separador xs = foldr1 (\x proxDoc -> x <+> separador <+> proxDoc) xs

entreLlaves :: [Doc] -> Doc
entreLlaves [] = texto "{ }"
entreLlaves ds =
  texto "{"
    <+> indentar
      2
      ( linea
          <+> intercalar (texto "," <+> linea) ds
      )
    <+> linea
    <+> texto "}"

-- Recorre el documento y cambia cada salto de linea por un espacio
aplanar :: Doc -> Doc
aplanar = foldDoc vacio (\t rec -> texto t <+> rec) (\_ rec -> texto " " <+> rec)

-- En nuestro caso, hacemos uso de recursion global, ya que si pponADoc recibe un ObjetoPP,
-- va a llamar a la funcion pponObjetoADoc, y esta va volver a llamar a pponADoc.
-- Esto se repite hasta llegar a algun caso base (TextoPP o IntPP).
-- Ademas, usamos recursion estructural en la funcion todosObjetosAtomicos.
pponADoc :: PPON -> Doc
pponADoc ppon =
  case ppon of
    TextoPP t -> pponTextoADoc t
    IntPP i -> pponIntADoc i
    ObjetoPP xs ->
      if todosObjetosAtomicos xs
        then
          aplanar (pponObjetoADoc xs)
        else pponObjetoADoc xs

-- Utilizamos recursion estructural encapsulada en el foldr
-- Verificamos que todos los PPONes dentro de las tuplas de la lista sean atomicos
todosObjetosAtomicos :: [(String, PPON)] -> Bool
todosObjetosAtomicos = foldr (\(c, ppon) rec -> pponAtomico ppon && rec) True

-- Generamos un documento de tipo Texto con un String dado
pponTextoADoc :: String -> Doc
pponTextoADoc t = texto (show t)

-- Idem pponTextoADoc cambiando String por Int
pponIntADoc :: Int -> Doc
pponIntADoc i = texto (show i)

-- Hacemos recursion estructural con map y nos metemos hasta el fondo de cada componente PPON de cada tupla
-- Generamos un documento con todos los PPONes en las tuplas de la lista
pponObjetoADoc :: [(String, PPON)] -> Doc
pponObjetoADoc xs =
  entreLlaves
    ( map
        ( \(c, pponValor) ->
            formatearClaveValor c (pponADoc pponValor)
        )
        xs
    )

formatearClaveValor :: String -> Doc -> Doc
formatearClaveValor c valor = texto (show c) <+> texto ": " <+> valor