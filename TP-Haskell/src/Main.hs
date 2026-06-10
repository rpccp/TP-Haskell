module Main (main) where

import Documento
import PPON
import Test.HUnit

main :: IO ()
main = runTestTTAndExit allTests

allTests :: Test
allTests =
  test
    [ "Ejercicio 2" ~: testsEj2,
      "Ejercicio 3" ~: testsEj3,
      "Ejercicio 4" ~: testsEj4,
      "Ejercicio 5" ~: testsEj5,
      "Ejercicio 6" ~: testsEj6,
      "Ejercicio 7" ~: testsEj7,
      "Ejercicio 8" ~: testsEj8,
      "Ejercicio 9" ~: testsEj9
    ]

testsEj2 :: Test
testsEj2 =
  test
    [ vacio <+> vacio ~?= vacio,
      texto "a" <+> texto "b" ~?= texto "ab",
      texto "a" <+> vacio ~?= texto "a",
      texto "a" <+> linea <+> vacio ~?= texto "a" <+> linea,
      vacio <+> texto "b" ~?= texto "b",
      linea <+> vacio ~?= linea,
      (linea <+> linea) <+> texto "b" ~?= linea <+> (linea <+> texto "b"),
      vacio <+> (linea <+> texto "b") ~?= linea <+> texto "b",
      (texto "a" <+> linea) <+> texto "b" ~?= texto "a" <+> (linea <+> texto "b"),
      (linea <+> texto "a") <+> texto "b" ~?= linea <+> (texto "a" <+> texto "b"),
      texto "a" <+> texto "b" <+> (vacio <+> (texto "c" <+> linea <+> vacio) <+> texto "d") ~?= texto "abc" <+> linea <+> texto "d"
    ]

testsEj3 :: Test
testsEj3 =
  test
    [ indentar 2 vacio ~?= vacio,
      indentar 2 (texto "a") ~?= texto "a",
      indentar 2 (linea <+> linea) ~?= indentar 2 linea <+> indentar 2 linea,
      indentar 2 (vacio <+> linea <+> texto "hola") ~?= indentar 2 (linea <+> texto "hola"),
      texto "a" <+> indentar 2 (indentar 2 (texto "b")) ~?= texto "a" <+> indentar 4 (texto "b"),
      indentar 4 (texto "hola") <+> vacio <+> indentar 3 (linea <+> texto "hola") ~?= texto "hola" <+> indentar 3 linea <+> texto "hola",
      indentar 2 (texto "a" <+> linea <+> texto "b") ~?= texto "a" <+> indentar 2 (linea <+> texto "b"),
      indentar 2 (linea <+> texto "a") ~?= indentar 1 (indentar 1 (linea <+> texto "a")),
      indentar 7 (texto "a" <+> texto "b" <+> (vacio <+> (texto "c" <+> linea <+> vacio) <+> texto "d")) ~?= texto "abc" <+> indentar 7 (linea <+> texto "d")
    ]

testsEj4 :: Test
testsEj4 =
  test
    [ mostrar vacio ~?= "",
      mostrar (texto "abc") ~?= "abc",
      mostrar (indentar 2 (texto "abc" <+> linea <+> texto "def")) ~?= "abc\n  def",
      mostrar (indentar 2 (texto "a" <+> linea <+> texto "b" <+> linea <+> texto "c")) ~?= "a\n  b\n  c",
      mostrar linea ~?= "\n",
      mostrar (vacio <+> vacio) ~?= "",
      mostrar (vacio <+> indentar 2 (texto "6" <+> texto "9")) ~?= "69",
      mostrar (vacio <+> indentar 5 (linea <+> texto "paradigmas")) ~?= "\n     paradigmas",
      mostrar (texto "programación" <+> vacio <+> vacio <+> indentar 3 vacio) ~?= "programación",
      mostrar (indentar 2 (texto "a" <+> linea <+> texto "b")) ~?= "a\n  b",
      mostrar (indentar 7 (texto "a" <+> texto "b" <+> (vacio <+> (texto "c" <+> linea <+> vacio) <+> texto "d"))) ~?= "abc\n       d"
    ]

pericles, merlina, addams, familias, grupos :: PPON
pericles = ObjetoPP [("nombre", TextoPP "Pericles"), ("edad", IntPP 30)]
merlina = ObjetoPP [("nombre", TextoPP "Merlina"), ("edad", IntPP 24)]
addams = ObjetoPP [("0", pericles), ("1", merlina)]
familias = ObjetoPP [("Addams", addams)]
grupos = ObjetoPP [("2", familias), ("1", pericles), ("0", TextoPP "Nadie")]

rocco, ivan, edad1, negativo, cafe, te, mate, infusiones :: PPON
rocco = TextoPP "Rocco"
ivan = TextoPP "Ivan"
edad1 = IntPP 15
negativo = IntPP (-17)
cafe = TextoPP "Cafe"
te = TextoPP "Tecito"
mate = ObjetoPP [("dulce", TextoPP "NOOO"), ("amargo", TextoPP "SEEEEEE")]
infusiones = ObjetoPP [("0", cafe), ("1", te), ("2", mate)]

testsEj5 :: Test
testsEj5 =
  test
    [ pponAtomico rocco ~?= True,
      pponAtomico ivan ~?= True,
      pponAtomico edad1 ~?= True,
      pponAtomico negativo ~?= True,
      pponAtomico infusiones ~?= False,
      pponAtomico pericles ~?= False,
      pponAtomico merlina ~?= False,
      pponAtomico addams ~?= False,
      pponAtomico familias ~?= False,
      pponAtomico grupos ~?= False
    ]

testsEj6 :: Test
testsEj6 =
  test
    [ pponObjetoSimple rocco ~?= True,
      pponObjetoSimple ivan ~?= True,
      pponObjetoSimple edad1 ~?= True,
      pponObjetoSimple negativo ~?= True,
      pponObjetoSimple pericles ~?= True,
      pponObjetoSimple merlina ~?= True,
      pponObjetoSimple addams ~?= False,
      pponObjetoSimple familias ~?= False,
      pponObjetoSimple mate ~?= True,
      pponObjetoSimple infusiones ~?= False,
      pponObjetoSimple addams ~?= False
    ]

a, b, c, empanada, milanesa, pizza, hamburguesa :: Doc
a = texto "a"
b = texto "b"
c = texto "c"
empanada = texto "empanada"
milanesa = texto "milanga"
pizza = texto "pizza"
hamburguesa = texto "burgir"

testsEj7 :: Test
testsEj7 =
  test
    [ mostrar (intercalar (indentar 2 (linea <+> texto "-")) [empanada, pizza, hamburguesa])
        ~?= "empanada\n  -pizza\n  -burgir",
      mostrar (intercalar vacio [empanada, milanesa, hamburguesa])
        ~?= "empanadamilangaburgir",
      mostrar (intercalar (texto " - ") [empanada, empanada])
        ~?= "empanada - empanada",
      mostrar (intercalar (texto ", ") []) ~?= "",
      mostrar (intercalar (texto ", ") [a, b, c]) ~?= "a, b, c",
      mostrar (intercalar (texto ", ") [a]) ~?= "a",
      mostrar (entreLlaves []) ~?= "{ }",
      mostrar (entreLlaves [a, b, c]) ~?= "{\n  a,\n  b,\n  c\n}",
      mostrar (intercalar (entreLlaves [a, b]) [empanada]) ~?= "empanada"
    ]

testsEj8 :: Test
testsEj8 =
  test
    [ mostrar (aplanar linea) ~?= " ",
      mostrar (aplanar vacio) ~?= "",
      mostrar (aplanar (entreLlaves [empanada, milanesa])) ~?= "{ empanada, milanga }",
      mostrar (entreLlaves [aplanar (linea <+> texto "aplaname")]) ~?= "{\n   aplaname\n}",
      mostrar (aplanar (a <+> linea <+> b <+> linea <+> c)) ~?= "a b c",
      mostrar (aplanar (texto "a" <+> indentar 2 (linea <+> texto "b"))) ~?= "a b",
      mostrar (aplanar (intercalar (entreLlaves [a, b]) [empanada])) ~?= "empanada"
    ]

testsEj9 :: Test
testsEj9 =
  test
    [ mostrar (pponADoc rocco) ~?= "\"Rocco\"",
      mostrar (pponADoc negativo) ~?= "-17",
      mostrar (pponADoc mate) ~?= "{ \"dulce\": \"NOOO\", \"amargo\": \"SEEEEEE\" }",
      mostrar (pponADoc infusiones)
        ~?= "{\n  \"0\": \"Cafe\",\n  \"1\": \"Tecito\",\n  \"2\": { \"dulce\": \"NOOO\", \"amargo\": \"SEEEEEE\" }\n}",
      mostrar (pponADoc pericles)
        ~?= "{ \"nombre\": \"Pericles\", \"edad\": 30 }",
      mostrar (pponADoc addams)
        ~?= "{\n  \"0\": { \"nombre\": \"Pericles\", \"edad\": 30 },\n  \"1\": { \"nombre\": \"Merlina\", \"edad\": 24 }\n}",
      mostrar (pponADoc familias)
        ~?= "{\n  \"Addams\": {\n    \"0\": { \"nombre\": \"Pericles\", \"edad\": 30 },\n    \"1\": { \"nombre\": \"Merlina\", \"edad\": 24 }\n  }\n}",
      mostrar (pponADoc grupos)
        ~?= "{\n  \"2\": {\n    \"Addams\": {\n      \"0\": { \"nombre\": \"Pericles\", \"edad\": 30 },\n      \"1\": { \"nombre\": \"Merlina\", \"edad\": 24 }\n    }\n  },\n  \"1\": { \"nombre\": \"Pericles\", \"edad\": 30 },\n  \"0\": \"Nadie\"\n}"
    ]