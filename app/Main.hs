module Main (main) where

import System.Environment (getArgs)
import Text.Read (readMaybe)

import Api (iniciarServidor)
import BaseDatos (abrirBase)

-- Sin argumentos usa planificador.db y el puerto 3000.
-- Con argumentos: cabal run planificador -- <archivo.db> <puerto>
main :: IO ()
main = do
  args <- getArgs
  let (ruta, puerto) = leerArgumentos args
  conn <- abrirBase ruta
  putStrLn "Planificador Inteligente de Estudio"
  putStrLn ("Base de datos: " ++ ruta)
  putStrLn ("Servidor listo. Abre http://localhost:" ++ show puerto ++ " en tu navegador.")
  putStrLn "Para detenerlo, pulsa Ctrl + C en esta ventana."
  iniciarServidor conn puerto

-- PLF: pattern matching sobre la lista de argumentos.
leerArgumentos :: [String] -> (FilePath, Int)
leerArgumentos [ruta, textoPuerto] =
  case readMaybe textoPuerto of
    Just puerto -> (ruta, puerto)
    Nothing     -> (ruta, 3000)
leerArgumentos [ruta] = (ruta, 3000)
leerArgumentos _      = ("planificador.db", 3000)