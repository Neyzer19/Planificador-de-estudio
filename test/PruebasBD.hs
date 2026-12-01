module Main (main) where

import Control.Exception (SomeException, try)
import Control.Monad (unless)
import Data.Either (isLeft)
import Data.Time.Calendar (fromGregorian)
import System.Exit (exitFailure)

import BaseDatos
import Planificador
import Tipos

check :: String -> Bool -> IO Bool
check nombre ok = do
  putStrLn ((if ok then "  [OK]    " else "  [FALLA] ") ++ nombre)
  return ok

cerca :: Double -> Double -> Bool
cerca a b = abs (a - b) < 0.001

main :: IO ()
main = do
  putStrLn "Pruebas de la base de datos"
  putStrLn ""

  -- Primera base: operaciones sueltas
  conn <- abrirBase ":memory:"

  m0 <- listarMaterias conn
  a0 <- listarActividades conn
  h0 <- obtenerHorasDisponibles conn
  r1 <- check "base nueva: sin materias" (null m0)
  r2 <- check "base nueva: sin actividades" (null a0)
  r3 <- check "base nueva: 0 horas disponibles" (h0 == 0)

  id1 <- guardarMateria conn "Calculo" Alto
  id2 <- guardarMateria conn "Historia" Bajo
  ms  <- listarMaterias conn
  r4 <- check "guardarMateria devuelve ids consecutivos 1 y 2" ([id1, id2] == [1, 2])
  r5 <- check "listarMaterias recupera nombres y dificultades"
          (map materiaNombre ms == ["Calculo", "Historia"]
             && map materiaDificultad ms == [Alto, Bajo])

  let entrega = fromGregorian 2026 11 30
  ida <- guardarActividad conn "Examen" id1 entrega 4
  _   <- guardarActividad conn "Ensayo" id2 entrega 3
  as1 <- listarActividades conn
  r6 <- check "listarActividades recupera titulo, materia, fecha y horas"
          (map actTitulo as1 == ["Examen", "Ensayo"]
             && map actMateriaId as1 == [id1, id2]
             && map actFechaEntrega as1 == [entrega, entrega]
             && map actHorasEstimadas as1 == [4, 3])
  r7 <- check "una actividad nueva no esta completada"
          (map actCompletada as1 == [False, False])

  marcarCompletada conn ida
  as2 <- listarActividades conn
  r8 <- check "marcarCompletada marca solo la indicada"
          (map actCompletada as2 == [True, False])

  intento <- try (guardarActividad conn "Huerfana" 99 entrega 1)
               :: IO (Either SomeException Int)
  r9 <- check "una actividad con materia inexistente se rechaza" (isLeft intento)

  guardarHorasDisponibles conn 6
  guardarHorasDisponibles conn 8
  h1 <- obtenerHorasDisponibles conn
  r10 <- check "guardarHorasDisponibles reemplaza el valor anterior" (h1 == 8)

  let hoy        = fromGregorian 2026 11 28
      dosBloques = [ BloqueHorario 1 "Examen" "Calculo" 2
                   , BloqueHorario 2 "Ensayo" "Historia" 1.5 ]
      unBloque   = [ BloqueHorario 1 "Examen" "Calculo" 3 ]
  guardarHorario conn hoy dosBloques
  hs1 <- obtenerHorario conn
  r11 <- check "guardarHorario guarda los bloques" (hs1 == dosBloques)
  guardarHorario conn hoy unBloque
  hs2 <- obtenerHorario conn
  r12 <- check "guardarHorario reemplaza el horario anterior" (hs2 == unBloque)
  cerrarBase conn

  -- Segunda base: ciclo completo base -> logica pura -> horario
  conn2 <- abrirBase ":memory:"
  calc <- guardarMateria conn2 "Calculo" Alto
  hist <- guardarMateria conn2 "Historia" Bajo
  prog <- guardarMateria conn2 "Programacion" Medio
  _ <- guardarActividad conn2 "Examen parcial"   calc (fromGregorian 2026 11 30) 4
  _ <- guardarActividad conn2 "Ensayo"           hist (fromGregorian 2026 12 20) 3
  _ <- guardarActividad conn2 "Proyecto Haskell" prog (fromGregorian 2026 12 1)  5
  lec <- guardarActividad conn2 "Lectura"        hist (fromGregorian 2026 12 5)  2
  marcarCompletada conn2 lec
  guardarHorasDisponibles conn2 6

  ms2 <- listarMaterias conn2
  as3 <- listarActividades conn2
  hd  <- obtenerHorasDisponibles conn2
  let horario = generarHorario hoy hd ms2 as3
  r13 <- check "ciclo completo: horario con las dos actividades urgentes"
           (map bloqueTitulo horario == ["Examen parcial", "Proyecto Haskell"])
  r14 <- check "ciclo completo: horas 2.93 y 3.06"
           (length horario == 2
              && and (zipWith cerca (map bloqueHoras horario) [2.93, 3.06]))
  cerrarBase conn2

  let resultados = [r1, r2, r3, r4, r5, r6, r7, r8, r9, r10, r11, r12, r13, r14]
      total  = length resultados
      fallos = length (filter not resultados)
  putStrLn ""
  putStrLn (show (total - fallos) ++ " de " ++ show total ++ " pruebas correctas")
  unless (fallos == 0) exitFailure