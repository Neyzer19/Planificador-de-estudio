module Main (main) where

import Control.Monad (unless)
import Data.Time.Calendar (Day, fromGregorian)
import System.Exit (exitFailure)

import Planificador
import Prioridad
import Reglas
import Tipos

-- Una prueba es un nombre y un resultado (True si pasó).
data Prueba = Prueba String Bool

-- ---------------------------------------------------------------
-- Datos de ejemplo
-- ---------------------------------------------------------------

hoy :: Day
hoy = fromGregorian 2026 11 28

materias :: [Materia]
materias =
  [ Materia 1 "Calculo" Alto
  , Materia 2 "Historia" Bajo
  , Materia 3 "Programacion" Medio
  ]

act1, act2, act3, act4 :: Actividad
act1 = Actividad 1 "Examen parcial"   1 (fromGregorian 2026 11 30) 4 False
act2 = Actividad 2 "Ensayo"           2 (fromGregorian 2026 12 20) 3 False
act3 = Actividad 3 "Proyecto Haskell" 3 (fromGregorian 2026 12 1)  5 False
act4 = Actividad 4 "Lectura"          2 (fromGregorian 2026 12 5)  2 True

actividades :: [Actividad]
actividades = [act1, act2, act3, act4]

-- Dos actividades urgentes idénticas, para probar el reparto equilibrado.
urgA, urgB :: Actividad
urgA = Actividad 10 "Urgente A" 2 (fromGregorian 2026 11 29) 4 False
urgB = Actividad 11 "Urgente B" 2 (fromGregorian 2026 11 29) 4 False

-- Una actividad ya vencida.
vencida :: Actividad
vencida = Actividad 30 "Vencida" 1 (fromGregorian 2026 11 20) 1 False

-- Una actividad nueva para probar agregarActividad.
nueva :: Actividad
nueva = Actividad 50 "Nueva" 1 (fromGregorian 2026 12 10) 2 False

-- Datos para el caso de horas negativas.
materiasMedio :: [Materia]
materiasMedio = [Materia 1 "Mate" Medio]

negativa, larga :: Actividad
negativa = Actividad 20 "Negativa" 1 (fromGregorian 2026 11 29) (-2) False
larga    = Actividad 21 "Larga"    1 (fromGregorian 2026 12 20) 10 False

-- ---------------------------------------------------------------
-- Ayudas
-- ---------------------------------------------------------------

-- Compara decimales con un margen pequeño.
cerca :: Double -> Double -> Bool
cerca a b = abs (a - b) < 0.001

listaCerca :: [Double] -> [Double] -> Bool
listaCerca xs ys = length xs == length ys && and (zipWith cerca xs ys)

titulos :: [BloqueHorario] -> [String]
titulos = map bloqueTitulo

horas :: [BloqueHorario] -> [Double]
horas = map bloqueHoras

-- ---------------------------------------------------------------
-- Pruebas
-- ---------------------------------------------------------------

pruebas :: [Prueba]
pruebas =
  -- Prioridad.hs
  [ Prueba "pesoDificultad: Bajo, Medio y Alto valen 1, 2 y 3"
      (map pesoDificultad [Bajo, Medio, Alto] == [1, 2, 3])
  , Prueba "diasRestantes cuenta los días hasta la entrega"
      (map (diasRestantes hoy) actividades == [2, 22, 3, 7])
  , Prueba "puntajeUrgencia: vencidas y de hoy valen 10"
      (map puntajeUrgencia [-3, 0] == [10, 10])
  , Prueba "puntajeUrgencia baja cuando la fecha se aleja"
      (map puntajeUrgencia [1, 3, 5, 14, 30] == [8, 6, 4, 2, 1])
  , Prueba "buscarMateria encuentra una materia por su id"
      (fmap materiaNombre (buscarMateria 2 materias) == Just "Historia")
  , Prueba "buscarMateria devuelve Nothing si el id no existe"
      (buscarMateria 99 materias == Nothing)
  , Prueba "buscarMateria devuelve Nothing con lista vacía"
      (buscarMateria 1 [] == Nothing)
  , Prueba "dificultadDe usa Medio si la materia no existe"
      (dificultadDe [] act1 == Medio)
  , Prueba "prioridad: examen difícil y cercano vale 15"
      (cerca (prioridad hoy materias act1) 15)
  , Prueba "prioridad: ensayo fácil y lejano vale 3"
      (cerca (prioridad hoy materias act2) 3)
  , Prueba "ordenarPorPrioridad ordena de mayor a menor"
      (map actId (ordenarPorPrioridad hoy materias actividades) == [1, 3, 4, 2])

  -- Reglas.hs
  , Prueba "esPendiente distingue completadas de pendientes"
      (esPendiente act1 && not (esPendiente act4))
  , Prueba "esUrgente: 3 días o menos y vencidas sí, 22 días no"
      (esUrgente hoy act3 && esUrgente hoy vencida && not (esUrgente hoy act2))
  , Prueba "factorDificultad: 1.0, 1.25 y 1.5"
      (map factorDificultad [Bajo, Medio, Alto] == [1.0, 1.25, 1.5])
  , Prueba "horasNecesarias ajusta las horas por dificultad"
      (listaCerca (map (horasNecesarias materias) [act1, act3, act4]) [6, 6.25, 2])

  -- Planificador.hs: registro y cambios
  , Prueba "agregarActividad añade la nueva al final"
      (map actId (agregarActividad nueva actividades) == [1, 2, 3, 4, 50])
  , Prueba "completarActividad marca solo la actividad indicada"
      (map actCompletada (completarActividad 1 actividades) == [True, False, False, True])
  , Prueba "completarActividad con un id inexistente no cambia nada"
      (completarActividad 99 actividades == actividades)
  , Prueba "actividadesPendientes deja fuera las completadas"
      (map actId (actividadesPendientes actividades) == [1, 2, 3])

  -- Planificador.hs: reparto de horas
  , Prueba "repartirProporcional reduce todo por igual si no alcanzan las horas"
      (listaCerca (map snd (repartirProporcional 4 [(act1, 4), (act3, 4)])) [2, 2])
  , Prueba "repartirProporcional no cambia nada si las horas alcanzan"
      (listaCerca (map snd (repartirProporcional 10 [(act1, 4), (act3, 4)])) [4, 4])
  , Prueba "repartirEnOrden agota las horas en orden"
      (let r = repartirEnOrden 5 [(act1, 3), (act2, 4), (act3, 2)]
       in map (actId . fst) r == [1, 2] && listaCerca (map snd r) [3, 2])
  , Prueba "repartirEnOrden con 0 horas no asigna nada"
      (null (repartirEnOrden 0 [(act1, 3)]))
  , Prueba "repartirEnOrden no regala más horas de las necesarias"
      (listaCerca (map snd (repartirEnOrden 10 [(act1, 3)])) [3])

  -- Planificador.hs: generarHorario
  , Prueba "generarHorario (6 h): solo las urgentes pendientes, en orden"
      (titulos (generarHorario hoy 6 materias actividades)
         == ["Examen parcial", "Proyecto Haskell"])
  , Prueba "generarHorario (6 h): horas repartidas 2.93 y 3.06"
      (listaCerca (horas (generarHorario hoy 6 materias actividades)) [2.93, 3.06])
  , Prueba "generarHorario nunca supera las horas disponibles"
      (all (\h -> sum (horas (generarHorario hoy h materias actividades)) <= h + 0.001)
           [0, 1, 2.5, 6, 10, 20, 100])
  , Prueba "generarHorario excluye las actividades completadas"
      ("Lectura" `notElem` titulos (generarHorario hoy 100 materias actividades))
  , Prueba "generarHorario con muchas horas da a cada una lo que necesita"
      (let r = generarHorario hoy 100 materias actividades
       in titulos r == ["Examen parcial", "Proyecto Haskell", "Ensayo"]
          && listaCerca (horas r) [6, 6.25, 3])
  , Prueba "generarHorario reparte por igual entre urgentes idénticas"
      (let r = generarHorario hoy 4 materias [urgA, urgB]
       in titulos r == ["Urgente A", "Urgente B"] && listaCerca (horas r) [2, 2])
  , Prueba "generarHorario da lo sobrante a las no urgentes"
      (let r = generarHorario hoy 7 materias [act1, act2]
       in titulos r == ["Examen parcial", "Ensayo"] && listaCerca (horas r) [6, 1])
  , Prueba "generarHorario con 0 horas devuelve un horario vacío"
      (null (generarHorario hoy 0 materias actividades))
  , Prueba "generarHorario con horas negativas devuelve un horario vacío"
      (null (generarHorario hoy (-5) materias actividades))
  , Prueba "generarHorario sin actividades devuelve un horario vacío"
      (null (generarHorario hoy 6 materias []))
  , Prueba "generarHorario con todo completado devuelve un horario vacío"
      (null (generarHorario hoy 6 materias
               (map (\a -> a { actCompletada = True }) actividades)))
  , Prueba "reorganizar: al completar el examen, el horario cambia"
      (let r = generarHorario hoy 6 materias (completarActividad 1 actividades)
       in titulos r == ["Proyecto Haskell"] && listaCerca (horas r) [6])
  , Prueba "una actividad con horas negativas no infla el horario"
      (sum (horas (generarHorario hoy 4 materiasMedio [negativa, larga])) <= 4.001)
  ]

-- ---------------------------------------------------------------
-- Ejecución
-- ---------------------------------------------------------------

ejecutar :: Prueba -> IO Bool
ejecutar (Prueba nombre ok) = do
  putStrLn ((if ok then "  [OK]    " else "  [FALLA] ") ++ nombre)
  return ok

main :: IO ()
main = do
  putStrLn "Pruebas del Planificador Inteligente de Estudio"
  putStrLn ""
  resultados <- mapM ejecutar pruebas
  let total  = length resultados
      fallos = length (filter not resultados)
  putStrLn ""
  putStrLn (show (total - fallos) ++ " de " ++ show total ++ " pruebas correctas")
  unless (fallos == 0) exitFailure