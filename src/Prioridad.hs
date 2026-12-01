module Prioridad
  ( pesoDificultad
  , diasRestantes
  , puntajeUrgencia
  , buscarMateria
  , dificultadDe
  , prioridad
  , ordenarPorPrioridad
  ) where

import Data.List (sortBy)
import Data.Ord (comparing, Down (..))
import Data.Time.Calendar (Day, diffDays)
import Tipos

-- PLF: pattern matching. Cada constructor de Dificultad tiene su propio caso.
pesoDificultad :: Dificultad -> Double
pesoDificultad Bajo  = 1
pesoDificultad Medio = 2
pesoDificultad Alto  = 3

-- Días que faltan para la entrega. Negativo si ya venció.
diasRestantes :: Day -> Actividad -> Integer
diasRestantes hoy act = diffDays (actFechaEntrega act) hoy

-- Cuanto menos días quedan, más puntos de urgencia.
-- PLF: evaluación de expresiones con guardas (se evalúa la primera condición verdadera).
puntajeUrgencia :: Integer -> Double
puntajeUrgencia dias
  | dias <= 0  = 10
  | dias <= 1  = 8
  | dias <= 3  = 6
  | dias <= 7  = 4
  | dias <= 14 = 2
  | otherwise  = 1

-- Busca una materia por su id.
-- PLF: recursividad sobre listas con pattern matching (lista vacía / cabeza y cola).
buscarMateria :: Int -> [Materia] -> Maybe Materia
buscarMateria _ [] = Nothing
buscarMateria ident (m : resto)
  | materiaId m == ident = Just m
  | otherwise            = buscarMateria ident resto

-- Dificultad de la materia de una actividad (Medio si no se encuentra la materia).
dificultadDe :: [Materia] -> Actividad -> Dificultad
dificultadDe materias act =
  case buscarMateria (actMateriaId act) materias of
    Just m  -> materiaDificultad m
    Nothing -> Medio

-- Puntaje final de prioridad de una actividad.
-- PLF: función pura, solo depende de sus argumentos.
prioridad :: Day -> [Materia] -> Actividad -> Double
prioridad hoy materias act =
  2 * puntajeUrgencia (diasRestantes hoy act)
    + pesoDificultad (dificultadDe materias act)

-- Ordena de mayor a menor prioridad.
-- PLF: orden superior (sortBy y comparing reciben funciones como argumento).
ordenarPorPrioridad :: Day -> [Materia] -> [Actividad] -> [Actividad]
ordenarPorPrioridad hoy materias =
  sortBy (comparing (Down . prioridad hoy materias))