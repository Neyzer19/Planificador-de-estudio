module Reglas
  ( esPendiente
  , esUrgente
  , factorDificultad
  , horasNecesarias
  ) where

import Data.Time.Calendar (Day)
import Prioridad (diasRestantes, dificultadDe)
import Tipos

-- Una actividad completada queda fuera de la planificación.
-- PLF: composición de funciones (not . actCompletada).
esPendiente :: Actividad -> Bool
esPendiente = not . actCompletada

-- Urgente: se entrega en 3 días o menos (o ya venció).
esUrgente :: Day -> Actividad -> Bool
esUrgente hoy act = diasRestantes hoy act <= 3

-- Multiplicador de tiempo según dificultad: las materias difíciles necesitan más horas.
-- PLF: pattern matching.
factorDificultad :: Dificultad -> Double
factorDificultad Bajo  = 1.0
factorDificultad Medio = 1.25
factorDificultad Alto  = 1.5

-- Horas que realmente conviene dedicar a una actividad:
-- lo estimado por el estudiante, ajustado por la dificultad de su materia.
-- Nunca devuelve un valor negativo (corrección encontrada en la Fase 4).
horasNecesarias :: [Materia] -> Actividad -> Double
horasNecesarias materias act =
  max 0 (actHorasEstimadas act * factorDificultad (dificultadDe materias act))