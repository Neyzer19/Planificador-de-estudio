module Planificador
  ( agregarActividad
  , completarActividad
  , actividadesPendientes
  , repartirProporcional
  , repartirEnOrden
  , generarHorario
  ) where

import Data.List (partition)
import Data.Time.Calendar (Day)
import Prioridad (buscarMateria, ordenarPorPrioridad)
import Reglas (esPendiente, esUrgente, horasNecesarias)
import Tipos

-- Una actividad junto con las horas que necesita.
type Pedido = (Actividad, Double)

-- ---------------------------------------------------------------
-- Registro y cambios sobre la lista de actividades
-- ---------------------------------------------------------------

-- No modifica la lista original: devuelve una lista nueva.
agregarActividad :: Actividad -> [Actividad] -> [Actividad]
agregarActividad nueva actividades = actividades ++ [nueva]

-- Marca como completada la actividad con ese id.
-- PLF: orden superior (map recibe la función marcar).
completarActividad :: Int -> [Actividad] -> [Actividad]
completarActividad ident = map marcar
  where
    marcar act
      | actId act == ident = act { actCompletada = True }
      | otherwise          = act

-- PLF: orden superior (filter recibe esPendiente).
actividadesPendientes :: [Actividad] -> [Actividad]
actividadesPendientes = filter esPendiente

-- ---------------------------------------------------------------
-- Reparto de horas
-- ---------------------------------------------------------------

-- Reparto proporcional: si las horas no alcanzan, todos reciben
-- la misma fracción de lo que necesitaban.
repartirProporcional :: Double -> [Pedido] -> [Pedido]
repartirProporcional disponibles pedidos
  | total <= disponibles = pedidos
  | otherwise            = map (\(act, horas) -> (act, horas * factor)) pedidos
  where
    total  = sum (map snd pedidos)
    factor = disponibles / total

-- Reparto en orden: a cada actividad se le da lo que necesita (o lo que quede).
-- PLF: recursividad. Se asigna a la primera y se repite con las horas restantes
-- y el resto de la lista. Termina cuando no hay actividades o no quedan horas.
repartirEnOrden :: Double -> [Pedido] -> [Pedido]
repartirEnOrden _ [] = []
repartirEnOrden restantes ((act, necesita) : resto)
  | restantes <= 0 = []
  | otherwise      = (act, dadas) : repartirEnOrden (restantes - dadas) resto
  where
    dadas = min necesita restantes

-- ---------------------------------------------------------------
-- Generación del horario
-- ---------------------------------------------------------------

-- Recibe: la fecha de hoy, las horas disponibles, las materias y las actividades.
-- Devuelve la lista de bloques del horario.
-- PLF: función pura que combina filter, map, partition, sum y composición.
generarHorario :: Day -> Double -> [Materia] -> [Actividad] -> [BloqueHorario]
generarHorario hoy horasDisponibles materias actividades =
  filter ((> 0) . bloqueHoras) (map (aBloque materias) asignadas)
  where
    disponibles = max 0 horasDisponibles
    ordenadas   = ordenarPorPrioridad hoy materias (actividadesPendientes actividades)
    pedidos     = map (\act -> (act, horasNecesarias materias act)) ordenadas
    (urgentes, normales) = partition (esUrgente hoy . fst) pedidos
    paraUrgentes = repartirProporcional disponibles urgentes
    sobrante     = disponibles - sum (map snd paraUrgentes)
    paraNormales = repartirEnOrden sobrante normales
    asignadas    = paraUrgentes ++ paraNormales

-- Convierte un pedido asignado en una fila del horario.
aBloque :: [Materia] -> Pedido -> BloqueHorario
aBloque materias (act, horas) = BloqueHorario
  { bloqueActividadId = actId act
  , bloqueTitulo      = actTitulo act
  , bloqueMateria     = maybe "Sin materia" materiaNombre
                          (buscarMateria (actMateriaId act) materias)
  , bloqueHoras       = redondearAbajo horas
  }

-- Redondea hacia abajo a 2 decimales, para nunca pasarse de las horas disponibles.
redondearAbajo :: Double -> Double
redondearAbajo x = fromIntegral (floor (x * 100 + 1e-9) :: Integer) / 100