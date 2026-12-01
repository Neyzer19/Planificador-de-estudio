module Tipos
  ( Dificultad (..)
  , Materia (..)
  , Actividad (..)
  , BloqueHorario (..)
  ) where

import Data.Time.Calendar (Day)

-- Nivel de dificultad de una materia.
data Dificultad = Bajo | Medio | Alto
  deriving (Show, Read, Eq, Ord)

-- Una materia del estudiante.
data Materia = Materia
  { materiaId          :: Int
  , materiaNombre      :: String
  , materiaDificultad  :: Dificultad
  } deriving (Show, Eq)

-- Una tarea, actividad o examen pendiente.
data Actividad = Actividad
  { actId             :: Int
  , actTitulo         :: String
  , actMateriaId      :: Int
  , actFechaEntrega   :: Day
  , actHorasEstimadas :: Double
  , actCompletada     :: Bool
  } deriving (Show, Eq)

-- Una fila del horario generado: cuántas horas dedicar a qué actividad.
data BloqueHorario = BloqueHorario
  { bloqueActividadId :: Int
  , bloqueTitulo      :: String
  , bloqueMateria     :: String
  , bloqueHoras       :: Double
  } deriving (Show, Eq)