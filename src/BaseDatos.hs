{-# LANGUAGE OverloadedStrings #-}

module BaseDatos
  ( abrirBase
  , cerrarBase
  , guardarMateria
  , listarMaterias
  , guardarActividad
  , listarActividades
  , marcarCompletada
  , guardarHorasDisponibles
  , obtenerHorasDisponibles
  , guardarHorario
  , obtenerHorario
  ) where

import Data.Maybe (fromMaybe, mapMaybe)
import Data.Time.Calendar (Day)
import Data.Time.Format (defaultTimeLocale, parseTimeM)
import Database.SQLite.Simple
import Text.Read (readMaybe)
import Tipos

-- ---------------------------------------------------------------
-- Abrir y cerrar
-- ---------------------------------------------------------------

-- Abre (o crea) el archivo de base de datos y deja listas las tablas.
-- Con la ruta ":memory:" crea una base temporal que desaparece al cerrar.
abrirBase :: FilePath -> IO Connection
abrirBase ruta = do
  conn <- open ruta
  execute_ conn "PRAGMA foreign_keys = ON"
  crearTablas conn
  return conn

cerrarBase :: Connection -> IO ()
cerrarBase = close

-- "IF NOT EXISTS" hace que sea seguro llamarla cada vez que se abre la base.
crearTablas :: Connection -> IO ()
crearTablas conn = do
  execute_ conn
    "CREATE TABLE IF NOT EXISTS materias (\
    \ id INTEGER PRIMARY KEY AUTOINCREMENT,\
    \ nombre TEXT NOT NULL,\
    \ dificultad TEXT NOT NULL)"
  execute_ conn
    "CREATE TABLE IF NOT EXISTS actividades (\
    \ id INTEGER PRIMARY KEY AUTOINCREMENT,\
    \ titulo TEXT NOT NULL,\
    \ materia_id INTEGER NOT NULL REFERENCES materias(id),\
    \ fecha_entrega TEXT NOT NULL,\
    \ horas_estimadas REAL NOT NULL,\
    \ completada INTEGER NOT NULL DEFAULT 0)"
  execute_ conn
    "CREATE TABLE IF NOT EXISTS config (\
    \ id INTEGER PRIMARY KEY CHECK (id = 1),\
    \ horas_disponibles REAL NOT NULL)"
  execute_ conn
    "CREATE TABLE IF NOT EXISTS horarios (\
    \ id INTEGER PRIMARY KEY AUTOINCREMENT,\
    \ actividad_id INTEGER NOT NULL,\
    \ titulo TEXT NOT NULL,\
    \ materia TEXT NOT NULL,\
    \ horas REAL NOT NULL,\
    \ generado_el TEXT NOT NULL)"

-- ---------------------------------------------------------------
-- Materias
-- ---------------------------------------------------------------

-- Guarda una materia nueva y devuelve el id que le asignó la base.
guardarMateria :: Connection -> String -> Dificultad -> IO Int
guardarMateria conn nombre dif = do
  execute conn
    "INSERT INTO materias (nombre, dificultad) VALUES (?, ?)"
    (nombre, show dif)
  fromIntegral <$> lastInsertRowId conn

listarMaterias :: Connection -> IO [Materia]
listarMaterias conn = do
  filas <- query_ conn
    "SELECT id, nombre, dificultad FROM materias ORDER BY id"
    :: IO [(Int, String, String)]
  return (map aMateria filas)

-- PLF: pattern matching sobre una tupla. Si el texto de dificultad
-- no se reconoce, se usa Medio.
aMateria :: (Int, String, String) -> Materia
aMateria (ident, nombre, dif) =
  Materia ident nombre (fromMaybe Medio (readMaybe dif))

-- ---------------------------------------------------------------
-- Actividades
-- ---------------------------------------------------------------

-- Guarda una actividad nueva (sin completar) y devuelve su id.
-- Falla si la materia indicada no existe.
guardarActividad :: Connection -> String -> Int -> Day -> Double -> IO Int
guardarActividad conn titulo materiaIdent fecha horas = do
  execute conn
    "INSERT INTO actividades (titulo, materia_id, fecha_entrega, horas_estimadas)\
    \ VALUES (?, ?, ?, ?)"
    (titulo, materiaIdent, show fecha, horas)
  fromIntegral <$> lastInsertRowId conn

listarActividades :: Connection -> IO [Actividad]
listarActividades conn = do
  filas <- query_ conn
    "SELECT id, titulo, materia_id, fecha_entrega, horas_estimadas, completada\
    \ FROM actividades ORDER BY id"
    :: IO [(Int, String, Int, String, Double, Int)]
  -- mapMaybe descarta cualquier fila cuya fecha no se pueda leer.
  return (mapMaybe aActividad filas)

aActividad :: (Int, String, Int, String, Double, Int) -> Maybe Actividad
aActividad (ident, titulo, materiaIdent, fechaTexto, horas, completada) = do
  fecha <- parseTimeM True defaultTimeLocale "%Y-%m-%d" fechaTexto
  return (Actividad ident titulo materiaIdent fecha horas (completada /= 0))

marcarCompletada :: Connection -> Int -> IO ()
marcarCompletada conn ident =
  execute conn "UPDATE actividades SET completada = 1 WHERE id = ?" (Only ident)

-- ---------------------------------------------------------------
-- Horas disponibles
-- ---------------------------------------------------------------

-- Hay una sola fila (id = 1). INSERT OR REPLACE la crea o la sobrescribe.
guardarHorasDisponibles :: Connection -> Double -> IO ()
guardarHorasDisponibles conn horas =
  execute conn
    "INSERT OR REPLACE INTO config (id, horas_disponibles) VALUES (1, ?)"
    (Only horas)

-- Si todavía no se guardó nada, devuelve 0.
obtenerHorasDisponibles :: Connection -> IO Double
obtenerHorasDisponibles conn = do
  filas <- query_ conn
    "SELECT horas_disponibles FROM config WHERE id = 1"
    :: IO [Only Double]
  -- PLF: pattern matching sobre la lista de resultados.
  return (case filas of
            (Only horas : _) -> horas
            []               -> 0)

-- ---------------------------------------------------------------
-- Horario
-- ---------------------------------------------------------------

-- Reemplaza el horario guardado por uno nuevo. Todo ocurre dentro de una
-- transacción: o se guarda completo, o no cambia nada.
guardarHorario :: Connection -> Day -> [BloqueHorario] -> IO ()
guardarHorario conn hoy bloques =
  withTransaction conn $ do
    execute_ conn "DELETE FROM horarios"
    mapM_ insertar bloques
  where
    insertar b =
      execute conn
        "INSERT INTO horarios (actividad_id, titulo, materia, horas, generado_el)\
        \ VALUES (?, ?, ?, ?, ?)"
        (bloqueActividadId b, bloqueTitulo b, bloqueMateria b, bloqueHoras b, show hoy)

obtenerHorario :: Connection -> IO [BloqueHorario]
obtenerHorario conn = do
  filas <- query_ conn
    "SELECT actividad_id, titulo, materia, horas FROM horarios ORDER BY id"
    :: IO [(Int, String, String, Double)]
  return (map (\(a, t, m, h) -> BloqueHorario a t m h) filas)