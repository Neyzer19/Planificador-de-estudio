{-# LANGUAGE OverloadedStrings #-}
{-# OPTIONS_GHC -Wno-orphans #-}

module Api (iniciarServidor) where

import Control.Concurrent.MVar (MVar, newMVar, withMVar)
import Control.Monad (unless)
import Control.Monad.IO.Class (liftIO)
import Data.Aeson (FromJSON (..), ToJSON (..), eitherDecode, object, withObject, (.:), (.=))
import Data.Char (isSpace)
import Data.List (dropWhileEnd)
import Data.Time.Calendar (Day)
import Data.Time.LocalTime (getZonedTime, localDay, zonedTimeToLocalTime)
import qualified Data.Text.Lazy as TL
import Database.SQLite.Simple (Connection)
import Network.HTTP.Types.Status (Status, status400, status404)
import Network.Wai.Handler.Warp (defaultSettings, setHost, setPort)
import Text.Read (readMaybe)
import Web.Scotty

import BaseDatos
import Planificador (generarHorario)
import Tipos

-- ---------------------------------------------------------------
-- Conversión de los datos a JSON (lo que recibe el navegador)
-- Los nombres de los campos coinciden con los que usa web/app.js.
-- ---------------------------------------------------------------

instance ToJSON Materia where
  toJSON m = object
    [ "id"         .= materiaId m
    , "nombre"     .= materiaNombre m
    , "dificultad" .= show (materiaDificultad m)
    ]

instance ToJSON Actividad where
  toJSON a = object
    [ "id"             .= actId a
    , "titulo"         .= actTitulo a
    , "materiaId"      .= actMateriaId a
    , "fechaEntrega"   .= actFechaEntrega a
    , "horasEstimadas" .= actHorasEstimadas a
    , "completada"     .= actCompletada a
    ]

instance ToJSON BloqueHorario where
  toJSON b = object
    [ "actividadId" .= bloqueActividadId b
    , "titulo"      .= bloqueTitulo b
    , "materia"     .= bloqueMateria b
    , "horas"       .= bloqueHoras b
    ]

-- ---------------------------------------------------------------
-- Datos que envía el navegador
-- ---------------------------------------------------------------

data NuevaMateria = NuevaMateria
  { nmNombre     :: String
  , nmDificultad :: String
  }

instance FromJSON NuevaMateria where
  parseJSON = withObject "NuevaMateria" $ \o ->
    NuevaMateria <$> o .: "nombre" <*> o .: "dificultad"

data NuevaActividad = NuevaActividad
  { naTitulo    :: String
  , naMateriaId :: Int
  , naFecha     :: Day
  , naHoras     :: Double
  }

instance FromJSON NuevaActividad where
  parseJSON = withObject "NuevaActividad" $ \o ->
    NuevaActividad
      <$> o .: "titulo"
      <*> o .: "materiaId"
      <*> o .: "fechaEntrega"
      <*> o .: "horasEstimadas"

newtype HorasDisponibles = HorasDisponibles { hdHoras :: Double }

instance FromJSON HorasDisponibles where
  parseJSON = withObject "HorasDisponibles" $ \o ->
    HorasDisponibles <$> o .: "horas"

-- ---------------------------------------------------------------
-- Validaciones (funciones puras: reciben un dato y devuelven
-- Left con un mensaje de error o Right con el dato limpio)
-- ---------------------------------------------------------------

-- Quita espacios al inicio y al final.
-- PLF: composición de funciones.
recortar :: String -> String
recortar = dropWhileEnd isSpace . dropWhile isSpace

validarTexto :: String -> Int -> String -> Either String String
validarTexto campo maximo crudo
  | null limpio            = Left ("El " ++ campo ++ " no puede estar vacío.")
  | length limpio > maximo = Left ("El " ++ campo ++ " no puede superar "
                                   ++ show maximo ++ " caracteres.")
  | otherwise              = Right limpio
  where
    limpio = recortar crudo

-- PLF: pattern matching sobre el resultado de readMaybe.
validarDificultad :: String -> Either String Dificultad
validarDificultad texto =
  case readMaybe texto of
    Just dificultad -> Right dificultad
    Nothing         -> Left "La dificultad debe ser Bajo, Medio o Alto."

validarRango :: String -> Double -> Double -> Double -> Either String Double
validarRango campo minimo maximo valor
  | valor < minimo || valor > maximo =
      Left ("El " ++ campo ++ " debe estar entre " ++ mostrar minimo
            ++ " y " ++ mostrar maximo ++ ".")
  | otherwise = Right valor
  where
    mostrar :: Double -> String
    mostrar n = show (fromIntegral (round (n * 100) :: Integer) / 100 :: Double)

-- ---------------------------------------------------------------
-- Ayudas para las rutas
-- ---------------------------------------------------------------

-- Responde con un error en JSON y corta la petición.
responderError :: Status -> String -> ActionM a
responderError codigo mensaje = do
  status codigo
  json (object ["error" .= mensaje])
  finish

-- Convierte una validación en un valor, o responde con error 400.
-- PLF: pattern matching sobre Either.
verificar :: Either String a -> ActionM a
verificar (Left mensaje) = responderError status400 mensaje
verificar (Right valor)  = return valor

-- Lee el cuerpo de la petición como JSON.
leerJSON :: FromJSON a => ActionM a
leerJSON = do
  cuerpo <- body
  case eitherDecode cuerpo of
    Left _  -> responderError status400 "Los datos enviados no tienen el formato esperado."
    Right v -> return v

-- Usa la conexión a la base de datos de a una petición a la vez
-- (el MVar funciona como un candado).
conBase :: MVar Connection -> (Connection -> IO a) -> ActionM a
conBase candado accion = liftIO (withMVar candado accion)

-- Fecha de hoy según el reloj de la computadora.
fechaDeHoy :: IO Day
fechaDeHoy = (localDay . zonedTimeToLocalTime) <$> getZonedTime

-- Entrega un archivo de la carpeta web.
servir :: TL.Text -> FilePath -> ActionM ()
servir tipo ruta = do
  setHeader "Content-Type" tipo
  setHeader "Cache-Control" "no-store"
  file ruta

-- ---------------------------------------------------------------
-- Rutas
-- ---------------------------------------------------------------

rutas :: MVar Connection -> ScottyM ()
rutas base = do

  -- Archivos de la interfaz
  get "/"            $ servir "text/html; charset=utf-8"              "web/index.html"
  get "/estilos.css" $ servir "text/css; charset=utf-8"               "web/estilos.css"
  get "/api.js"      $ servir "application/javascript; charset=utf-8" "web/api.js"
  get "/app.js"      $ servir "application/javascript; charset=utf-8" "web/app.js"

  -- Todo lo que la página necesita para dibujarse
  get "/api/estado" $ do
    (materias, actividades, horas) <- conBase base $ \c ->
      (,,) <$> listarMaterias c <*> listarActividades c <*> obtenerHorasDisponibles c
    json (object
      [ "materias"         .= materias
      , "actividades"      .= actividades
      , "horasDisponibles" .= horas
      ])

  post "/api/materias" $ do
    nueva  <- leerJSON
    nombre <- verificar (validarTexto "nombre" 60 (nmNombre nueva))
    dific  <- verificar (validarDificultad (nmDificultad nueva))
    ident  <- conBase base $ \c -> guardarMateria c nombre dific
    json (object ["id" .= ident])

  post "/api/actividades" $ do
    nueva  <- leerJSON
    titulo <- verificar (validarTexto "título" 80 (naTitulo nueva))
    horas  <- verificar (validarRango "tiempo estimado" 0.25 500 (naHoras nueva))
    materias <- conBase base listarMaterias
    unless (any ((== naMateriaId nueva) . materiaId) materias) $
      responderError status400 "La materia seleccionada no existe."
    ident <- conBase base $ \c ->
      guardarActividad c titulo (naMateriaId nueva) (naFecha nueva) horas
    json (object ["id" .= ident])

  put "/api/actividades/:id/completar" $ do
    ident <- captureParam "id"
    actividades <- conBase base listarActividades
    unless (any ((== ident) . actId) actividades) $
      responderError status404 "La actividad no existe."
    conBase base $ \c -> marcarCompletada c ident
    json (object ["ok" .= True])

  put "/api/horas" $ do
    datos <- leerJSON
    horas <- verificar (validarRango "número de horas" 0 1000 (hdHoras datos))
    conBase base $ \c -> guardarHorasDisponibles c horas
    json (object ["ok" .= True])

  -- Aquí se usa la lógica de la Fase 3: lee los datos de la base,
  -- se los pasa a la función pura generarHorario y guarda el resultado.
  post "/api/horario" $ do
    hoy <- liftIO fechaDeHoy
    bloques <- conBase base $ \c -> do
      materias    <- listarMaterias c
      actividades <- listarActividades c
      horas       <- obtenerHorasDisponibles c
      let horario = generarHorario hoy horas materias actividades
      guardarHorario c hoy horario
      return horario
    json (object ["bloques" .= bloques])

-- ---------------------------------------------------------------
-- Arranque
-- ---------------------------------------------------------------

-- Arranca el servidor en el puerto indicado, solo accesible desde esta computadora.
iniciarServidor :: Connection -> Int -> IO ()
iniciarServidor conn puerto = do
  candado <- newMVar conn
  let opciones = defaultOptions
        { verbose  = 0
        , settings = setPort puerto (setHost "127.0.0.1" defaultSettings)
        }
  scottyOpts opciones (rutas candado)