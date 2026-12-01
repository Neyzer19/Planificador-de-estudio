"use strict";

// Capa de datos conectada al servidor de Haskell.
// Mismas funciones que en la Fase 6, pero ahora hablan con las rutas /api/...

const Api = (() => {
  async function pedir(metodo, ruta, cuerpo) {
    const opciones = { method: metodo, headers: {} };
    if (cuerpo !== undefined) {
      opciones.headers["Content-Type"] = "application/json";
      opciones.body = JSON.stringify(cuerpo);
    }

    let respuesta;
    try {
      respuesta = await fetch(ruta, opciones);
    } catch (error) {
      throw new Error("No se pudo conectar con el servidor de Haskell. ¿Sigue en ejecución?");
    }

    let datos = null;
    try {
      datos = await respuesta.json();
    } catch (error) {
      datos = null;
    }

    if (!respuesta.ok) {
      throw new Error(datos && datos.error ? datos.error : "Error " + respuesta.status);
    }
    return datos;
  }

  return {
    modo: "servidor",

    obtenerEstado() {
      return pedir("GET", "/api/estado");
    },

    crearMateria(nombre, dificultad) {
      return pedir("POST", "/api/materias", { nombre, dificultad });
    },

    crearActividad(titulo, materiaId, fechaEntrega, horasEstimadas) {
      return pedir("POST", "/api/actividades", { titulo, materiaId, fechaEntrega, horasEstimadas });
    },

    completarActividad(id) {
      return pedir("PUT", "/api/actividades/" + id + "/completar");
    },

    guardarHoras(horas) {
      return pedir("PUT", "/api/horas", { horas });
    },

    // Haskell calcula el horario real con generarHorario.
    generarHorario() {
      return pedir("POST", "/api/horario");
    }
  };
})();