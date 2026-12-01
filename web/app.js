"use strict";

// Estado local: una copia de lo que devuelve Api, solo para dibujarlo.
let estado = { materias: [], actividades: [], horasDisponibles: 0 };
let horarioVisible = false;

const $ = (id) => document.getElementById(id);

// ---------------------------------------------------------------
// Utilidades de presentacion
// ---------------------------------------------------------------

function crear(etiqueta, clase, texto) {
  const el = document.createElement(etiqueta);
  if (clase) el.className = clase;
  if (texto !== undefined) el.textContent = texto;
  return el;
}

function formatoHoras(n) {
  return String(Math.round(Number(n) * 100) / 100);
}

// "2026-11-30" -> "30 nov 2026". Se arma a mano para evitar desfases de zona horaria.
function formatoFecha(iso) {
  const [anio, mes, dia] = iso.split("-").map(Number);
  return new Date(anio, mes - 1, dia).toLocaleDateString("es-MX", {
    day: "numeric", month: "short", year: "numeric"
  });
}

function nombreMateria(id) {
  const m = estado.materias.find((x) => x.id === id);
  return m ? m.nombre : "Sin materia";
}

let temporizadorMensaje = null;
function mostrarMensaje(texto, tipo) {
  const caja = $("mensaje");
  caja.textContent = texto;
  caja.className = "mensaje " + tipo;
  clearTimeout(temporizadorMensaje);
  temporizadorMensaje = setTimeout(() => caja.classList.add("oculto"), 4000);
}

// ---------------------------------------------------------------
// Dibujo de cada seccion
// ---------------------------------------------------------------

function dibujarHoras() {
  $("input-horas").value = estado.horasDisponibles;
}

function dibujarMaterias() {
  const lista = $("lista-materias");
  lista.replaceChildren();
  for (const m of estado.materias) {
    const li = crear("li");
    li.append(crear("span", "titulo", m.nombre), crear("span", "etiqueta " + m.dificultad, m.dificultad));
    lista.append(li);
  }

  const select = $("actividad-materia");
  const elegida = select.value;
  select.replaceChildren();
  for (const m of estado.materias) {
    const opcion = crear("option", "", m.nombre);
    opcion.value = m.id;
    select.append(opcion);
  }
  if (elegida) select.value = elegida;
}

function filaActividad(act, conBoton) {
  const li = crear("li", conBoton ? "" : "hecha");
  const datos = crear("div", "dato");
  datos.append(
    crear("div", "titulo", act.titulo),
    crear("div", "detalle",
      nombreMateria(act.materiaId) + " · entrega " + formatoFecha(act.fechaEntrega) +
      " · " + formatoHoras(act.horasEstimadas) + " h estimadas")
  );
  li.append(datos);

  if (conBoton) {
    const boton = crear("button", "boton boton-chico", "Completar");
    boton.type = "button";
    boton.addEventListener("click", () => alCompletar(act.id));
    li.append(boton);
  }
  return li;
}

function dibujarActividades() {
  const pendientes  = estado.actividades.filter((a) => !a.completada);
  const completadas = estado.actividades.filter((a) => a.completada);

  $("cuenta-pendientes").textContent  = "(" + pendientes.length + ")";
  $("cuenta-completadas").textContent = "(" + completadas.length + ")";
  $("vacio-pendientes").classList.toggle("oculto", pendientes.length > 0);

  $("lista-pendientes").replaceChildren(...pendientes.map((a) => filaActividad(a, true)));
  $("lista-completadas").replaceChildren(...completadas.map((a) => filaActividad(a, false)));
}

function dibujarHorario(resultado) {
  const bloques = resultado.bloques;
  const total = bloques.reduce((suma, b) => suma + b.horas, 0);
  const contenedor = $("tabla-horario");
  contenedor.replaceChildren();

  $("vacio-horario").classList.add("oculto");
  $("resumen-horario").classList.add("oculto");

  if (bloques.length === 0) {
    $("vacio-horario").textContent =
      "No hay nada que planificar: no hay actividades pendientes o no hay horas disponibles.";
    $("vacio-horario").classList.remove("oculto");
    return;
  }

  $("resumen-horario").textContent =
    "Total planificado: " + formatoHoras(total) + " h de " +
    formatoHoras(estado.horasDisponibles) + " h disponibles";
  $("resumen-horario").classList.remove("oculto");

  const tabla = crear("table");
  const cabecera = crear("tr");
  for (const nombre of ["Actividad", "Materia", "Horas", "Reparto"]) {
    cabecera.append(crear("th", "", nombre));
  }
  tabla.append(cabecera);

  const referencia = estado.horasDisponibles > 0 ? estado.horasDisponibles : total;
  for (const b of bloques) {
    const fila = crear("tr");
    const barra = crear("div", "barra");
    const relleno = crear("div");
    relleno.style.width = Math.min(100, (b.horas / referencia) * 100) + "%";
    barra.append(relleno);
    const celdaBarra = crear("td");
    celdaBarra.append(barra);

    fila.append(
      crear("td", "", b.titulo),
      crear("td", "", b.materia),
      crear("td", "", formatoHoras(b.horas) + " h"),
      celdaBarra
    );
    tabla.append(fila);
  }
  contenedor.append(tabla);
}

function dibujarTodo() {
  dibujarHoras();
  dibujarMaterias();
  dibujarActividades();
}

// ---------------------------------------------------------------
// Acciones (cada una pide algo a Api y vuelve a dibujar)
// ---------------------------------------------------------------

async function cargar() {
  estado = await Api.obtenerEstado();
  dibujarTodo();
}

// Si el horario ya estaba en pantalla, se vuelve a pedir tras cualquier cambio.
async function refrescarHorario() {
  if (!horarioVisible) return;
  dibujarHorario(await Api.generarHorario());
}

async function ejecutar(accion, textoExito) {
  try {
    await accion();
    await cargar();
    await refrescarHorario();
    if (textoExito) mostrarMensaje(textoExito, "ok");
    return true;
  } catch (error) {
    mostrarMensaje("No se pudo completar la acción: " + error.message, "error");
    return false;
  }
}

function alCompletar(id) {
  ejecutar(() => Api.completarActividad(id), "Actividad marcada como completada.");
}

$("form-horas").addEventListener("submit", (e) => {
  e.preventDefault();
  const horas = parseFloat($("input-horas").value);
  if (Number.isNaN(horas) || horas < 0) {
    mostrarMensaje("Escribe un número de horas válido (0 o más).", "error");
    return;
  }
  ejecutar(() => Api.guardarHoras(horas), "Horas disponibles guardadas.");
});

$("form-materia").addEventListener("submit", (e) => {
  e.preventDefault();
  const nombre = $("materia-nombre").value.trim();
  if (nombre === "") {
    mostrarMensaje("Escribe el nombre de la materia.", "error");
    return;
  }
  ejecutar(() => Api.crearMateria(nombre, $("materia-dificultad").value), "Materia agregada.")
        .then((ok) => { if (ok) $("form-materia").reset(); });
});

$("form-actividad").addEventListener("submit", (e) => {
  e.preventDefault();
  const titulo  = $("actividad-titulo").value.trim();
  const materia = parseInt($("actividad-materia").value, 10);
  const fecha   = $("actividad-fecha").value;
  const horas   = parseFloat($("actividad-horas").value);

  if (titulo === "" || Number.isNaN(materia) || fecha === "") {
    mostrarMensaje("Completa el título, la materia y la fecha. Si no hay materias, agrega una primero.", "error");
    return;
  }
  if (Number.isNaN(horas) || horas <= 0) {
    mostrarMensaje("El tiempo estimado debe ser mayor que 0.", "error");
    return;
  }
  ejecutar(() => Api.crearActividad(titulo, materia, fecha, horas), "Actividad agregada.")
        .then((ok) => { if (ok) $("form-actividad").reset(); });
});

$("boton-horario").addEventListener("click", async () => {
  try {
    horarioVisible = true;
    dibujarHorario(await Api.generarHorario());
    $("boton-horario").textContent = "Reorganizar horario";
  } catch (error) {
    mostrarMensaje("No se pudo generar el horario: " + error.message, "error");
  }
});

// ---------------------------------------------------------------
// Arranque
// ---------------------------------------------------------------

if (Api.modo === "demo") $("aviso-demo").classList.remove("oculto");
cargar().catch((error) => {
  mostrarMensaje("No se pudieron cargar los datos: " + error.message, "error");
});