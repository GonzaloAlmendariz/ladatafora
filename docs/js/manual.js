import { ampliar } from "./ampliar.js";
import { copiar } from "./copiar.js";

// Índice de los manuales. Los títulos del tercer nivel se ven solo en la sección que se está leyendo
(() => {
  const doc = document.querySelector(".doc");
  const titulos = [...doc.querySelectorAll(":scope > section > h2, :scope > section > section > h3, :scope > section > section > section > h4")];
  const indice = document.createElement("details");
  indice.className = "doc-toc";
  // Con menos de 75em el índice es una barra fija que dice en qué sección se está y abre un panel
  indice.innerHTML = '<summary><b>Contenido</b><span></span></summary><div class="panel-toc"><ul></ul></div>';
  const lugar = indice.querySelector("summary span");
  const lista = indice.querySelector("ul");
  const enlaces = new Map();
  let seccion;
  titulos.forEach((t) => {
    const li = document.createElement("li");
    const a = document.createElement("a");
    if (t.tagName === "H3") li.className = "sub";
    if (t.tagName === "H4") li.className = "sub sub-2";
    else seccion = a;
    a.href = "#" + encodeURIComponent(t.parentElement.id);
    a.textContent = t.textContent.trim();
    li.append(a);
    lista.append(li);
    enlaces.set(t, { a, li, seccion });
  });

  const ancha = matchMedia("(min-width: 75em)");
  indice.open = ancha.matches;
  ancha.addEventListener("change", () => (indice.open = ancha.matches));
  lista.addEventListener("click", () => {
    if (!ancha.matches) indice.open = false;
  });

  document.addEventListener("pointerdown", (e) => {
    if (!ancha.matches && !indice.contains(e.target)) indice.open = false;
  });
  indice.addEventListener("keydown", (e) => {
    if (e.key !== "Escape" || ancha.matches || !indice.open || e.target.value) return;
    indice.open = false;
    indice.querySelector("summary").focus();
  });

  const caja = document.createElement("div");
  caja.className = "doc-layout";
  doc.before(caja);
  caja.append(indice, doc);

  let actual;
  const marcar = () => {
    const t = titulos.findLast((e) => e.getBoundingClientRect().top < innerHeight * 0.3) ?? titulos[0];
    if (t === actual) return;
    actual = t;
    const { a: activo, seccion: abierta } = enlaces.get(t);
    enlaces.forEach(({ a, li, seccion: s }) => {
      a.classList.toggle("activo", a === activo);
      a.classList.toggle("abierto", a === abierta && a !== activo);
      if (li.classList.contains("sub-2")) li.hidden = s !== abierta;
    });
    lugar.textContent = t.getBoundingClientRect().top < innerHeight * 0.3 ? activo.textContent : "";
    seguir();
  };
  // El índice se desplaza por su cuenta para que la sección actual quede a la vista
  const seguir = () => {
    if (lista.hidden || !indice.open) return;
    const marco = ancha.matches ? indice : lista.parentElement;
    const r = enlaces.get(actual).a.getBoundingClientRect();
    const c = marco.getBoundingClientRect();
    if (r.top < c.top + 60 || r.bottom > c.bottom - 60) marco.scrollTop += r.top - c.top - c.height / 3;
  };
  indice.addEventListener("toggle", seguir);
  let pendiente;
  addEventListener(
    "scroll",
    () => {
      cancelAnimationFrame(pendiente);
      pendiente = requestAnimationFrame(marcar);
    },
    { passive: true },
  );
  marcar();
})();

// Resultados largos de R: se ve el inicio y un botón muestra el resto
(() => {
  document.querySelectorAll(".doc .cell-output pre").forEach((pre) => {
    if (pre.textContent.split("\n").length < 32) return;
    const caja = pre.parentElement;
    const boton = document.createElement("button");
    boton.type = "button";
    boton.className = "mas";
    const poner = (abierto) => {
      caja.classList.toggle("corta", !abierto);
      boton.setAttribute("aria-expanded", abierto);
      boton.textContent = abierto ? "Reducir resultado" : "Mostrar resultado completo";
    };
    boton.addEventListener("click", () => {
      const abierto = caja.classList.contains("corta");
      poner(abierto);
      if (!abierto) caja.closest(".cell").scrollIntoView({ block: "start" });
    });
    poner(false);
    caja.append(boton);
  });
})();

// Listas de casos observados: se ven los primeros cinco y un botón muestra los demás
(() => {
  document.querySelectorAll(".doc table").forEach((tabla) => {
    const filas = [...tabla.tBodies[0].rows];
    if (tabla.tHead?.textContent.trim().startsWith("_uuid") !== true || filas.length < 10) return;
    tabla.classList.add("casos-lista");
    const boton = document.createElement("button");
    boton.type = "button";
    boton.className = "mas";
    const poner = (abierto) => {
      tabla.classList.toggle("casos-5", !abierto);
      boton.setAttribute("aria-expanded", abierto);
      boton.textContent = abierto ? "Mostrar 5 casos" : `Mostrar ${filas.length} casos`;
    };
    boton.addEventListener("click", () => {
      const abierto = tabla.classList.contains("casos-5");
      poner(abierto);
      if (!abierto) tabla.scrollIntoView({ block: "center" });
    });
    poner(false);
    (tabla.closest(".tabla") ?? tabla).after(boton);
  });
})();

// Un resultado más ancho que media página va debajo de su código
(() => {
  const celdas = [...document.querySelectorAll(".doc .cell:has(> .code-copy-outer-scaffold + :is(.cell-output, .cell-output-display))")];
  const ajustar = () => {
    celdas.forEach((c) => c.classList.remove("ancha"));
    const anchas = celdas.filter((c) => [...c.querySelectorAll(".cell-output pre, .cell-output-display :is(.tabla, .table-responsive, div[style*=overflow])")].some((p) => p.scrollWidth > p.clientWidth + 1));
    anchas.forEach((c) => c.classList.add("ancha"));
  };
  matchMedia("(min-width: 87.5em)").addEventListener("change", ajustar);
  document.fonts.ready.then(ajustar);
  ajustar();
})();

// Tablas de texto: en el teléfono cada fila se lee como una ficha, con el nombre de la columna sobre cada dato
(() => {
  document.querySelectorAll(".doc .tabla table:not(.gt_table)").forEach((tabla) => {
    const columnas = [...tabla.querySelectorAll("thead th")].map((th) => th.textContent.trim());
    const filas = [...tabla.querySelectorAll("tbody tr")];
    if (columnas.length < 2 || columnas.length > 5 || filas.some((f) => f.cells.length !== columnas.length)) return;
    const letras = filas.reduce((n, f) => n + f.textContent.length, 0) / filas.length;
    if (letras < 40) return; // las tablas de cifras se quedan como tablas
    tabla.classList.add("fichas");
    if (columnas.length === 2) tabla.classList.add("de-dos");
    if (columnas[0] === "Código") tabla.classList.add("con-codigo");
    filas.forEach((f) => [...f.cells].forEach((c, i) => i && (c.dataset.columna = columnas[i])));
  });
})();

// Diagramas de la guía de Prosecnur: cada función lleva a su explicación.
// Posición de cada recuadro en la imagen: izquierda, arriba, ancho y alto, en porcentaje
(() => {
  const diagramas = {
    "img/diagramas/Limpieza_consistencia_datos_trim.webp": [
      ["leer_xlsform_limpieza", 23.7, 17, 27.2, 3.8, "leer_xlsform_limpieza"],
      ["GraficarPreguntas", 55.6, 17, 27.2, 3.8, "graficarpreguntas"],
      ["GraficarSecciones", 55.6, 22.7, 27.2, 3.8, "graficarsecciones"],
      ["generar_plan_limpieza", 23.7, 30.6, 27.2, 3.8, "generar_plan_limpieza"],
      ["exportar_plan_limpieza", 23.7, 36.7, 27.2, 3.8, "exportar_plan_limpieza"],
      ["cargar_plan_excel", 23.7, 51.7, 27.2, 3.8, "cargar_plan_excel"],
      ["lector_limpieza", 35.4, 60.2, 27.2, 4.3, "lectura-de-datos-y-lector_limpieza"],
      ["evaluar_consistencia", 35.4, 79.2, 27.2, 4.3, "evaluar_consistencia"],
      ["observaciones_regla", 8.3, 89.4, 23, 3.5, "observaciones_regla"],
      ["total_inconsistencias", 37.2, 89.4, 23, 3.5, "total_inconsistencias"],
      ["reporte_bloques", 66.2, 89.4, 23, 3.4, "reporte_bloques"],
      ["render_bloques_kable", 66.2, 95.6, 23, 3.5, "render_bloques_kable"],
    ],
    "img/diagramas/flujo_codif.webp": [
      ["leer_instrumento_xlsform", 24.3, 13.8, 27.5, 3.5, "lectura-del-instrumento-para-codificación"],
      ["codif_detector_repeat", 56, 20.6, 27.5, 3.3, "variante-repeat-detección-de-secciones-repetidas"],
      ["leer_datos", 23.8, 33.4, 27.5, 3.3, "leer_datos"],
      ["lector_codif_repeat", 56, 33.4, 27.5, 3.3, "datos-con-repeats-lector-multitabla"],
      ["escribir_plantilla_familias", 23.8, 43.2, 27.5, 3.3, "escribir_plantilla_familias"],
      ["escribir_plantilla_familias_repeat", 54.7, 43.2, 30.1, 3.3, "escribir_plantilla_familias_repeat-versión-multitabla-para-grupos-repetidos"],
      ["leer_familias_clasificar", 23.8, 57.7, 27.5, 3.6, "lector-de-la-plantilla-de-excel-de-familias"],
      ["leer_familias_clasificar_repeat", 54.7, 57.7, 30.1, 3.3, "lector-de-la-plantilla-repeat-aware-multitabla"],
      ["construir_plantilla_desde_familias", 18.9, 68.1, 30.8, 3.3, "constructor-de-plantilla-de-codificación"],
      ["construir_plantilla_desde_familias_repeat", 56, 68.1, 35.9, 3.3, "formularios-con-grupos-repeat-versión-repeat-aware"],
      ["exportar_plantilla_codificacion_xlsx", 31.6, 75.6, 45.7, 3.3, "plantilla-editable-de-codificación"],
      ["ppra_adaptar_data", 19.6, 88.3, 30.9, 3.6, "cb86"],
      ["ppra_adaptar_instrumento", 19.6, 95.5, 30.9, 3.6, "cb87"],
    ],
  };
  Object.entries(diagramas).forEach(([archivo, zonas]) => {
    const img = document.querySelector(`.doc img[src="${archivo}"]`);
    if (!img) return;
    const marco = document.createElement("div");
    marco.className = "diagrama";
    // En el teléfono el diagrama conserva un tamaño legible y se desplaza hacia los lados
    const ventana = document.createElement("div");
    ventana.className = "diagrama-ventana";
    ventana.tabIndex = 0;
    ventana.setAttribute("role", "group");
    ventana.setAttribute("aria-label", img.alt);
    img.before(ventana);
    ventana.append(marco);
    marco.append(img);
    zonas.forEach(([funcion, x, y, ancho, alto, destino]) => {
      if (!document.getElementById(destino)) return;
      const a = document.createElement("a");
      a.href = "#" + encodeURIComponent(destino);
      a.setAttribute("aria-label", `${funcion}()`);
      a.title = `Ir a ${funcion}()`;
      a.style.cssText = `left:${x}%;top:${y}%;width:${ancho}%;height:${alto}%`;
      marco.append(a);
    });
    const nota = document.createElement("p");
    nota.className = "diagrama-nota";
    nota.textContent = "Cada función del diagrama es un enlace a su explicación.";
    ventana.before(nota);
  });
})();

// Galería de IncoreR: el primer gráfico de cada función lleva a su explicación
(() => {
  const seccion = document.querySelector(".man.inc ~ .doc-layout #tablas-y-gráficos");
  if (!seccion) return;
  const familias = [
    ["general", "Índice general y pilares"],
    ["indc", "Puntaje de un indicador"],
    ["valor", "Valor de un indicador"],
    ["bivalor", "Relación entre indicadores"],
  ];
  const galeria = document.createElement("div");
  galeria.className = "galeria";
  const vistas = new Set();
  const grupos = new Map(
    familias.map(([clave, nombre]) => {
      const lista = document.createElement("ul");
      lista.setAttribute("aria-label", nombre);
      const titulo = document.createElement("p");
      titulo.textContent = nombre;
      const grupo = document.createElement("div");
      grupo.append(titulo, lista);
      return [clave, { grupo, lista }];
    }),
  );
  seccion.querySelectorAll(".cell figure img").forEach((img) => {
    const codigo = img.closest(".cell").querySelector("code")?.textContent ?? "";
    const funcion = codigo.match(/\b(general|indc|valor|bivalor)_\w+(?=\()/);
    if (!funcion || vistas.has(funcion[0])) return;
    vistas.add(funcion[0]);
    const celda = img.closest(".cell");
    celda.id ||= `ver-${funcion[0]}`;
    const a = document.createElement("a");
    a.href = `#${celda.id}`;
    const mini = document.createElement("img");
    Object.assign(mini, { loading: "lazy", alt: "", src: img.getAttribute("src") });
    const nombre = document.createElement("code");
    nombre.innerHTML = `${funcion[0].replaceAll("_", "_<wbr>")}()`; // se parte solo en el guion bajo
    a.append(mini, nombre);
    const li = document.createElement("li");
    li.append(a);
    grupos.get(funcion[1]).lista.append(li);
  });
  grupos.forEach(({ grupo, lista }) => lista.children.length && galeria.append(grupo));
  if (vistas.size) seccion.querySelector("h2").after(galeria);
})();

// Capturas de Excel de la guía: a todo el ancho, y en el teléfono se desplazan hacia los lados
(() => {
  document.querySelectorAll('.doc img:is([src*="clipboard"], [src^="images/"])').forEach((img) => {
    if (img.getAttribute("width") < 1000) return;
    const ventana = document.createElement("div");
    ventana.className = "diagrama-ventana captura";
    ventana.tabIndex = 0;
    ventana.setAttribute("role", "group");
    ventana.setAttribute("aria-label", img.alt);
    img.before(ventana);
    ventana.append(img);
  });
})();

// Dos figuras seguidas van lado a lado en pantallas anchas
(() => {
  document.querySelectorAll(".doc section > .quarto-figure + .quarto-figure").forEach((segunda) => {
    const primera = segunda.previousElementSibling;
    if (!primera?.matches(".quarto-figure")) return;
    const par = document.createElement("div");
    par.className = "figuras-par";
    primera.before(par);
    par.append(primera, segunda);
  });
})();

// Índice de funciones de IncoreR: cada nombre lleva a su primer ejemplo
(() => {
  const ejemplos = [...document.querySelectorAll(".doc pre.sourceCode")].map((p) => [p.closest(".cell, .code-copy-outer-scaffold, div.sourceCode") ?? p, p.textContent]);
  document.querySelectorAll('.doc [id="índice-de-funciones"] td:first-child > code').forEach((nombre) => {
    const funcion = nombre.textContent.replace(/\(.*/, "").trim();
    const uso = new RegExp(`(^|[^\\w.])${funcion}\\(`);
    const celda = ejemplos.find(([, codigo]) => uso.test(codigo))?.[0];
    if (!celda) return;
    celda.id ||= `ver-${funcion}`;
    const a = document.createElement("a");
    a.href = `#${celda.id}`;
    nombre.before(a);
    a.append(nombre);
  });
})();

// Las tablas de más de 40 filas van en dos columnas cuando el ancho lo permite
document.querySelectorAll(".doc .tabla > table").forEach((tabla) => {
  const filas = [...tabla.tBodies[0].rows];
  if (filas.length < 40 || !matchMedia("(min-width: 90em)").matches) return;
  const caja = tabla.parentElement;
  const segunda = caja.cloneNode(true);
  segunda.querySelector("caption").textContent += ", continuación";
  segunda.querySelector("tbody").replaceChildren(...filas.slice(Math.ceil(filas.length / 2)));
  const doble = document.createElement("div");
  doble.className = "tabla-doble";
  caja.before(doble);
  doble.append(caja, segunda);
});

// Ampliación de los gráficos y capturas
ampliar(".doc figure img, .doc .captura img", ".galeria");

// Buscador: secciones que contienen el texto, sin distinguir tildes ni mayúsculas.
// Si ninguna lo contiene tal cual, secciones que reúnen palabras de la misma familia
(() => {
  const indice = document.querySelector(".doc-toc");
  const lista = indice.querySelector("ul");
  const simple = (t) => t.normalize("NFD").replace(/[\u0300-\u036f]/g, "").toLowerCase();
  const bloques = [];
  // El texto se prepara al empezar a buscar, para no demorar la apertura de la página
  const preparar = () => {
    if (bloques.length) return;
    let titulo = null;
    document.querySelectorAll(".doc :is(h2, h3, h4, h5, p, li, td, pre, figcaption, caption)").forEach((e) => {
      if (e.closest(".galeria, .diagrama-nota")) return;
      if (/^H[2-4]$/.test(e.tagName)) titulo = e;
      if (!titulo || (e.tagName === "LI" && e.querySelector("p"))) return;
      const texto = e.textContent.replace(/\s+/g, " ").trim();
      // Con la misma longitud, la posición hallada en el texto simple vale para el original
      const llano = [...texto].map((l) => simple(l)[0] ?? " ").join("");
      if (texto) bloques.push({ e, titulo, texto, llano });
    });
  };

  const vacias = new Set("a al ante con cual como de del el en es la las lo los mi o para por que se sin su sus un una y".split(" "));
  const parecidas = [
    ["word", "docx"],
    ["excel", "xlsx"],
    ["guardar", "exportar", "descargar"],
    ["imagen", "png", "figura", "grafico"],
    ["web", "html"],
  ];
  // "Instalar", "instalado" e "instalación" comparten la raíz "instal"
  const raiz = (p) => {
    const r = p.replace(/(aciones|iciones|acion|icion|amiento|imiento|ando|iendo|ados|adas|idos|idas|ado|ada|ido|ida|ar|er|ir|es|s)$/, "");
    return r.length < 3 ? p : r;
  };
  const patrones = (termino) =>
    termino
      .split(/[^\p{L}\p{N}_.]+/u)
      .filter((p) => p && !vacias.has(p))
      .map((p) => {
        const formas = parecidas.find((g) => g.some((f) => raiz(f) === raiz(p))) ?? [p];
        return new RegExp(`(?<![\\p{L}\\p{N}])(?:${formas.map((f) => raiz(f).replaceAll(".", "\\.")).join("|")})[\\p{L}\\p{N}]*`, "u");
      });
  const porTexto = (termino) => {
    const secciones = new Map();
    bloques.forEach((b) => {
      const en = b.llano.indexOf(termino);
      if (en >= 0 && !secciones.has(b.titulo)) secciones.set(b.titulo, { ...b, en, fin: en + termino.length });
    });
    return [...secciones.values()];
  };
  const porPalabras = (termino) => {
    const buscadas = patrones(termino);
    if (!buscadas.length) return [];
    const secciones = new Map();
    bloques.forEach((b) => {
      const halladas = buscadas.map((r) => b.llano.match(r));
      const cuantas = halladas.filter(Boolean).length;
      if (!cuantas) return;
      const previa = secciones.get(b.titulo) ?? { vistas: new Set(), cuantas: 0 };
      halladas.forEach((h, i) => h && previa.vistas.add(i));
      // El fragmento que se muestra es el que reúne más palabras
      if (cuantas > previa.cuantas) {
        const h = halladas.find(Boolean);
        Object.assign(previa, b, { cuantas, en: h.index, fin: h.index + h[0].length });
      }
      secciones.set(b.titulo, previa);
    });
    return [...secciones.values()].filter((x) => x.vistas.size === buscadas.length).sort((a, b) => b.cuantas - a.cuantas);
  };

  const caja = document.createElement("div");
  caja.className = "buscador";
  caja.innerHTML = '<label for="buscar">Buscar en el manual</label><input id="buscar" type="search" autocomplete="off" spellcheck="false" /><p role="status"></p><ol></ol>';
  lista.before(caja);
  const [campo, estado, salida] = ["input", "p", "ol"].map((x) => caja.querySelector(x));

  const buscar = () => {
    const termino = simple(campo.value.trim());
    const activo = termino.length > 1;
    lista.hidden = activo;
    salida.replaceChildren();
    estado.textContent = "";
    if (!activo) return;
    preparar();
    let halladas = porTexto(termino);
    if (!halladas.length) halladas = porPalabras(termino);
    // Primero las secciones que llevan el término en el título
    const orden = halladas.sort((a, b) => (b.e === b.titulo) - (a.e === a.titulo));
    estado.textContent = orden.length ? `${orden.length} ${orden.length === 1 ? "sección" : "secciones"}` : "Sin resultados";
    orden.forEach(({ e, titulo: t, texto, en, fin }) => {
      const li = document.createElement("li");
      const a = document.createElement("a");
      a.href = "#" + encodeURIComponent(t.parentElement.id);
      const nombre = document.createElement("b");
      nombre.textContent = t.textContent.trim();
      a.append(nombre);
      if (e !== t) {
        // El fragmento empieza y termina en palabras completas
        const inicio = en < 32 ? 0 : Math.min(en, texto.indexOf(" ", en - 32) + 1);
        const corte = fin + 48 >= texto.length ? texto.length : Math.max(fin, texto.lastIndexOf(" ", fin + 48));
        const marca = document.createElement("mark");
        marca.textContent = texto.slice(en, fin);
        const frase = document.createElement("span");
        frase.append(inicio ? "… " : "", texto.slice(inicio, en), marca, texto.slice(fin, corte), corte < texto.length ? " …" : "");
        a.append(frase);
      }
      a.addEventListener("click", (ev) => {
        ev.preventDefault();
        history.pushState(null, "", a.href);
        if (!matchMedia("(min-width: 75em)").matches) indice.open = false;
        // Una lista o un resultado reducido se muestra completo si el término está en la parte oculta
        e.closest(".corta")?.querySelector(".mas")?.click();
        const reducida = e.closest(".casos-5");
        if (reducida) (reducida.closest(".tabla") ?? reducida).nextElementSibling.click();
        const destino = e.closest("tr, pre") ?? e;
        destino.scrollIntoView({ block: e === t ? "start" : "center" });
        destino.classList.remove("hallado");
        requestAnimationFrame(() => destino.classList.add("hallado"));
      });
      li.append(a);
      salida.append(li);
    });
  };
  campo.addEventListener("input", buscar);
  campo.addEventListener("keydown", (ev) => {
    if (ev.key === "Enter") salida.querySelector("a")?.click();
    if (ev.key === "Escape") {
      campo.value = "";
      buscar();
    }
  });
})();

// En el teléfono, el código largo se corta después de un paréntesis y no a mitad de un nombre
for (const codigo of document.querySelectorAll(".doc pre.sourceCode code")) {
  const textos = document.createTreeWalker(codigo, NodeFilter.SHOW_TEXT);
  const conParentesis = [];
  while (textos.nextNode()) if (textos.currentNode.data.includes("(")) conParentesis.push(textos.currentNode);
  for (const t of conParentesis) t.replaceWith(...t.data.split(/(?<=\()/).flatMap((x) => (x.endsWith("(") ? [x, document.createElement("wbr")] : [x])));
}
copiar(".doc pre.sourceCode");

// Lo anterior cambia la altura de la página: volver al destino del enlace
if (location.hash) document.getElementById(decodeURIComponent(location.hash.slice(1)))?.scrollIntoView();
