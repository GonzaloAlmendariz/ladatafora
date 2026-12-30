// Menú: muestra junto al nombre la sección que se lee y abre el índice de la página.
// Sin JavaScript quedan el encabezado y la fila de secciones del HTML.
const cab = document.querySelector("body > .cab");
const raiz = document.documentElement;
const fila = document.querySelector(".barra-p, .indice-libro, .pf-ir");

function secciones() {
  if (fila)
    return [...fila.querySelectorAll("a")].map((a) => ({
      nombre: a.textContent.trim(),
      logo: a.querySelector("img"),
      destino: document.querySelector(a.hash),
    }));
  const marcadas = [...document.querySelectorAll("main [data-seccion]")];
  if (marcadas.length) return marcadas.map((s) => ({ nombre: s.dataset.seccion, destino: s }));
  return [...document.querySelectorAll("main > section")].flatMap((s, i) => {
    const t = s.querySelector("h2");
    if (!t || (i === 0 && s.querySelector("h1"))) return [];
    s.id ||= `seccion-${i}`;
    return { nombre: t.textContent.trim().replace(/\s+/g, " "), destino: s };
  });
}

// En Prosecnur queda fija su barra de módulos, y el índice de secciones va al inicio de cada módulo
const lista = cab && !document.querySelector(".pg-barra") && HTMLElement.prototype.hasOwnProperty("popover") ? secciones().filter((s) => s.destino) : [];
if (lista.length > 1) {
  raiz.classList.add("con-menu");
  const boton = Object.assign(document.createElement("button"), { type: "button", className: "menu-s", hidden: true });
  boton.innerHTML =
    '<span></span><svg viewBox="0 0 12 8" fill="none" stroke="currentColor" stroke-width="2" aria-hidden="true"><path d="m1 1.5 5 5 5-5"/></svg>';
  const panel = Object.assign(document.createElement("nav"), { className: "indice-p", id: "indice-pagina", popover: "auto" });
  panel.setAttribute("aria-label", "Secciones de esta página");
  const paginas = document.createElement("div");
  paginas.className = "paginas";
  paginas.append(...[...cab.querySelectorAll("nav a, .idioma")].map((a) => a.cloneNode(true)));
  const ol = document.createElement("ol");
  const enlaces = lista.map(({ nombre, logo, destino }) => {
    const a = Object.assign(document.createElement("a"), { href: `#${destino.id}` });
    if (logo) a.append(logo.cloneNode());
    a.append(nombre);
    ol.appendChild(document.createElement("li")).append(a);
    return a;
  });
  panel.append(paginas, ol);
  boton.popoverTargetElement = panel;
  boton.setAttribute("aria-expanded", "false");
  cab.querySelector(".nom").after(boton);
  cab.after(panel);
  panel.addEventListener("toggle", (e) => boton.setAttribute("aria-expanded", e.newState === "open"));
  panel.addEventListener("click", (e) => e.target.closest("a") && panel.hidePopover());

  let actual = -2;
  const ubicar = () => {
    const linea = innerHeight * 0.4;
    // Hacia arriba se compara con la misma línea, así la sección no cambia dos veces
    const i = lista.findLastIndex(({ destino }) => destino.getBoundingClientRect().top <= linea);
    const visible = scrollY > 80;
    boton.hidden = !visible;
    raiz.classList.toggle("en-seccion", visible);
    if (i === actual) return;
    actual = i;
    // Antes de la primera sección se muestra el nombre de la página
    const nombre = lista[i]?.nombre ?? cab.querySelector("[aria-current]")?.textContent ?? "Secciones";
    boton.firstChild.textContent = nombre;
    boton.setAttribute("aria-label", `${nombre}, abrir las secciones de esta página`);
    enlaces.forEach((a, k) => (k === i ? a.setAttribute("aria-current", "true") : a.removeAttribute("aria-current")));
  };
  let pendiente = false;
  addEventListener(
    "scroll",
    () => {
      if (pendiente) return;
      pendiente = true;
      requestAnimationFrame(() => {
        pendiente = false;
        ubicar();
      });
    },
    { passive: true },
  );
  addEventListener("resize", ubicar);
  ubicar();
}
