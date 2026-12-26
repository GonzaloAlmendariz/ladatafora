// Índice de los manuales, a partir de los títulos de los dos primeros niveles
(() => {
  const doc = document.querySelector(".doc");
  const titulos = [...doc.querySelectorAll(":scope > section > h2, :scope > section > section > h3")];
  const indice = document.createElement("details");
  indice.className = "doc-toc";
  indice.innerHTML = "<summary>Contenido</summary><ul></ul>";
  const lista = indice.querySelector("ul");
  const enlaces = new Map();
  titulos.forEach((t) => {
    const li = document.createElement("li");
    const a = document.createElement("a");
    if (t.tagName === "H3") li.className = "sub";
    a.href = "#" + encodeURIComponent(t.parentElement.id);
    a.textContent = t.textContent.trim();
    li.append(a);
    lista.append(li);
    enlaces.set(t, a);
  });

  const ancha = matchMedia("(min-width: 1200px)");
  indice.open = ancha.matches;
  ancha.addEventListener("change", () => (indice.open = ancha.matches));
  lista.addEventListener("click", () => {
    if (!ancha.matches) indice.open = false;
  });

  const caja = document.createElement("div");
  caja.className = "doc-layout";
  doc.before(caja);
  caja.append(indice, doc);
  // El índice cambia la altura de la página: volver al destino del enlace
  if (location.hash) document.getElementById(decodeURIComponent(location.hash.slice(1)))?.scrollIntoView();

  const observador = new IntersectionObserver(
    (entradas) =>
      entradas.forEach((e) => {
        if (!e.isIntersecting) return;
        enlaces.forEach((a) => a.classList.toggle("activo", a === enlaces.get(e.target)));
      }),
    { rootMargin: "-60px 0px -70% 0px" },
  );
  titulos.forEach((t) => observador.observe(t));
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
  // La galería cambia la altura de la página: volver al destino del enlace
  if (location.hash) document.getElementById(decodeURIComponent(location.hash.slice(1)))?.scrollIntoView();
})();
