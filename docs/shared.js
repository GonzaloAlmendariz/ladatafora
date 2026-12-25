// La Datáfora: encabezado, pie de página e índice de los manuales
(function () {
  const PAGINAS = [
    { href: "index.html", nombre: "Inicio", id: "inicio" },
    { href: "libro.html", nombre: "Libro", id: "libro" },
    { href: "cv.html", nombre: "Perfil", id: "perfil" },
    { href: "index.html#herramientas", nombre: "Herramientas", id: "herramientas" },
  ];
  const CORREO = "gonzaloalmendariz@gmail.com";

  const encabezado = (actual) => `
    <header class="cab">
      <a class="marca" href="index.html"><img src="img/logo.webp" width="600" height="198" alt="La Datáfora, inicio"></a>
      <nav aria-label="Principal">${PAGINAS.map(
        (p) => `<a href="${p.href}"${p.id === actual ? ' aria-current="page"' : ""}>${p.nombre}</a>`,
      ).join("")}</nav>
    </header>`;

  const pie = () => `
    <footer class="pie">
      <div class="banda">
        <div>
          <h2>Contacto</h2>
          <p>Colaboraciones en procesamiento de datos, visualización, consultoría y docencia.</p>
          <a class="correo" href="mailto:${CORREO}">${CORREO}</a>
        </div>
        <nav aria-label="Otros perfiles">
          <a href="https://www.linkedin.com/in/gonzalo-almendariz-villanueva-051587324/">LinkedIn</a>
          <a href="https://github.com/GonzaloAlmendariz">GitHub</a>
          <a href="https://rpubs.com/Gonzalo_Almendariz">RPubs</a>
        </nav>
      </div>
      <small><span>Gonzalo Almendariz Villanueva, Lima, Perú</span><span>Ilustraciones de Rafaela Prado</span></small>
    </footer>`;

  // Índice de los manuales, a partir de los títulos de nivel 1 y 2
  function indiceManual() {
    const doc = document.querySelector("article.doc");
    if (!doc) return;
    const titulos = [...doc.querySelectorAll("section.level1 > h1, section.level2 > h2")];
    if (titulos.length < 3) return;
    const indice = document.createElement("details");
    indice.className = "doc-toc";
    const rotulo = document.createElement("summary");
    rotulo.textContent = "Contenido";
    const lista = document.createElement("ul");
    const enlaces = new Map();
    titulos.forEach((t) => {
      const li = document.createElement("li");
      li.className = t.tagName === "H2" ? "lvl-2" : "lvl-1";
      const a = document.createElement("a");
      a.href = "#" + encodeURIComponent(t.parentElement.id);
      a.textContent = t.textContent.trim();
      li.appendChild(a);
      lista.appendChild(li);
      enlaces.set(t, a);
    });
    indice.append(rotulo, lista);
    const ancha = window.matchMedia("(min-width: 1200px)");
    indice.open = ancha.matches;
    ancha.addEventListener("change", (e) => {
      indice.open = e.matches;
    });
    lista.addEventListener("click", () => {
      if (!ancha.matches) indice.open = false;
    });

    const caja = document.createElement("div");
    caja.className = "doc-layout";
    doc.before(caja);
    caja.append(indice, doc);

    const observador = new IntersectionObserver(
      (entradas) => {
        entradas.forEach((e) => {
          if (!e.isIntersecting) return;
          enlaces.forEach((a) => a.classList.remove("active"));
          enlaces.get(e.target).classList.add("active");
        });
      },
      { rootMargin: "-80px 0px -70% 0px" },
    );
    titulos.forEach((t) => observador.observe(t));
  }

  window.LD = {
    montar(actual) {
      document.getElementById("encabezado").innerHTML = encabezado(actual);
      document.getElementById("pie").innerHTML = pie();
      indiceManual();
      // El índice y el encabezado cambian la altura: volver al destino del enlace
      if (location.hash) document.getElementById(decodeURIComponent(location.hash.slice(1)))?.scrollIntoView();
    },
  };
})();
