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
