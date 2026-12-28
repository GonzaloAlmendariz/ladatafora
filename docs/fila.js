// Índice de una fila que se desliza hacia el costado en el teléfono: nombra todos sus elementos y lleva a cada uno
export function indice(fila, elementos, nombres, ir) {
  const lista = document.createElement("ul");
  lista.className = "fila-indice";
  const lugar = (i) => Math.min(elementos[i].offsetLeft - elementos[0].offsetLeft, fila.scrollWidth - fila.clientWidth);
  const llevar = ir ?? ((i) => fila.scrollTo({ left: lugar(i), behavior: "smooth" }));
  const botones = nombres.map((nombre, i) => {
    const li = document.createElement("li"),
      b = document.createElement("button");
    b.type = "button";
    b.textContent = nombre;
    b.addEventListener("click", () => {
      llevar(i);
      // Si la pantalla elegida quedó arriba, la página sube hasta mostrarla
      const falta = fila.getBoundingClientRect().top - 120;
      if (falta < 0) scrollBy({ top: falta, behavior: "smooth" });
    });
    li.append(b);
    lista.append(li);
    return b;
  });
  const marcar = () => {
    const lejos = (k) => Math.abs(lugar(k) - fila.scrollLeft);
    const i = elementos.reduce((a, _, k) => (lejos(k) < lejos(a) ? k : a), 0);
    botones.forEach((b, k) => (k === i ? b.setAttribute("aria-current", "true") : b.removeAttribute("aria-current")));
  };
  marcar();
  fila.addEventListener("scroll", marcar, { passive: true });
  fila.after(lista);
}
