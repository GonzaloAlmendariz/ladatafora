// Cambio de idioma: abre la misma página en el otro idioma, en el mismo lugar de lectura, y recuerda la elección.
// Las dos versiones tienen la misma estructura, así que el lugar se guarda como un número de orden.
const LINEA = 70;
const guardado = "lugar-idioma";
const partes = () => [...document.querySelectorAll("main > *")];
const textos = () => [...document.querySelectorAll("main :is(h1, h2, h3, p, li, figure, dt, dd)")];

function lugar() {
  if (scrollY < 40) return { alto: 0 };
  const i = partes().findLastIndex((e) => e.offsetHeight && e.getBoundingClientRect().top <= LINEA);
  const parte = partes()[i]?.getBoundingClientRect();
  // En una sección larga hay elementos fijos en la pantalla: se guarda el avance y no un elemento
  if (parte && parte.height > innerHeight * 3) return { parte: i, avance: (LINEA - parte.top) / parte.height };
  const k = textos().findIndex((e) => e.offsetParent && e.getBoundingClientRect().top >= LINEA);
  return { texto: k, y: textos()[k]?.getBoundingClientRect().top };
}

document.addEventListener("click", (e) => {
  const boton = e.target.closest(".idioma");
  if (!boton) return;
  try {
    localStorage.setItem("idioma", boton.lang);
    sessionStorage.setItem(guardado, JSON.stringify(lugar()));
  } catch {}
});

try {
  const l = JSON.parse(sessionStorage.getItem(guardado));
  if (l) {
    sessionStorage.removeItem(guardado);
    document.documentElement.classList.add("cambio-idioma");
    const ir = () => {
      const e = partes()[l.parte] ?? textos()[l.texto];
      if (!e) return;
      const { top, height } = e.getBoundingClientRect();
      scrollTo({ top: scrollY + ("avance" in l ? top + height * l.avance - LINEA : top - l.y), behavior: "instant" });
    };
    ir();
    // El alto cambia mientras se arma la página: se ajusta otra vez, salvo que la persona ya se desplace
    let movida = false;
    for (const g of ["wheel", "touchstart", "keydown", "pointerdown"]) addEventListener(g, () => (movida = true), { once: true, passive: true });
    const ajustar = () => movida || ir();
    addEventListener("DOMContentLoaded", ajustar, { once: true });
    addEventListener("load", () => (ajustar(), setTimeout(ajustar, 120)), { once: true });
  }
} catch {}
