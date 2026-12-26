// Recorrido por los módulos de Prosecnur: un video por módulo, que empieza solo y pasa al siguiente al terminar
const mesa = document.querySelector("[data-psn]");
if (mesa) {
  const modulos = [...mesa.querySelectorAll(".psn-m")],
    botones = [...mesa.querySelectorAll("[role=tab]")],
    paneles = [...mesa.querySelectorAll("[role=tabpanel]")],
    videos = paneles.map((p) => p.querySelector("video")),
    lista = mesa.querySelector(".psn-mods"),
    texto = mesa.querySelector(".psn-texto"),
    movil = matchMedia("(max-width: 47.5em)");
  let actual = 0,
    visible = false;

  const cargar = (v) => {
    const archivo = `video/pro-${v.dataset.nombre}${movil.matches ? "-movil" : ""}`;
    if (v.dataset.archivo === archivo) return;
    v.dataset.archivo = archivo;
    v.poster = `${archivo}.webp`;
    v.preload = "auto";
    v.src = `${archivo}.mp4`;
  };
  const reproducir = () => visible && videos[actual].play().catch(() => {});
  const elegir = (i) => {
    if (i !== actual) videos[actual].pause();
    actual = i;
    modulos.forEach((m, k) => m.classList.toggle("activo", k === i));
    botones.forEach((b, k) => {
      b.setAttribute("aria-selected", k === i);
      b.tabIndex = k === i ? 0 : -1;
    });
    paneles.forEach((p, k) => {
      p.classList.toggle("activo", k === i);
      p.inert = k !== i;
    });
    texto.textContent = modulos[i].querySelector(".psn-d p").textContent;
    lista.scrollTo({ left: modulos[i].offsetLeft - lista.offsetLeft - 20, behavior: "smooth" });
    cargar(videos[i]);
    videos[i].currentTime = 0;
    reproducir();
  };

  videos.forEach((v, i) => {
    v.addEventListener("ended", () => elegir((i + 1) % videos.length));
    // El siguiente se descarga cuando el actual ya está en marcha
    v.addEventListener("playing", () => cargar(videos[(i + 1) % videos.length]));
  });
  botones.forEach((b, i) => {
    b.addEventListener("click", () => elegir(i));
    b.addEventListener("keydown", (e) => {
      const paso = { ArrowDown: 1, ArrowRight: 1, ArrowUp: -1, ArrowLeft: -1 }[e.key];
      if (!paso) return;
      e.preventDefault();
      const n = (i + paso + botones.length) % botones.length;
      elegir(n);
      botones[n].focus({ preventScroll: true });
    });
  });

  const avanzar = () => {
    if (!visible) return;
    const v = videos[actual];
    modulos[actual].style.setProperty("--avance", v.duration ? v.currentTime / v.duration : 0);
    requestAnimationFrame(avanzar);
  };
  new IntersectionObserver(
    ([e]) => {
      visible = e.isIntersecting;
      if (visible) {
        cargar(videos[actual]);
        reproducir();
        avanzar();
      } else videos[actual].pause();
    },
    { threshold: 0.2 },
  ).observe(mesa.querySelector(".psn-cine"));

  // Si el navegador bloquea el arranque, se reintenta con el primer gesto
  addEventListener("pointerdown", reproducir, { once: true });
  movil.addEventListener("change", () => {
    videos.forEach((v, i) => i !== actual && v.dataset.archivo && cargar(v));
    elegir(actual);
  });
  texto.textContent = modulos[0].querySelector(".psn-d p").textContent;
}
