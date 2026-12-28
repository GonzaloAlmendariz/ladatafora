// Ampliación de imágenes en un cuadro que ocupa la ventana
export function ampliar(imagenes, excepto) {
  const vista = document.createElement("dialog");
  vista.className = "ampliada";
  vista.innerHTML = '<div tabindex="0"><img alt="" /></div><p></p><button type="button">Cerrar</button>';
  document.body.append(vista);
  const imagen = vista.querySelector("img");
  vista.addEventListener("click", () => vista.close());
  document.querySelectorAll(imagenes).forEach((img) => {
    if (excepto && img.closest(excepto)) return;
    const abrir = () => {
      // Donde el botón no se muestra, la imagen ya se lee completa
      if (!boton.offsetWidth) return;
      // Una captura recortada se amplía completa
      imagen.src = img.dataset.ampliada || img.currentSrc || img.src;
      imagen.alt = img.alt;
      vista.setAttribute("aria-label", img.alt);
      vista.querySelector("p").textContent = img.closest("figure, li")?.querySelector("figcaption, h3")?.textContent.trim() ?? img.alt;
      vista.showModal();
      vista.querySelector("button").focus();
      imagen.parentElement.scrollTo(0, 0);
    };
    const boton = document.createElement("button");
    boton.type = "button";
    boton.className = "ampliar";
    boton.textContent = "Ampliar";
    boton.setAttribute("aria-label", `Ampliar: ${img.alt || "imagen"}`);
    boton.addEventListener("click", abrir);
    img.addEventListener("click", abrir);
    const marco = document.createElement("span");
    marco.className = "ampliable";
    const pieza = img.closest(".captura") ?? img.closest("picture") ?? img;
    pieza.before(marco);
    marco.append(pieza, boton);
  });
}
