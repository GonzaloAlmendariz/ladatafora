// Botón que copia el código de cada bloque
export function copiar(bloques) {
  document.querySelectorAll(bloques).forEach((pre) => {
    const caja = pre.parentElement;
    const boton = document.createElement("button");
    boton.type = "button";
    boton.className = "copiar-codigo";
    boton.textContent = "Copy";
    boton.addEventListener("click", async () => {
      try {
        await navigator.clipboard.writeText(pre.innerText.trimEnd());
        boton.textContent = "Copied";
      } catch {
        boton.textContent = "Could not copy";
      }
      setTimeout(() => (boton.textContent = "Copy"), 2000);
    });
    caja.classList.add("con-copia");
    caja.append(boton);
  });
}
