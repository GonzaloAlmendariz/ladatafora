// Páginas de Prosecnur: enlaces de la guía anterior, índice de módulos y ampliación de imágenes
import { ampliar } from "./ampliar-en.js";

// Los enlaces a un apartado de la guía anterior llevan a la página de su módulo
const lugares = document.querySelector("#pg-lugares");
if (lugares) {
  const destino = JSON.parse(lugares.textContent)[decodeURIComponent(location.hash.slice(1))];
  if (destino) location.replace(destino);
}

ampliar(".pg-sec figure img", "[data-pelicula]");

// El módulo actual queda a la vista en la barra, también en el teléfono
const barra = document.querySelector(".pg-barra"),
  actual = barra.querySelector("[aria-current]");
barra.scrollLeft = actual.matches(".pg-inicio") ? 0 : actual.offsetLeft - (barra.clientWidth + barra.firstElementChild.offsetWidth - actual.offsetWidth) / 2;
