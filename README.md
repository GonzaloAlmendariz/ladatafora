# La Datáfora

Este repositorio contiene la [web de Gonzalo Almendariz](https://gonzaloalmendariz.github.io/ladatafora/). La web reúne sus proyectos y su perfil profesional:

- **Prosecnur**, una aplicación para trabajar con encuestas, con una guía de sus módulos.
- **ArtTracker**, una aplicación para gestionar proyectos de investigación.
- **FlowTracker**, una aplicación de finanzas personales.
- **R para el análisis de datos**, un libro gratuito con gráficos interactivos. Su texto está en el repositorio [rparaelanalisisdedatos](https://github.com/GonzaloAlmendariz/rparaelanalisisdedatos).
- **IncoreR**, un paquete de R y una página para consultar el Índice de Competitividad Regional del Instituto Peruano de Economía. Su código está en el repositorio [incorer](https://github.com/GonzaloAlmendariz/incorer).

El código de las tres aplicaciones no forma parte de este repositorio.

## Vista previa en la computadora

La web está hecha con HTML, CSS y JavaScript, y no necesita instalación ni compilación. Con Python instalado:

```bash
git clone https://github.com/GonzaloAlmendariz/ladatafora.git
cd ladatafora/docs
python3 -m http.server 8765
```

La web se abre en http://localhost:8765/

## Archivos

GitHub Pages publica la carpeta `docs/` de la rama `main`.

| Archivos | Contenido |
| --- | --- |
| `index.html`, `cv.html`, `libro.html`, `proyectos.html` | Inicio, Perfil, Libro y Proyectos |
| `guia-prosecnur.html` y `prosecnur-*.html` | Guía de Prosecnur y una página por módulo |
| `incorer.html`, `manual-incorer.html` | Presentación y manual de IncoreR |
| `incorer-web.html` | IncoreR Web, generada con `incorer::explorar_incore()` |
| `web.css`, `comun.css`, `menu.css` | Estilos compartidos. Los colores están al inicio de `web.css` |
| `web.js`, `menu.js` | Comportamiento compartido y menú |
| `img`, `video`, `letras` | Imágenes, videos y tipografías con sus licencias |

Las demás hojas de estilo y los demás scripts corresponden a una sola página o a un grupo de páginas. El menú y el pie se repiten en cada archivo HTML, por lo que un cambio en ellos se hace en todos.

## Datos y créditos

Las capturas y los videos de Prosecnur, ArtTracker y FlowTracker usan datos ficticios. El repositorio es público y no debe incluir bases con datos personales.

IncoreR Web contiene datos del INCORE, elaborado por el Instituto Peruano de Economía, que no admite usos comerciales sin autorización.

Las ilustraciones de Flor son de Rafaela Prado.
