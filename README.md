# La Datáfora

Este repositorio contiene la [web de Gonzalo Almendariz](https://gonzaloalmendariz.github.io/ladatafora/). La web reúne sus proyectos y su perfil profesional:

- **Prosecnur**, una aplicación para trabajar con encuestas, con una guía de sus módulos.
- **ArtTracker**, una aplicación para gestionar proyectos de investigación.
- **InkQuery**, una aplicación en desarrollo para investigar y redactar textos académicos.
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

GitHub Pages publica la carpeta `docs/` de la rama `main`. Las páginas están en la raíz de `docs/` porque su nombre es su dirección en la web. Los demás archivos se agrupan por tipo.

| Páginas | Contenido |
| --- | --- |
| `index.html`, `cv.html`, `libro.html`, `proyectos.html` | Inicio, Perfil, Libro y Proyectos |
| `guia-prosecnur.html` y `prosecnur-*.html` | Guía de Prosecnur y una página por módulo |
| `arttracker.html` | Presentación de ArtTracker |
| `flowtracker.html` | Dirección anterior, lleva a Proyectos |
| `incorer.html`, `manual-incorer.html` | Presentación y manual de IncoreR |
| `incorer-web.html` | IncoreR Web, generada con `incorer::explorar_incore()` |
| `*-en.html` | Versión en inglés de cada página |

| Carpeta | Contenido |
| --- | --- |
| `css` | Hojas de estilo. `web.css`, `comun.css` y `menu.css` son compartidas, y los colores están al inicio de `web.css` |
| `js` | Programas de las páginas. `web.js` y `menu.js` son compartidos, y los terminados en `-en.js` corresponden al inglés |
| `img/fotos` | Fotografías |
| `img/libro` | Portada, páginas, capítulos y gráficos del libro |
| `img/apps`, `img/guia`, `img/manual-incorer`, `img/diagramas` | Capturas de las aplicaciones, de la guía de Prosecnur y del manual de IncoreR |
| `img/logo`, `img/fondos` | Logos, iconos y fondos |
| `img/compartir` | Imágenes que aparecen al compartir un enlace |
| `video` | Videos, con una carpeta por proyecto. Los terminados en `-movil` son para el teléfono |
| `letras` | Tipografías con sus licencias |
| `ejemplos` | Tablero y recorrido de ejemplo de la guía de Prosecnur |

El menú y el pie se repiten en cada archivo HTML, por lo que un cambio en ellos se hace en todos.

Las fotos originales, los guiones de los videos y los demás insumos se guardan en la carpeta `insumos/` de la computadora, que no se sube al repositorio.

## Datos y créditos

Las capturas y los videos de Prosecnur, ArtTracker e InkQuery usan datos ficticios. El repositorio es público y no debe incluir bases con datos personales.

IncoreR Web contiene datos del INCORE, elaborado por el Instituto Peruano de Economía, que no admite usos comerciales sin autorización.

Las ilustraciones de Flor son de Rafaela Prado.
