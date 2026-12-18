enchufar Chamuyo

OJO. =====================================================================
OJO. Tetris en Qriollo, con interfaz gráfica mediante la FFI de C y SDL2.
OJO. =====================================================================

OJO. ---------------------------------------------------------------
OJO. Gringada: bindeos a SDL2 y a la libc.
OJO. ---------------------------------------------------------------

GRINGO C "#include <SDL2/SDL.h>\n#include <stdlib.h>\n#include <time.h>\n"

gringo C "SDL_Init(SDL_INIT_VIDEO)"
  sdl_inicializar de () en Numerito

gringo C "SDL_Quit()"
  sdl_finalizar de () en ()

gringo C "SDL_CreateWindow(${1}, 80, 60, ${2}, ${3}, SDL_WINDOW_SHOWN)"
  sdl_crear_ventana de Texto en Numerito en Numerito
                  en Pendorcho "SDL_Window *"

gringo C "SDL_CreateRenderer(${1}, -1, SDL_RENDERER_ACCELERATED)"
  sdl_crear_renderizador de Pendorcho "SDL_Window *"
                       en Pendorcho "SDL_Renderer *"

gringo C "SDL_SetRenderDrawColor(${1}, ${2}, ${3}, ${4}, 255)"
  sdl_color de Pendorcho "SDL_Renderer *"
          en Numerito en Numerito en Numerito en ()

gringo C "SDL_RenderClear(${1})"
  sdl_limpiar de Pendorcho "SDL_Renderer *" en ()

gringo C "SDL_RenderPresent(${1})"
  sdl_presentar de Pendorcho "SDL_Renderer *" en ()

gringo C "({ SDL_Rect _r; _r.x = ${2}; _r.y = ${3}; _r.w = ${4}; _r.h = ${5}; SDL_RenderFillRect(${1}, &_r); })"
  sdl_rectángulo_lleno de Pendorcho "SDL_Renderer *"
                      en Numerito en Numerito en Numerito en Numerito
                      en ()

gringo C "SDL_Delay(${1})"
  sdl_esperar de Numerito en ()

gringo C "({ SDL_Event _e; int _q = 0; while (SDL_PollEvent(&_e)) { if (_e.type == SDL_QUIT) { _q = 1; } } _q; })"
  sdl_bombear_eventos de () en Posta

gringo C "SDL_GetKeyboardState(NULL)[${1}]"
  sdl_tecla_apretada de Numerito en Posta

gringo C "SDL_SCANCODE_LEFT"    cod_izquierda de Numerito
gringo C "SDL_SCANCODE_RIGHT"   cod_derecha   de Numerito
gringo C "SDL_SCANCODE_DOWN"    cod_abajo     de Numerito
gringo C "SDL_SCANCODE_UP"      cod_rotar     de Numerito
gringo C "SDL_SCANCODE_SPACE"   cod_espacio   de Numerito
gringo C "SDL_SCANCODE_ESCAPE"  cod_escape    de Numerito

gringo C "SDL_SCANCODE_EQUALS"   cod_más      de Numerito
gringo C "SDL_SCANCODE_KP_PLUS"  cod_más_np   de Numerito
gringo C "SDL_SCANCODE_MINUS"    cod_menos    de Numerito
gringo C "SDL_SCANCODE_KP_MINUS" cod_menos_np de Numerito
gringo C "SDL_SCANCODE_N"        cod_nuevo    de Numerito

gringo C "time(NULL)"
  instante_actual de () en Numerito

OJO. Un vector mutable de numeritos, para representar el tablero.

GRINGO C "typedef long long *QVector;\n"

gringo C "malloc(sizeof(long long) * ${1})"
  vector_crear de Numerito en Pendorcho "QVector"

gringo C "${1}[${2}] = ${3}"
  vector_poner de Pendorcho "QVector" en Numerito en Numerito en ()

gringo C "${1}[${2}]"
  vector_obtener de Pendorcho "QVector" en Numerito en Numerito

OJO. ---------------------------------------------------------------
OJO. Constantes del juego.
OJO. ---------------------------------------------------------------

la columnas es 10#
la filas    es 20#
la celda    es 28#

el ancho_tablero es columnas * celda
el alto_tablero  es filas * celda

el ancho_panel es 170#
el ancho_total es ancho_tablero + ancho_panel
el alto_total  es alto_tablero

el cuadros_por_segundo es 60#
el retardo_cuadro      es 1000# / cuadros_por_segundo

OJO. ---------------------------------------------------------------
OJO. Las piezas: 7 tipos (I, O, T, S, Z, J, L), 4 rotaciones cada una.
OJO. Cada celda es un desplazamiento (columna, fila) dentro de una
OJO. cajita de 4x4.
OJO. ---------------------------------------------------------------

OJO. Formas y colores sacados de /home/pablo/w/programas/py/tetris
OJO. (piezas.txt/config.txt), ya rotadas y normalizadas (desplazamiento
OJO. mínimo 0 en cada rotación) para que entren en una cajita de 4x4.

el celdas_pieza de Numerito en Numerito en [(Numerito, Numerito)]
  dados 0# 0# da [(0#,0#), (0#,1#), (0#,2#), (0#,3#)]
  dados 0# 1# da [(0#,0#), (1#,0#), (2#,0#), (3#,0#)]
  dados 0# 2# da [(0#,3#), (0#,2#), (0#,1#), (0#,0#)]
  dados 0# 3# da [(3#,0#), (2#,0#), (1#,0#), (0#,0#)]

  dados 1# 0# da [(0#,0#), (0#,1#), (0#,2#), (1#,2#)]
  dados 1# 1# da [(0#,1#), (1#,1#), (2#,1#), (2#,0#)]
  dados 1# 2# da [(1#,2#), (1#,1#), (1#,0#), (0#,0#)]
  dados 1# 3# da [(2#,0#), (1#,0#), (0#,0#), (0#,1#)]

  dados 2# 0# da [(1#,0#), (1#,1#), (1#,2#), (0#,2#)]
  dados 2# 1# da [(0#,0#), (1#,0#), (2#,0#), (2#,1#)]
  dados 2# 2# da [(0#,2#), (0#,1#), (0#,0#), (1#,0#)]
  dados 2# 3# da [(2#,1#), (1#,1#), (0#,1#), (0#,0#)]

  dados 3# 0# da [(2#,0#), (1#,0#), (0#,1#), (1#,1#)]
  dados 3# 1# da [(0#,0#), (0#,1#), (1#,2#), (1#,1#)]
  dados 3# 2# da [(0#,1#), (1#,1#), (2#,0#), (1#,0#)]
  dados 3# 3# da [(1#,2#), (1#,1#), (0#,0#), (0#,1#)]

  dados 4# 0# da [(0#,0#), (1#,0#), (1#,1#), (2#,1#)]
  dados 4# 1# da [(0#,2#), (0#,1#), (1#,1#), (1#,0#)]
  dados 4# 2# da [(2#,1#), (1#,1#), (1#,0#), (0#,0#)]
  dados 4# 3# da [(1#,0#), (1#,1#), (0#,1#), (0#,2#)]

  dados 5# 0# da [(0#,0#), (1#,0#), (0#,1#), (1#,1#)]
  dados 5# 1# da [(0#,1#), (0#,0#), (1#,1#), (1#,0#)]
  dados 5# 2# da [(1#,1#), (0#,1#), (1#,0#), (0#,0#)]
  dados 5# 3# da [(1#,0#), (1#,1#), (0#,0#), (0#,1#)]

  dados 6# 0# da [(0#,1#), (1#,1#), (2#,1#), (1#,0#)]
  dados 6# 1# da [(1#,2#), (1#,1#), (1#,0#), (0#,1#)]
  dados 6# 2# da [(2#,0#), (1#,0#), (0#,0#), (1#,1#)]
  dados 6# 3# da [(0#,0#), (0#,1#), (0#,2#), (1#,1#)]

  dados _ _  da espichar 1#

el color_de_pieza de Numerito en (Numerito, Numerito, Numerito)
  dado 0# da (255#, 128#, 128#)
  dado 1# da (255#, 255#, 128#)
  dado 2# da (255#, 128#, 255#)
  dado 3# da (128#, 255#, 128#)
  dado 4# da (180#, 180#, 255#)
  dado 5# da (128#, 255#, 255#)
  dado 6# da (255#, 255#, 255#)
  dado _  da (255#, 255#, 255#)

el celdas_desplazadas de Numerito en Numerito en Numerito en Numerito
                       en [(Numerito, Numerito)]
  dados tipo rotación x y da
    fap (la que dado (dx, dy) da (x + dx, y + dy))
        (celdas_pieza tipo rotación)

OJO. ---------------------------------------------------------------
OJO. Estado del juego: todo en referencias mutables.
OJO. ---------------------------------------------------------------

el tablero  es vector_crear (columnas * filas)
la banderas es vector_crear filas

la pieza_tipo      es Ref 0#
la pieza_rotación  es Ref 0#
la pieza_x         es Ref 0#
la pieza_y         es Ref 0#
la pieza_siguiente es Ref 0#

la semilla_azar    es Ref (instante_actual ())

el puntaje         es Ref 0#
la líneas_totales  es Ref 0#

el contador_caída  es Ref 0#

OJO. "terminado" es el estado de "juego perdido, tablero congelado"; se
OJO. entra en él en "aparecer_pieza" y se sale con "nuevo_juego". "salir"
OJO. es aparte: es lo único que corta "bucle_principal" (con Escape, o
OJO. cerrando la ventana), tanto en medio de una partida como congelado.
el terminado       es Ref No
el salir           es Ref No

el prev_espacio   es Ref No
el prev_más       es Ref No
el prev_menos     es Ref No
el prev_nuevo     es Ref No

OJO. Ajuste manual de velocidad (teclas + y -): sólo afecta la velocidad
OJO. de caída de la pieza (cuadros_por_caída más abajo), nunca la
OJO. velocidad de repetición de las flechas.
el ajuste_velocidad es Ref 0#

OJO. Repetición automática (tipo "DAS/ARR"): mientras se mantiene
OJO. apretada una tecla, después de "retardo_repetición" cuadros sin
OJO. soltarla, el movimiento se repite solo cada "velocidad_repetición"
OJO. cuadros.
el retardo_repetición   es 8#
la velocidad_repetición es 2#

el contador_izquierda es Ref 0#
el contador_derecha   es Ref 0#
el contador_rotar     es Ref 0#
el contador_abajo     es Ref 0#

OJO. ---------------------------------------------------------------
OJO. Generador pseudoaleatorio (congruencial lineal).
OJO. ---------------------------------------------------------------

el azar_entero de Numerito en Numerito
  dado tope da
    semilla_azar := 1664525# * desref semilla_azar + 1013904223#;
    (desref semilla_azar) % tope

OJO. ---------------------------------------------------------------
OJO. El tablero.
OJO. ---------------------------------------------------------------

el índice_celda de Numerito en Numerito en Numerito
  dados col fila da fila * columnas + col

el tablero_obtener de Numerito en Numerito en Numerito
  dados col fila da vector_obtener tablero (índice_celda col fila)

el tablero_poner de Numerito en Numerito en Numerito en ()
  dados col fila valor da
    vector_poner tablero (índice_celda col fila) valor

el vaciar_tablero de () en ()
  dado () da
    para_cada (la que dado i da vector_poner tablero i 0#)
              (0#...(columnas * filas))

OJO. ---------------------------------------------------------------
OJO. Colisiones.
OJO. ---------------------------------------------------------------

el celdas_libres de [(Numerito, Numerito)] en Posta
  dado [] da Sí
  dado ((col, fila) : resto) da
    si col >= columnas da No
    si fila >= filas da No
    si fila < 0# da celdas_libres resto
    si tablero_obtener col fila != 0# da No
    si no da celdas_libres resto

el posición_libre de Numerito en Numerito en Numerito en Numerito en Posta
  dados tipo rotación x y da
    celdas_libres (celdas_desplazadas tipo rotación x y)

OJO. ---------------------------------------------------------------
OJO. Movimientos de la pieza en caída.
OJO. ---------------------------------------------------------------

el intentar_mover_izquierda de () en Posta
  dado () da
    si desref pieza_x == 0# da No
    si posición_libre (desref pieza_tipo) (desref pieza_rotación)
                       (desref pieza_x - 1#) (desref pieza_y) da
      pieza_x := desref pieza_x - 1#;
      Sí
    si no da No

el intentar_mover_derecha de () en Posta
  dado () da
    si posición_libre (desref pieza_tipo) (desref pieza_rotación)
                       (desref pieza_x + 1#) (desref pieza_y) da
      pieza_x := desref pieza_x + 1#;
      Sí
    si no da No

el intentar_mover_abajo de () en Posta
  dado () da
    si posición_libre (desref pieza_tipo) (desref pieza_rotación)
                       (desref pieza_x) (desref pieza_y + 1#) da
      pieza_y := desref pieza_y + 1#;
      Sí
    si no da No

el intentar_rotar de () en Posta
  dado () da
    si posición_libre (desref pieza_tipo) (nueva_rotación)
                       (desref pieza_x) (desref pieza_y) da
      pieza_rotación := nueva_rotación;
      Sí
    si no da No
  donde
    la nueva_rotación es (desref pieza_rotación + 1#) % 4#
  boludo

el caída_dura de () en ()
  dado () da
    (si intentar_mover_abajo () da
       puntaje := desref puntaje + 2#;
       caída_dura ()
     si no da
       contador_caída := 0#;
       bloquear_pieza_y_continuar ())

OJO. ---------------------------------------------------------------
OJO. Aparición de piezas nuevas.
OJO. ---------------------------------------------------------------

el x_inicial es (columnas / 2#) - 2#

el aparecer_pieza de () en ()
  dado () da
    pieza_tipo      := desref pieza_siguiente;
    pieza_siguiente := azar_entero 7#;
    pieza_rotación  := 0#;
    pieza_x         := x_inicial;
    pieza_y         := 0#;
    (si posición_libre (desref pieza_tipo) 0# x_inicial 0# da ()
     si no da
       escupirm (desref puntaje);
       terminado := Sí)

el nuevo_juego de () en ()
  dado () da
    vaciar_tablero ();
    puntaje         := 0#;
    líneas_totales  := 0#;
    contador_caída  := 0#;
    terminado       := No;
    pieza_siguiente := azar_entero 7#;
    aparecer_pieza ()

OJO. ---------------------------------------------------------------
OJO. Líneas completas.
OJO.
OJO. OJO IMPORTANTE: esta lógica está escrita a propósito usando sólo
OJO. "para_cada"/"fap"/"todos"/"dada_vuelta" (de la biblioteca estándar)
OJO. en vez de funciones recursivas propias con dos índices que se
OJO. resetean (tipo "fila, columna" con wraparound). Esa otra forma,
OJO. aunque parece más natural, dispara un error del compilador de
OJO. Qriollo (termina pifiando la recolección de basura) cuando se
OJO. ejecuta muchas veces a lo largo de una partida larga. Esta forma
OJO. fue probada a fondo (cientos de miles de iteraciones) y anda bien.
OJO. ---------------------------------------------------------------

el fila_completa de Numerito en Posta
  dado fila da
    todos (fap (la que dado col da tablero_obtener col fila != 0#)
               (0#...columnas))

el copiar_fila de Numerito en Numerito en ()
  dados origen destino da
    para_cada
      (la que dado col da
         tablero_poner col destino (tablero_obtener col origen))
      (0#...columnas)

el vaciar_fila de Numerito en ()
  dado fila da
    para_cada (la que dado col da tablero_poner col fila 0#) (0#...columnas)

el marcar_filas_completas de () en ()
  dado () da
    para_cada
      (la que dado fila da
         vector_poner banderas fila (si fila_completa fila da 1# si no da 0#))
      (0#...filas)

OJO. "destino" arranca en "filas" (no en "filas - 1#") y sólo baja de a
OJO. uno, como mucho "filas" veces (una por cada elemento de la lista),
OJO. así que nunca llega a cruzar 0#: como Numerito no tiene negativos,
OJO. restarle 1# a 0# daría un número enorme (le daría la vuelta) en vez
OJO. de quedar en -1#, y de ahí podría escribirse afuera del tablero.
el compactar_lista de [Numerito] en Numerito en Numerito en Numerito
  dados [] destino eliminadas da
    para_cada (la que dado fila da vaciar_fila fila) (0#...destino);
    eliminadas
  dados (fila : resto) destino eliminadas da
    si vector_obtener banderas fila != 0# da
      compactar_lista resto destino (eliminadas + 1#)
    si no da
      copiar_fila fila (destino - 1#);
      compactar_lista resto (destino - 1#) eliminadas

el revisar_líneas de () en Numerito
  dado () da
    marcar_filas_completas ();
    compactar_lista (dada_vuelta (0#...filas)) filas 0#

el puntos_por_líneas de Numerito en Numerito
  dado 0# da 0#
  dado 1# da 100#
  dado 2# da 300#
  dado 3# da 500#
  dado _  da 800#

el fijar_pieza_en_tablero de () en ()
  dado () da
    para_cada
      (la que dado (col, fila) da
         tablero_poner col fila (desref pieza_tipo + 1#))
      (celdas_desplazadas (desref pieza_tipo) (desref pieza_rotación)
                           (desref pieza_x) (desref pieza_y))

el bloquear_pieza_y_continuar de () en ()
  dado () da
    fijar_pieza_en_tablero ();
    (ponele que
      la líneas es revisar_líneas ()
    en
      puntaje        := desref puntaje + puntos_por_líneas líneas;
      líneas_totales := desref líneas_totales + líneas;
      aparecer_pieza ())

OJO. ---------------------------------------------------------------
OJO. Nivel y velocidad de caída.
OJO. ---------------------------------------------------------------

el nivel_actual de () en Numerito
  dado () da (desref líneas_totales) / 10#

OJO. "nivel_efectivo" suma el ajuste manual (teclas + y -) al nivel que
OJO. se gana jugando, y es lo único de lo que depende la velocidad de
OJO. caída: la velocidad de repetición de las flechas no lo usa.
el nivel_efectivo de () en Numerito
  dado () da nivel_actual () + desref ajuste_velocidad

el cuadros_por_caída de () en Numerito
  dado () da
    (si nivel_efectivo () >= 18# da 5#
     si no da 18# - nivel_efectivo ())

OJO. ---------------------------------------------------------------
OJO. Entrada del teclado.
OJO. ---------------------------------------------------------------

el flanco_subida de Posta en Posta en Posta
  dados actual previo da actual && negar previo

OJO. Dice si, en este cuadro, hay que efectuar el movimiento asociado
OJO. a una tecla que puede quedar apretada: Sí en el cuadro en el que
OJO. se apreta por primera vez, y después Sí de nuevo cada
OJO. "velocidad_repetición" cuadros, una vez pasado "retardo_repetición".
OJO. Al mismo tiempo, actualiza el contador (cuántos cuadros seguidos
OJO. lleva apretada la tecla).

el debe_repetir de Posta en Ref de Numerito en Posta
  dados presionada contador da
    si negar presionada da
      contador := 0#;
      No
    si no da
      (ponele que
        la n es desref contador
      en
        contador := n + 1#;
        (si n == 0# da Sí
         si n < retardo_repetición da No
         si no da (n - retardo_repetición) % velocidad_repetición == 0#))

OJO. Mientras el juego está en curso: mover/rotar/caída dura/ajustar
OJO. velocidad.
el procesar_entrada_en_juego de () en ()
  dado () da
    (si debe_repetir (sdl_tecla_apretada cod_izquierda) contador_izquierda da
       intentar_mover_izquierda ()
     si no da No);
    (si debe_repetir (sdl_tecla_apretada cod_derecha) contador_derecha da
       intentar_mover_derecha ()
     si no da No);
    (si debe_repetir (sdl_tecla_apretada cod_rotar) contador_rotar da
       intentar_rotar ()
     si no da No);
    (si debe_repetir (sdl_tecla_apretada cod_abajo) contador_abajo da
       intentar_mover_abajo ()
     si no da No);
    (si flanco_subida (sdl_tecla_apretada cod_espacio)
                      (desref prev_espacio) da
       caída_dura ();
       No
     si no da No);
    prev_espacio := sdl_tecla_apretada cod_espacio;
    (si flanco_subida (tecla_más_apretada ()) (desref prev_más) da
       ajuste_velocidad := desref ajuste_velocidad + 1#
     si no da ());
    prev_más := tecla_más_apretada ();
    (si flanco_subida (tecla_menos_apretada ()) (desref prev_menos) da
       (si desref ajuste_velocidad > 0# da
          ajuste_velocidad := desref ajuste_velocidad - 1#
        si no da ())
     si no da ());
    prev_menos := tecla_menos_apretada ()
  donde
    el tecla_más_apretada de () en Posta
      dado () da sdl_tecla_apretada cod_más || sdl_tecla_apretada cod_más_np
    el tecla_menos_apretada de () en Posta
      dado () da sdl_tecla_apretada cod_menos || sdl_tecla_apretada cod_menos_np
  boludo

OJO. Con el tablero congelado (ya perdiste): la única entrada que se
OJO. escucha es "n" para empezar de nuevo (Escape se maneja aparte, en
OJO. "procesar_entrada", igual en los dos estados).
el procesar_entrada_fin_de_juego de () en ()
  dado () da
    (si flanco_subida (sdl_tecla_apretada cod_nuevo) (desref prev_nuevo) da
       nuevo_juego ()
     si no da ());
    prev_nuevo := sdl_tecla_apretada cod_nuevo

el procesar_entrada de () en ()
  dado () da
    si sdl_bombear_eventos () da
      salir := Sí
    si no da
      (si sdl_tecla_apretada cod_escape da salir := Sí si no da ());
      (si desref terminado da procesar_entrada_fin_de_juego ()
       si no da procesar_entrada_en_juego ())

OJO. ---------------------------------------------------------------
OJO. Lógica de caída automática.
OJO. ---------------------------------------------------------------

el actualizar_lógica de () en ()
  dado () da
    contador_caída := desref contador_caída + 1#;
    (si desref contador_caída >= cuadros_por_caída () da
       contador_caída := 0#;
       (si intentar_mover_abajo () da ()
        si no da bloquear_pieza_y_continuar ())
     si no da ())

OJO. ---------------------------------------------------------------
OJO. Dibujado.
OJO. ---------------------------------------------------------------

el dibujar_celda de Pendorcho "SDL_Renderer *"
                en Numerito en Numerito en (Numerito, Numerito, Numerito)
                en ()
  dados renderizador px py (r, g, b) da
    sdl_color renderizador 15# 15# 20#;
    sdl_rectángulo_lleno renderizador px py celda celda;
    sdl_color renderizador r g b;
    sdl_rectángulo_lleno renderizador (px + 1#) (py + 1#)
                                       (celda - 2#) (celda - 2#)

el dibujar_celda_tablero de Pendorcho "SDL_Renderer *"
                        en Numerito en Numerito en ()
  dados renderizador col fila da
    dibujar_celda renderizador (col * celda) (fila * celda) color
  donde
    el valor es tablero_obtener col fila
    el color es
      si valor == 0# da (25#, 25#, 30#)
      si no da color_de_pieza (valor - 1#)
  boludo

OJO. Ver la nota en la sección "Líneas completas" más arriba: se usa
OJO. "para_cada" anidado en vez de dos funciones recursivas propias
OJO. (una con índice de fila, otra con índice de columna) para evitar
OJO. el mismo problema del compilador.

el dibujar_tablero de Pendorcho "SDL_Renderer *" en ()
  dado renderizador da
    para_cada
      (la que dado fila da
         para_cada (la que dado col da dibujar_celda_tablero renderizador col fila)
                   (0#...columnas))
      (0#...filas)

el dibujar_pieza_actual de Pendorcho "SDL_Renderer *" en ()
  dado renderizador da
    para_cada
      (la que dado (col, fila) da
         dibujar_celda renderizador (col * celda) (fila * celda) color)
      (celdas_desplazadas (desref pieza_tipo) (desref pieza_rotación)
                           (desref pieza_x) (desref pieza_y))
  donde
    el color es color_de_pieza (desref pieza_tipo)
  boludo

el dibujar_siguiente de Pendorcho "SDL_Renderer *" en ()
  dado renderizador da
    para_cada
      (la que dado (col, fila) da
         dibujar_celda renderizador
                        (origen_x + col * celda) (origen_y + fila * celda)
                        color)
      (celdas_pieza (desref pieza_siguiente) 0#)
  donde
    el origen_x es ancho_tablero + 30#
    el origen_y es 80#
    el color    es color_de_pieza (desref pieza_siguiente)
  boludo

el dibujar_panel_fondo de Pendorcho "SDL_Renderer *" en ()
  dado renderizador da
    sdl_color renderizador 10# 10# 15#;
    sdl_rectángulo_lleno renderizador ancho_tablero 0# ancho_panel alto_total

el dibujar de Pendorcho "SDL_Renderer *" en ()
  dado renderizador da
    dibujar_panel_fondo renderizador;
    dibujar_tablero renderizador;
    dibujar_pieza_actual renderizador;
    dibujar_siguiente renderizador;
    sdl_presentar renderizador

OJO. ---------------------------------------------------------------
OJO. El bucle principal.
OJO. ---------------------------------------------------------------

el bucle_principal de Pendorcho "SDL_Renderer *" en ()
  dado renderizador da
    si desref salir da ()
    si no da
      procesar_entrada ();
      (si desref terminado da () si no da actualizar_lógica ());
      dibujar renderizador;
      sdl_esperar retardo_cuadro;
      bucle_principal renderizador

el programa es
  nuevo_juego ();
  escupir "Tetris en Qriollo\n";
  escupir "Flechas: mover / rotar.  Espacio: caída dura.\n";
  escupir "+/-: velocidad.  N: juego nuevo.  Escape: salir.\n";
  (ponele que
    la _i           es sdl_inicializar ()
    la ventana      es sdl_crear_ventana "Tetris en Qriollo" ancho_total
                                          alto_total
    el renderizador es sdl_crear_renderizador ventana
  en
    bucle_principal renderizador;
    sdl_finalizar ())
