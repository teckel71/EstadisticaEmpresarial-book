--[[
filtro.lua - Adapta el libro web a LaTeX/PDF sin tocar los .Rmd.
Solo actua cuando la salida es LaTeX (bookdown::pdf_book).

  1. Retira los iconos SVG de los titulos (decorativos; XeLaTeX no
     admite SVG y romperian el indice y los marcadores del PDF).
  2. Imprime la salida de consola de R en un entorno que parte las
     lineas largas en lugar de salirse del margen.
  3. Da a todas las tablas el mismo estilo (el de las tablas "de libro":
     filetes horizontales, sin rayas verticales y filas alternas en gris
     claro), las centra y las ajusta al ancho de la pagina (encabezados y
     celdas largas en varias lineas; si aun asi no caben, se reducen o,
     las muy anchas, se giran 90 grados).
  4. Centra las imagenes que no ocupan todo el ancho.
  5. Mantiene cada figura o tabla en la misma pagina que su rotulo
     ("Tabla X.Y." / "Figura X.Y.", que genera numerar_tablas_figuras.R).
     Si el conjunto no cabe en una pagina, se reduce lo justo.
  6. Convierte los recuadros de la web (callout-tip, callout-note,
     rmdnote, rmdimportant, rmdwarning) en recuadros sombreados.
  7. Omite la portada web (index.Rmd): el PDF tiene la suya propia
     (pdf/portada.tex).
]]

if not FORMAT:match('latex') then return {} end

local function latex(s) return pandoc.RawBlock('latex', s) end

-- Escapa los caracteres especiales de LaTeX
local especiales = {
  ['\\'] = '\\textbackslash{}', ['{'] = '\\{', ['}'] = '\\}',
  ['$'] = '\\$', ['&'] = '\\&', ['#'] = '\\#', ['%'] = '\\%',
  ['_'] = '\\_', ['^'] = '\\^{}', ['~'] = '\\textasciitilde{}',
}
local function escapar(s)
  return (s:gsub('[\\{}$&#%%_^~]', especiales))
end

local function ulen(s) return utf8.len(s) or #s end

-- 1. Iconos en titulos ----------------------------------------------------
function Header(h)
  local out = pandoc.List()
  for _, el in ipairs(h.content) do
    if el.t ~= 'Image' then out:insert(el) end
  end
  while #out > 0 and (out[1].t == 'Space' or out[1].t == 'SoftBreak') do
    out:remove(1)
  end
  h.content = out
  -- Capitulos sin numero (Prefacio, Bibliografia, Apendices...): que la
  -- cabecera de sus paginas muestre su titulo y no el del capitulo anterior.
  if h.level == 1 and #out > 0 and h.classes:includes('unnumbered') then
    local t = escapar(pandoc.utils.stringify(out))
    return { h, latex('\\markboth{' .. t .. '}{' .. t .. '}') }
  end
  return h
end

-- 1b. Formulas en linea que terminan en un texto largo, p. ej.
-- $\xi = \text{"reactores defectuosos apartados antes del..."}$: una
-- formula no se puede partir entre lineas y se saldria del margen. El
-- texto final se saca de la formula para que se reparta como texto normal.
function Math(m)
  if m.mathtype ~= 'InlineMath' then return nil end
  local antes, txt = m.text:match('^(.-)\\text(%b{})%s*$')
  if not antes or txt:sub(2, -2):find('[{}\\$]') then return nil end
  txt = txt:sub(2, -2)
  if ulen(txt) < 30 then return nil end
  local out = pandoc.List({ pandoc.Math('InlineMath', antes), pandoc.Space() })
  out:extend(pandoc.read(txt, 'markdown').blocks[1].content)
  return out
end

-- 2. Salida de consola de R (bloques de codigo sin lenguaje) ----------------
function CodeBlock(cb)
  if #cb.classes == 0 then
    return latex('\\begin{SalidaR}\n' .. cb.text .. '\n\\end{SalidaR}')
  end
end

-- 3. Tablas ------------------------------------------------------------------
local ANCHO_ENCABEZADO = 14   -- caracteres a partir de los cuales se parte
local ANCHO_CELDA      = 34   -- idem, para las celdas del cuerpo

local function ancho_columna(texto, minimo)
  local palabra = 0
  for w in texto:gmatch('%S+') do palabra = math.max(palabra, ulen(w)) end
  return math.max(minimo, palabra * 0.21)
end

-- Reparte en varias lineas encabezados y celdas largas (tablas de kable)
local function partir_celdas(s)
  -- \textbf{\multicolumn{n}{al}{x}} -> \multicolumn{n}{al}{\textbf{x}}
  -- (kableExtra genera el orden erroneo, que LaTeX no admite)
  local function reordenar(cmd, arg)
    local n, al, x = arg:sub(2, -2):match('^\\multicolumn(%b{})(%b{})(%b{})$')
    if n then return '\\multicolumn' .. n .. al .. '{\\' .. cmd .. x .. '}' end
  end
  s = s:gsub('\\(textbf)(%b{})', reordenar)
  s = s:gsub('\\(textit)(%b{})', reordenar)
  s = s:gsub('\\(emph)(%b{})', reordenar)

  s = s:gsub('\\multicolumn{1}{c}{\\textbf(%b{})}', function(arg)
    local texto = arg:sub(2, -2)
    if ulen(texto) <= ANCHO_ENCABEZADO or texto:find('\\\\') then return nil end
    return string.format(
      '\\multicolumn{1}{c}{\\parbox[b]{%.1fcm}{\\centering\\textbf{%s}}}',
      ancho_columna(texto, 2.3), texto)
  end)

  s = s:gsub('\\multicolumn{1}{c}(%b{})', function(arg)
    local texto = arg:sub(2, -2)
    if texto:sub(1, 1) == '\\' or ulen(texto) <= ANCHO_CELDA then return nil end
    -- unas 2-3 lineas de entre 4 y 6 cm
    local ancho = math.min(6, math.max(ancho_columna(texto, 4), ulen(texto) * 0.09))
    return string.format(
      '\\multicolumn{1}{c}{\\parbox[t]{%.1fcm}{\\raggedright %s}}',
      ancho, texto)
  end)
  return s
end

-- Filas alternas en gris claro. Si desde_inicio es falso, solo se colorean
-- las filas entre \midrule y \bottomrule (el cuerpo de la tabla). Una fila
-- puede ocupar varias lineas: el color va al principio de la fila.
local function cebra(lineas, desde_inicio)
  local en_cuerpo, inicio, n, out = desde_inicio, desde_inicio, 0, {}
  for _, l in ipairs(lineas) do
    if l ~= '\0' then
      if l:match('^\\midrule') then
        en_cuerpo, inicio = true, true
      elseif l:match('^\\bottomrule') then
        en_cuerpo = false
      elseif en_cuerpo and l:match('%S') then
        if inicio and not l:match('^\\rowcolor') and not l:match('^\\[a-z]*rule') then
          n = n + 1
          if n % 2 == 0 then l = '\\rowcolor{rstarsfila}' .. l end
        end
        inicio = l:match('\\\\%s*$') ~= nil
      end
      out[#out + 1] = l
    end
  end
  return table.concat(out, '\n')
end

-- Estilo comun: filetes de booktabs, sin rayas verticales, filas alternas
local function estilo_libro(tab)
  -- sin rayas verticales en la especificacion de columnas
  tab = tab:gsub('^(\\begin{tabular})(%b{})', function(b, spec)
    return b .. spec:gsub('|', '')
  end)

  local lineas = {}
  for l in (tab .. '\n'):gmatch('(.-)\n') do lineas[#lineas + 1] = l end

  local con_hline = tab:find('\\hline', 1, true) ~= nil
  local reglas = {}               -- posiciones de \hline
  if con_hline then
    for i, l in ipairs(lineas) do
      if l:match('^%s*\\hline%s*$') then reglas[#reglas + 1] = i end
    end
    if #reglas >= 2 then
      for k, i in ipairs(reglas) do
        if k == 1 then lineas[i] = '\\toprule'
        elseif k == 2 then lineas[i] = '\\midrule'
        elseif k == #reglas then lineas[i] = '\\bottomrule'
        else lineas[i] = '\0' end
      end
    end
  end

  return cebra(lineas, false)
end

-- Columnas de texto largo (tablas de kable con celdas de frases): si la
-- tabla no cabe a lo ancho, esas columnas pasan a ser de ancho fijo y su
-- texto se reparte en varias lineas, en vez de reducir (o girar) la tabla
-- entera hasta hacerla ilegible.
local ANCHO_TEXTO_CM = 16      -- caja de texto (A4); otra edicion: -M ancho_texto_cm=...
local CM_POR_CARACTER = 0.17   -- a cuerpo \small, aproximadamente

local function largo_celda(c)
  c = c:gsub('\\[a-zA-Z]+%*?', ''):gsub('[{}$\\]', ''):gsub('^%s+', ''):gsub('%s+$', '')
  return ulen(c)
end

local function partir_fila(fila)
  local celdas, actual, prev = {}, {}, ''
  for ch in fila:gmatch(utf8.charpattern) do
    if ch == '&' and prev ~= '\\' then
      celdas[#celdas + 1] = table.concat(actual); actual = {}
    else
      actual[#actual + 1] = ch
    end
    prev = ch
  end
  celdas[#celdas + 1] = table.concat(actual)
  return celdas
end

local function ajustar_columnas(tab)
  local pos = ''
  local ini, fin, spec = tab:find('^\\begin{tabular}(%b{})')
  if not spec then
    ini, fin, pos, spec = tab:find('^\\begin{tabular}(%b[])(%b{})')
  end
  if not spec then return tab end
  local cols = spec:sub(2, -2):gsub('|', '')
  if not cols:match('^[lcr]+$') then return tab end
  local n = #cols
  local maximo, texto = {}, {}   -- largo total / largo sin formulas
  for j = 1, n do maximo[j], texto[j] = 0, 0 end
  local cuerpo = tab:match('\\midrule(.-)\\bottomrule') or ''
  for fila in (cuerpo .. '\\\\'):gmatch('(.-)\\\\') do
    if not fila:find('multicolumn', 1, true) then
      local celdas = partir_fila(fila:gsub('\\rowcolor%b{}', ''))
      if #celdas == n then
        for j = 1, n do
          maximo[j] = math.max(maximo[j], largo_celda(celdas[j]))
          local sin_math = celdas[j]:gsub('%$.-%$', ''):gsub('\\%(.-\\%)', '')
          texto[j] = math.max(texto[j], largo_celda(sin_math))
        end
      end
    end
  end
  local total = 0
  for j = 1, n do total = total + maximo[j] * CM_POR_CARACTER + 0.4 end
  if total <= ANCHO_TEXTO_CM then return tab end
  -- columnas que se parten: las de texto largo
  local fijo, largo_partidas = 0, 0
  for j = 1, n do
    if texto[j] > 22 then largo_partidas = largo_partidas + maximo[j]
    else fijo = fijo + maximo[j] * CM_POR_CARACTER + 0.4 end
  end
  local libre = ANCHO_TEXTO_CM - fijo - 0.4 * n
  if largo_partidas == 0 or libre < 4 then return tab end
  local nueva = {}
  for j = 1, n do
    if texto[j] > 22 then
      local cm = math.max(2.5, libre * maximo[j] / largo_partidas)
      nueva[j] = string.format('>{\\raggedright\\arraybackslash}p{%.2fcm}', cm)
    else
      nueva[j] = cols:sub(j, j)
    end
  end
  return '\\begin{tabular}' .. pos .. '{' .. table.concat(nueva) .. '}' .. tab:sub(fin + 1)
end

-- Tabla de kable (LaTeX crudo de knitr): devuelve el LaTeX transformado
local function arreglar_tabla(s)
  s = s:gsub('\\rowcolor{gray!10}', '')             -- se pone mas abajo
  -- font_size de kable_styling() esta pensado para la web (px): en el
  -- PDF todas las tablas van en el mismo cuerpo de letra
  s = s:gsub('\\fontsize%b{}%b{}\\selectfont', '\\small')
  -- una fila que empieza por "[" (p. ej. el intervalo [5,10]) se tomaria
  -- como argumento opcional del \\ de la fila anterior
  s = s:gsub('\n(%s*)%[', '\n%1{}[')
  -- con escape = FALSE, un "25 %" de una celda llega sin escapar y LaTeX
  -- lo tomaria como comentario (se comeria el resto de la fila)
  s = s:gsub('([^\\])%%', '%1\\%%')
  -- negritas de markdown (**x**) escritas en celdas con escape = FALSE
  s = s:gsub('%*%*(.-)%*%*', '\\textbf{%1}')
  s = partir_celdas(s)
  s = s:gsub('(\\begin{tabular}.-\\end{tabular})', function(tab)
    return '\\tablarstars{' .. ajustar_columnas(estilo_libro(tab)) .. '}'
  end)
  -- sin entorno flotante: centrada, en su sitio
  s = s:gsub('\\begin{table}%b[]', '\\begin{table}')
  s = s:gsub('\\begin{table}', '\\begin{center}')
  s = s:gsub('\\end{table}', '\\end{center}')
  return s
end

local function es_tabla_cruda(b)
  return b.t == 'RawBlock' and (b.format == 'latex' or b.format == 'tex')
         and b.text:find('\\begin{tabular}', 1, true) ~= nil
end

-- Tabla de markdown (|...|). Si es corta, se convierte en tabular (para
-- que vaya en un bloque con su rotulo); si es larga (puede ocupar mas de
-- una pagina), sigue siendo longtable y el rotulo se mete en su pie, de
-- modo que siempre acompana a las ultimas filas de la tabla.
local FILAS_TABLA_LARGA = 14

local function a_latex(bloques)
  return (pandoc.write(pandoc.Pandoc(bloques), 'latex'):gsub('%s+$', ''))
end

local function filas_de(tbl)
  local n = 0
  for _, b in ipairs(tbl.bodies or {}) do n = n + #(b.body or {}) end
  return n
end

local function tabla_markdown(tbl, rotulo)
  if not pandoc.write then return nil end            -- pandoc antiguo
  local ok, tex = pcall(pandoc.write, pandoc.Pandoc({ tbl }), 'latex')
  if not ok or not tex:find('\\begin{longtable}', 1, true) then return nil end
  tex = tex:gsub('\\noalign{}', '')
  local _, fin_spec, spec = tex:find('\\begin{longtable}%b[](%b{})')
  if not spec then _, fin_spec, spec = tex:find('\\begin{longtable}(%b{})') end
  if not spec then return nil end
  local cuerpo = tex:sub(fin_spec + 1):match('^(.*)\\end{longtable}')
  if not cuerpo then return nil end
  local cab  = (cuerpo:match('^(.-)\\endhead') or ''):gsub('\\endfirsthead.*$', '')
  local pie  = cuerpo:match('\\endhead(.-)\\endlastfoot') or ''
  local filas = cuerpo:match('\\endlastfoot(.*)$') or cuerpo
  if filas_de(tbl) > FILAS_TABLA_LARGA then
    local lineas = {}
    for l in (filas .. '\n'):gmatch('(.-)\n') do lineas[#lineas + 1] = l end
    filas = cebra(lineas, true)
    local ncol = #(tbl.colspecs or {})
    local final = pie
    if rotulo and ncol > 0 then
      final = pie .. '\n\\multicolumn{' .. ncol .. '}{c}{\\rule{0pt}{1.6em}\\small ' ..
              a_latex(rotulo.content):gsub('\n', ' ') .. '}\\\\\n'
    end
    return latex('\\begingroup\\small\n\\begin{longtable}[]' .. spec .. '\n' ..
                 cab .. '\\endhead\n' .. final .. '\\endlastfoot\n' .. filas ..
                 '\n\\end{longtable}\n\\endgroup'), true
  end

  local tab = '\\begin{tabular}' .. spec .. '\n' .. cab .. filas .. pie ..
              '\n\\end{tabular}'
  tab = tab:gsub('\n%s*\n', '\n')
  return latex('\\begin{center}\\small\n\\tablarstars{' .. estilo_libro(tab) ..
               '}\n\\end{center}'), false
end

-- 4 a 7. Recorrido del documento --------------------------------------------
local function es_rotulo(b)
  return b and b.t == 'Div' and
         (b.attributes['style'] or ''):match('text%-align:%s*center') ~= nil
end

-- Parrafo formado solo por imagenes (p. ej. un grafico de R)
local function es_imagen(b)
  if not b or (b.t ~= 'Para' and b.t ~= 'Plain') then return false end
  local hay = false
  for _, el in ipairs(b.content) do
    if el.t == 'Image' then hay = true
    elseif el.t ~= 'Space' and el.t ~= 'SoftBreak' and el.t ~= 'LineBreak' then
      return false
    end
  end
  return hay
end

local function rotulo_latex(div)
  local out = pandoc.List({ latex('\\begin{rotulo}') })
  out:extend(div.content)
  out:insert(latex('\\end{rotulo}'))
  return out
end

-- Recuadros de la web: clase -> color del recuadro (definidos en preamble.tex)
local RECUADROS = {
  ['callout-tip'] = 'eerecuadro', ['callout-note'] = 'eerecuadro',
  ['rmdnote'] = 'eerecuadro', ['rmdtip'] = 'eerecuadro',
  ['rmdimportant'] = 'eeimportante',
  ['rmdwarning'] = 'eeaviso', ['rmdcaution'] = 'eeaviso',
  ['callout-warning'] = 'eeaviso', ['callout-important'] = 'eeimportante',
  ['callout-caution'] = 'eeaviso',
}
local function tipo_recuadro(div)
  for _, c in ipairs(div.classes) do
    if RECUADROS[c] then return RECUADROS[c] end
  end
end

local procesar   -- declaracion adelantada (recursiva)

procesar = function(bl)
  local out = pandoc.List()
  local i, n = 1, #bl
  while i <= n do
    local b = bl[i]

    if b.t == 'Header' and b.level == 1 and #b.content == 0 then
      -- 7. Portada web: se salta hasta el siguiente capitulo.
      i = i + 1
      while i <= n and not (bl[i].t == 'Header' and bl[i].level == 1) do
        i = i + 1
      end

    elseif b.t == 'Div' and tipo_recuadro(b) then
      -- 6. Recuadros (callouts)
      out:insert(latex('\\begin{recuadro}{' .. tipo_recuadro(b) .. '}'))
      out:extend(procesar(b.content))
      out:insert(latex('\\end{recuadro}'))
      i = i + 1

    else
      -- 3 y 4. Tablas e imagenes
      local elemento, con_rotulo = nil, false
      -- rotulo que acompana al elemento: el bloque "Tabla X.Y." que le
      -- sigue o, en las tablas de markdown sin el, su propio "Table:"
      local rotulo, salto = nil, 1
      if es_rotulo(bl[i + 1]) then rotulo, salto = bl[i + 1], 2 end
      if es_tabla_cruda(b) then
        elemento = latex(arreglar_tabla(b.text))
      elseif b.t == 'Table' then
        local cap = b.caption and b.caption.long or {}
        if not rotulo and #cap > 0 then
          rotulo = pandoc.Div(cap, pandoc.Attr('', {}, {style = 'text-align: center;'}))
        end
        b.caption = { long = pandoc.Blocks({}) }  -- sin \caption de LaTeX
        elemento, con_rotulo = tabla_markdown(b, rotulo)
      elseif es_imagen(b) then
        elemento = b
      end

      if elemento and con_rotulo then
        -- tabla larga que ya lleva el rotulo en su pie
        out:insert(elemento)
        i = i + salto
      elseif elemento and rotulo then
        -- 5. Figura o tabla + rotulo, siempre en la misma pagina
        out:insert(latex('\\begin{rstarsbloque}'))
        out:insert(elemento)
        out:extend(rotulo_latex(rotulo))
        out:insert(latex('\\end{rstarsbloque}'))
        i = i + salto
      elseif elemento and es_imagen(b) then
        out:insert(latex('\\begin{center}'))
        out:insert(elemento)
        out:insert(latex('\\end{center}'))
        i = i + 1
      elseif elemento then
        out:insert(elemento)
        i = i + 1
      elseif es_rotulo(b) then
        out:extend(rotulo_latex(b))
        i = i + 1
      else
        out:insert(b)
        i = i + 1
      end
    end
  end
  return out
end

function Pandoc(doc)
  local ancho = doc.meta.ancho_texto_cm
  if ancho then ANCHO_TEXTO_CM = tonumber(pandoc.utils.stringify(ancho)) or ANCHO_TEXTO_CM end
  doc.blocks = procesar(doc.blocks)
  -- Edicion de imprenta: paginas preliminares en numeros romanos y el
  -- cuerpo del libro (desde el capitulo 1) en arabigos.
  if doc.meta.edicion_imprenta then
    for k, b in ipairs(doc.blocks) do
      if b.t == 'Header' and b.level == 1 and not b.classes:includes('unnumbered') then
        doc.blocks:insert(k, latex('\\mainmatter'))
        break
      end
    end
  end
  return doc
end
