# 📂 Carpeta LEEMAC — Rutinas AutoLISP

Este directorio contiene rutinas desarrolladas por **LeeMac Programming**.  
Fuente oficial: [http://www.lee-mac.com](http://www.lee-mac.com)  

---

## 📑 Créditos
- Autor: **Lee Mac**  
- Copyright © 2014 (y posteriores)  
- Todas las rutinas mantienen sus encabezados originales.  
- Este repositorio solo las organiza y documenta para consulta pública.  

---

## 📂 Contenido
Ejemplos de rutinas incluidas:

- `LM_2DProjection.lsp` → Proyección de objetos 2D entre marcos de referencia.  
- `LM_AddVertex.lsp` → Agregar vértices a polilíneas.  
- `LM_AlignTextToCurve.lsp` → Alinear textos a lo largo de una curva.  
- `LM_BlockBreak.lsp` → Inserción de bloques que interrumpen líneas automáticamente.  
- `LM_BatchAttributeEditor.lsp` → Edición masiva de atributos en bloques.  

*(La lista puede ampliarse según las rutinas que decidas subir.)*

---

## ⚙️ Uso
1. Copia la rutina deseada desde la carpeta `LEEMAC/` a tu entorno de AutoCAD.  
2. Cárgala con:  
   ```lisp
   (load "LM_2DProjection.lsp")