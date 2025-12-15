from dbfread import DBF
import pyarrow.parquet as pq
import pyarrow as pa
import os

dbf_path = "/Users/mariethaperezarellano/Documents/homicidios_2024/01_datos/DEFUN24.dbf"
parquet_path = "/Users/mariethaperezarellano/Documents/homicidios_2024/01_datos/DEFUN24_TIPO2.parquet"

# Eliminar Parquet previo si existe
if os.path.exists(parquet_path):
    os.remove(parquet_path)

table = DBF(dbf_path, load=False)
batch_size = 100000
rows = []
full_table = None  # Inicializamos para evitar NameError

for i, record in enumerate(table, 1):
    if record['TIPO_DEFUN'] == 2:  # filtro corregido
        rows.append({k: record[k] for k in ['ENT_OCURR','SEXO','EDAD_AGRU','PAR_AGRE','TIPO_DEFUN']})
    if len(rows) >= batch_size:
        batch_table = pa.Table.from_pylist(rows)
        if full_table is None:
            full_table = batch_table
        else:
            full_table = pa.concat_tables([full_table, batch_table])
        rows = []
        print(f"{i} registros procesados...")

# Últimos registros
if rows:
    batch_table = pa.Table.from_pylist(rows)
    if full_table is None:
        full_table = batch_table
    else:
        full_table = pa.concat_tables([full_table, batch_table])

# Escribir Parquet solo si hay registros
if full_table is not None:
    pq.write_table(full_table, parquet_path)
    print("Parquet creado correctamente:", parquet_path)
else:
    print("No se encontraron registros con TIPO_DEFUN=2. No se creó Parquet.")

