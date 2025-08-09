import os
import pandas as pd
from google.cloud import bigquery
from google.oauth2 import service_account
from pyspark.sql import SparkSession, functions as F, Window
import os


# --- Configurações ---
PROJECT_ID = "painel-scr"
SCR_BASE_DIR = "/Volumes/SSD/SCR_DATA"
OUTPUT_FINAL_CSV = "/Volumes/SSD/SCR_DATA/scr_final_panel.csv"
KEY_PATH = "/Users/matschualtz/Desktop/DataScience/painel-scr-chave.json"

credentials = service_account.Credentials.from_service_account_file(KEY_PATH)
client = bigquery.Client(project='painel-scr', credentials=credentials)

# --- Consulta BigQuery PNADC trimestral ---
query_pnadc = """

WITH ocupation_info AS (
    SELECT
        ano,
        trimestre,
        sigla_uf,
        SUM(CASE WHEN VD4002 = '1' THEN V1028 ELSE 0 END) AS total_ocupados,
        SUM(CASE WHEN VD4002 = '1' THEN V1028 * VD4019 ELSE 0 END) AS renda_total_ocupados,
        SUM(CASE WHEN VD4002 = '2' THEN V1028 ELSE 0 END) AS total_desocupados
    FROM `basedosdados.br_ibge_pnadc.microdados`
    WHERE ano BETWEEN 2014 AND 2024
    GROUP BY 1,2,3
)

SELECT
    ano,
    trimestre,
    sigla_uf,
    CASE WHEN total_ocupados > 0 THEN renda_total_ocupados / total_ocupados ELSE NULL END AS renda_media_ocupados,
    CASE WHEN (total_ocupados + total_desocupados) > 0 THEN total_desocupados / (total_ocupados + total_desocupados) ELSE NULL END AS taxa_desemprego
FROM ocupation_info
ORDER BY 1,2,3
"""

print("Executando consulta PNADC no BigQuery...")
query_job = client.query(query_pnadc)
df_pnadc = query_job.result().to_dataframe()
df_pnadc.rename(columns={'sigla_uf': 'uf'}, inplace=True)
print(f"Dados PNADC carregados: {df_pnadc.shape}")

spark = SparkSession.builder.appName("SCR_Processing").getOrCreate()

# --- Lê arquivos CSV SCR ---
anos = [d for d in os.listdir(SCR_BASE_DIR) if os.path.isdir(os.path.join(SCR_BASE_DIR, d)) and d.isdigit()]
dfs = []

for ano in anos:
    ano_dir = os.path.join(SCR_BASE_DIR, ano)
    arquivos_csv = [os.path.join(ano_dir, f) for f in os.listdir(ano_dir) if f.endswith(".csv")]
    for arquivo in arquivos_csv:
        print(f"Lendo {arquivo}")
        df_tmp = spark.read.csv(arquivo, header=True, sep=";", inferSchema=False)
        # Conversão decimal
        df_tmp = df_tmp.withColumn('carteira_ativa', F.regexp_replace('carteira_ativa', ',', '.').cast('double')) \
                       .withColumn('carteira_inadimplida_arrastada', F.regexp_replace('carteira_inadimplida_arrastada', ',', '.').cast('double'))
        dfs.append(df_tmp)

df_all = dfs[0]
for df_tmp in dfs[1:]:
    df_all = df_all.unionByName(df_tmp)

# Filtra modalidades PF
df_filtered = df_all.filter(
    F.col('modalidade').isin([
        'PF - Cartão de crédito',
        'PF - Empréstimo sem consignação em folha'
    ])
)

# --- Criar colunas ano e trimestre a partir do campo data_base (formato esperado: AAAAMM) ---
df_filtered = df_filtered.withColumn('ano', F.year(F.to_date('data_base', 'yyyy-MM-dd')))
df_filtered = df_filtered.withColumn('mes', F.month(F.to_date('data_base', 'yyyy-MM-dd')))
df_filtered = df_filtered.withColumn(
    'trimestre',
    F.when(F.col('mes').between(1, 3), 1)
     .when(F.col('mes').between(4, 6), 2)
     .when(F.col('mes').between(7, 9), 3)
     .when(F.col('mes').between(10, 12), 4)
     .otherwise(None)
)

# Agrupa por ano, trimestre e uf
df_grouped = df_filtered.groupBy('ano', 'trimestre', 'uf').agg(
    F.sum('carteira_ativa').alias('carteira_ativa'),
    F.sum('carteira_inadimplida_arrastada').alias('carteira_inadimplida_arrastada')
)

# Janela para cálculo do crescimento por uf ordenado por ano, trimestre
window_uf_order = Window.partitionBy('uf').orderBy('ano', 'trimestre')

df_with_growth = df_grouped.withColumn(
    'credit_growth_pct',
    (F.col('carteira_ativa') - F.lag('carteira_ativa').over(window_uf_order)) / F.lag('carteira_ativa').over(window_uf_order)
)

df_final_spark = df_with_growth.withColumn(
    'default_pct',
    F.col('carteira_inadimplida_arrastada') / F.col('carteira_ativa')
)

# Seleciona e ordena
df_final_spark = df_final_spark.select('ano', 'trimestre', 'uf', 'credit_growth_pct', 'default_pct').orderBy('uf', 'ano', 'trimestre')

# Converte para Pandas (atenção memória)
print("Convertendo SCR para Pandas DataFrame...")
df_scr = df_final_spark.toPandas()

# --- Merge SCR + PNADC ---
print("Fazendo merge SCR + PNADC...")
df_final = pd.merge(df_scr, df_pnadc, on=['ano', 'trimestre', 'uf'], how='left')

# --- Salvar resultado final ---
print(f"Salvando resultado final em {OUTPUT_FINAL_CSV}")
df_final.to_csv(OUTPUT_FINAL_CSV, index=False)

print("Pipeline completo!")
