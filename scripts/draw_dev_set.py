"""
Draw the development set for the response timing and arrears study.
Samples 30 residential cases from the analytic sample, excluding the 300 validation cases:
10 per filing year, 7 with a tenant response and 3 without.
Working directory should be the main folder of the rag-eviction-analysis repo.
"""
import os
import pandas as pd
import pyreadr
from openpyxl import Workbook
from openpyxl.styles import Font, PatternFill, Alignment
from openpyxl.worksheet.datavalidation import DataValidation

SEED = 20261129
YEARS = [2022, 2023, 2024]
N_WITH_RESPONSE = 7  # per year
N_WITHOUT_RESPONSE = 3  # per year
OUTPUT_FOLDER = "data/dev_set"
TEXT_FOLDER = os.path.join(OUTPUT_FOLDER, "case_text")

# columns in the coding sheet and their widths
CODING_COLUMNS = [
    ("case_number", 14),
    ("year", 6),
    ("case_file_date", 13),
    ("response_deadline", 15),
    ("deadline_source_doc", 30),
    ("n_summonses", 11),
    ("response_present", 15),
    ("n_responses", 11),
    ("response_doc", 34),
    ("response_signed_date", 17),
    ("response_filed_date", 17),
    ("response_filed_by", 18),
    ("monthly_rent", 12),
    ("rent_period", 11),
    ("rent_source_doc", 30),
    ("codebook_question", 40),
    ("minutes_spent", 12),
    ("notes", 40)
]
DATE_COLUMNS = ["case_file_date", "response_deadline", "response_signed_date", "response_filed_date"]
DROPDOWNS = {
    "response_present": ["yes", "no"],
    "response_filed_by": ["tenant", "tenant_attorney", "landlord_side", "unclear"],
    "rent_period": ["monthly", "weekly", "other", "not_stated"]
}
HEADER_FILL = PatternFill("solid", fgColor="E7F1FB")

def read_rds(path):
    """read an rds file into a pandas dataframe"""
    return list(pyreadr.read_r(path).values())[0]

def draw_sample(analytic, verified):
    """draw the stratified development sample, excluding validation cases"""
    pool = analytic[~analytic["case_number"].isin(verified["case_number"])].copy()
    pool["year"] = pool["year"].astype(int)
    pool["has_response"] = pool["defendant_appearance"].astype(bool)

    draws = []
    for year in YEARS:
        with_response = pool[(pool["year"] == year) & (pool["has_response"])]
        without_response = pool[(pool["year"] == year) & (~pool["has_response"])]
        draws.append(with_response.sample(n=N_WITH_RESPONSE, random_state=SEED))
        draws.append(without_response.sample(n=N_WITHOUT_RESPONSE, random_state=SEED))

    dev = pd.concat(draws).sort_values(["year", "case_number"]).reset_index(drop=True)
    return dev

def write_case_text(docs):
    """write all OCR text for each case into one text file per case"""
    os.makedirs(TEXT_FOLDER, exist_ok=True)
    for case_number, case_docs in docs.groupby("case_number"):
        with open(os.path.join(TEXT_FOLDER, f"{case_number}.txt"), "w", encoding="utf-8") as f:
            for _, row in case_docs.sort_values("document").iterrows():
                text = row["text"] if row["text"] else ""
                f.write(f"\n\n===== {row['document']} =====\n\n{text}")

def write_header(sheet, columns):
    """write a bold, shaded header row and set column widths"""
    for col_num, (name, width) in enumerate(columns, start=1):
        cell = sheet.cell(row=1, column=col_num, value=name)
        cell.font = Font(bold=True)
        cell.fill = HEADER_FILL
        cell.alignment = Alignment(wrap_text=True, vertical="top")
        sheet.column_dimensions[cell.column_letter].width = width

def add_dropdown(sheet, col_num, options, n_rows):
    """add a dropdown list to one column of the coding sheet"""
    letter = sheet.cell(row=1, column=col_num).column_letter
    validation = DataValidation(type="list", formula1='"' + ",".join(options) + '"', allow_blank=True)
    sheet.add_data_validation(validation)
    validation.add(f"{letter}2:{letter}{n_rows + 1}")

def write_coding_sheet(dev, docs, file_dates):
    """write the coding sheet with one row per case and a tab listing each case's documents"""
    wb = Workbook()
    col_nums = {name: col_num for col_num, (name, _) in enumerate(CODING_COLUMNS, start=1)}

    # coding tab
    coding = wb.active
    coding.title = "coding"
    write_header(coding, CODING_COLUMNS)
    coding.freeze_panes = "B2"
    for i, case in dev.iterrows():
        row_num = i + 2
        coding.cell(row=row_num, column=col_nums["case_number"], value=case["case_number"])
        coding.cell(row=row_num, column=col_nums["year"], value=int(case["year"]))
        file_date = file_dates.get(case["case_number"])
        if pd.notna(file_date):
            coding.cell(row=row_num, column=col_nums["case_file_date"], value=pd.Timestamp(file_date).date())
        for name in DATE_COLUMNS:
            coding.cell(row=row_num, column=col_nums[name]).number_format = "yyyy-mm-dd"
    for name, options in DROPDOWNS.items():
        add_dropdown(coding, col_nums[name], options, len(dev))

    # documents tab
    documents = wb.create_sheet("documents")
    write_header(documents, [("case_number", 14), ("document", 60), ("likely_response", 15), ("likely_summons", 15)])
    documents.freeze_panes = "A2"
    docs = docs.sort_values(["case_number", "document"])
    for row_num, (_, doc) in enumerate(docs.iterrows(), start=2):
        documents.cell(row=row_num, column=1, value=doc["case_number"])
        documents.cell(row=row_num, column=2, value=doc["document"])
        documents.cell(row=row_num, column=3, value="yes" if doc["likely_response"] else "")
        documents.cell(row=row_num, column=4, value="yes" if doc["likely_summons"] else "")

    wb.save(os.path.join(OUTPUT_FOLDER, "dev_coding_sheet.xlsx"))

# load data
analytic = read_rds("data/analytic_sample.rds")
verified = pd.read_excel("data/verified_data.xlsx")
filing = pd.read_excel("data/case_numbers_filing_dates.xlsx")
ocr_final = read_rds("data/ocr_final.rds")

# draw the sample and save the case list
dev = draw_sample(analytic, verified)
assert len(dev) == 30
assert not dev["case_number"].isin(verified["case_number"]).any()
os.makedirs(OUTPUT_FOLDER, exist_ok=True)
dev[["case_number", "year"]].to_csv(os.path.join(OUTPUT_FOLDER, "dev_cases.csv"), index=False)

# keep the earliest filing date for each case
file_dates = (
    filing.dropna(subset=["file_date"])
    .sort_values("file_date")
    .drop_duplicates("case_number")
    .set_index("case_number")["file_date"]
)

# pull documents for sampled cases and flag likely responses and summonses
ocr_final["case_number"] = ocr_final["direc"].str.split("/").str[-1]
docs = ocr_final[ocr_final["case_number"].isin(dev["case_number"])].copy()
docs["likely_response"] = (
    docs["document"].str.contains("answer|response|appearance", regex=True)
    & ~docs["document"].str.contains("garnish|order_fee", regex=True)
)
docs["likely_summons"] = docs["document"].str.contains("summons")

# write outputs
write_case_text(docs)
write_coding_sheet(dev, docs, file_dates)

print(f"Drew {len(dev)} cases, {dev['has_response'].sum()} with a response")
print(f"Wrote {len(docs)} documents across {docs['case_number'].nunique()} cases to {TEXT_FOLDER}")
missing = set(dev["case_number"]) - set(docs["case_number"])
if missing:
    print("No OCR text found for:", sorted(missing))
