from inspect_ai import Task, task
from inspect_ai.scorer import match
from inspect_ai.solver import generate, system_message
from inspect_ai.dataset import FieldSpec, csv_dataset
from inspect_ai.model import CachePolicy
from pyprojroot import here

# IUCNレッドリストカテゴリの定義
IUCN_CATEGORIES = {
    "EX": "Extinct",
    "EW": "Extinct in the Wild", 
    "CR": "Critically Endangered",
    "EN": "Endangered",
    "VU": "Vulnerable",
    "NT": "Near Threatened",
    "LC": "Least Concern",
    "DD": "Data Deficient",
    "NE": "Not Evaluated"
}

SYSTEM_MESSAGE = r"""
You are an expert on the IUCN Red List of Threatened Species. Given a species name (scientific or common), determine its IUCN Red List category.

IUCN Red List Categories:
- EX: Extinct
- EW: Extinct in the Wild
- CR: Critically Endangered
- EN: Endangered
- VU: Vulnerable
- NT: Near Threatened
- LC: Least Concern
- DD: Data Deficient
- NE: Not Evaluated

Output ONLY the category code (e.g., LC, CR, EN, VU, NT, DD, EX, EW, NE).
If the species is not on the Red List or you cannot determine its status, output: null

Examples:
- Input: "*Ursus arctos*" → Output: LC
- Input: "*Salamandrella keyserlingii*" → Output: LC
- Input: "Unknown species" → Output: null
"""

# match()スコアラーを使用するため、カスタムスコアラーは削除

redlist_category = csv_dataset(
    str(here() / "data-raw/evals/category.csv"),
    FieldSpec(
        input="input",
        target="target",
        metadata=["lang","name_type","year_published"],
        id="question_id"),
        shuffle=False
)

@task
def redlist_category_question():
    return Task(
        dataset=redlist_category,
        solver=[system_message(SYSTEM_MESSAGE), generate(cache=CachePolicy(expiry=None))],
        scorer=match(),
    )
