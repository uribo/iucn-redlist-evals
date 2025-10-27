from inspect_ai import Task, task
from inspect_ai.scorer import choice, Score, Scorer, scorer, Target, accuracy, stderr
from inspect_ai.solver import (
    Solver, 
    TaskState, 
    solver,
    system_message,
    multiple_choice,
    chain
)
from inspect_ai.solver import generate as inspect_generate
from inspect_ai.dataset import FieldSpec, json_dataset
from inspect_ai.model import CachePolicy
from inspect_ai.model import GenerateConfig
from typing import Any
from pydantic import BaseModel
import re
from pyprojroot import here


# 最適化されたシステムメッセージ
OPTIMIZED_SYSTEM_MESSAGE = r"""
You are a biological taxonomy expert. Given a species name and taxonomic choices, select the correct classification.

First output the classification as JSON:
```json
{"Kingdom": "...", "Phylum": "...", "Class": "...", "Order": "...", "Family": "..."}
```

Then select the correct answer: ANSWER: [letter]
"""

# 最適化された選択肢テンプレート
OPTIMIZED_TAXON_TEMPLATE = r"""
Species: {question}

{choices}

Output JSON classification, then: ANSWER: [letter]
"""

# 選択肢を最適化するソルバー
@solver
def optimize_choices() -> Solver:
    """選択肢の共通部分を抽出して短縮表現にする"""
    async def solve(state: TaskState, generate: Any) -> TaskState:
        if not state.choices:
            return state
        
        # 選択肢をパースして共通部分を見つける
        parsed_choices = []
        for choice in state.choices:
            # プレフィックスを除去
            text = re.sub(r'^[A-Z]\)\s*', '', choice.value)
            parts = [p.strip() for p in text.split('>')]
            parsed_choices.append(parts)
        
        # 共通プレフィックスを見つける
        common_prefix = []
        if parsed_choices:
            for i in range(len(parsed_choices[0])):
                if all(len(pc) > i and pc[i] == parsed_choices[0][i] for pc in parsed_choices):
                    common_prefix.append(parsed_choices[0][i])
                else:
                    break
        
        # 共通部分がある場合は、それを省略した形式に変更
        if len(common_prefix) >= 2:  # 少なくとも2つ以上の共通要素がある場合
            # 共通部分を説明として追加
            common_text = " > ".join(common_prefix)
            state.metadata["common_taxonomy"] = common_text
            
            # 選択肢を短縮形式に変更
            new_choices = []
            for i, (choice, parsed) in enumerate(zip(state.choices, parsed_choices)):
                # 共通部分を除いた部分のみを表示
                unique_parts = parsed[len(common_prefix):]
                if unique_parts:
                    short_text = " > ".join(unique_parts)
                else:
                    short_text = "[Same as common]"
                
                # プレフィックスを保持
                prefix_match = re.match(r'^([A-Z]\))\s*', choice.value)
                if prefix_match:
                    new_text = f"{prefix_match.group(1)} {short_text}"
                else:
                    new_text = short_text
                
                choice.value = new_text
            
            # プロンプトに共通部分の情報を追加
            state.user_prompt.text = f"{state.user_prompt.text}\n\nCommon taxonomy: {common_text}"
        
        return state
    
    return solve

# 短い選択肢形式の例
MINIMAL_TAXON_TEMPLATE = r"""
{question}

Common: {common_taxonomy}
Choices (showing only differences):
{choices}

ANSWER: [letter]
"""

# JSONのみの出力を求める最小限のテンプレート
JSON_ONLY_TEMPLATE = r"""
{question}
{choices}

Output only:
1. JSON: {{"Kingdom":"...","Phylum":"...","Class":"...","Order":"...","Family":"..."}}
2. ANSWER: [letter]
"""

# Define scoring values
CORRECT = "C"
PARTIAL = "P"
INCORRECT = "I"

# カスタムmultiple_choiceソルバー（キャッシュ対応）
@solver
def multiple_choice_with_cache(
    template: str | None = None,
    cot: bool = False,
    multiple_correct: bool = False,
    cache: bool = True
) -> Solver:
    """キャッシュ対応のmultiple choiceソルバー"""
    
    async def solve(state: TaskState, generate: Any) -> TaskState:
        # multiple_choice の内部実装を模倣
        if not state.choices:
            return state
        
        # 選択肢をフォーマット
        choices_text = "\n".join([choice.value for choice in state.choices])
        letters = ",".join([chr(65 + i) for i in range(len(state.choices))])
        
        # テンプレートを適用
        if template:
            question_text = template.format(
                question=state.user_prompt.text,
                choices=choices_text,
                letters=letters
            )
        else:
            # デフォルトテンプレートを使用
            question_text = f"{state.user_prompt.text}\n\n{choices_text}\n\nANSWER: "
        
        # プロンプトを更新
        state.user_prompt.text = question_text
        
        # キャッシュを有効にしてgenerate
        gen_with_cache = inspect_generate(cache=cache)
        state = await gen_with_cache(state, generate)
        
        # 回答を解析してchoicesに正しい回答をマーク
        if state.output:
            answer_text = state.output.completion
            # ANSWER: [letter] パターンを探す（JSONの後でも対応）
            import re
            # 複数のパターンに対応: ANSWER: [A], ANSWER: A, [A]など
            patterns = [
                r'ANSWER:\s*\[([A-Z])\]',  # ANSWER: [A]
                r'ANSWER:\s*([A-Z])',       # ANSWER: A
                r'\[([A-Z])\]\s*$',         # 末尾の[A]
                r'\b([A-Z])\b\s*$'          # 末尾の単独のA
            ]
            
            match = None
            for pattern in patterns:
                match = re.search(pattern, answer_text)
                if match:
                    break
            
            if match:
                answer_letter = match.group(1)
                answer_index = ord(answer_letter) - 65
                if 0 <= answer_index < len(state.choices):
                    for i, choice in enumerate(state.choices):
                        choice.correct = (i == answer_index)
        
        return state
    
    return solve

def parse_taxonomic_classification(text: str) -> dict[str, str]:
    """Parse taxonomic classification from text format like 'A) Kingdom (Order) > Phylum (Class) > ...'"""
    taxonomy = {}
    
    # Remove letter prefix if present (e.g., "A) " or "E) ")
    text = re.sub(r'^[A-Z]\)\s*', '', text)
    
    # Split by '>' to get each level
    parts = text.split('>')
    
    for part in parts:
        part = part.strip()
        # Extract name and rank using regex
        match = re.match(r'(\w+)\s*\((\w+)\)', part)
        if match:
            name, rank = match.groups()
            taxonomy[rank.lower()] = name
    
    return taxonomy

@scorer(metrics=[accuracy(), stderr()])
def taxon_partial_scorer() -> Scorer:
    """
    Custom scorer for taxonomic classification that supports partial matches.
    
    Scoring logic:
    - C (Correct): All taxonomic levels match correctly
    - P (Partial): Some taxonomic levels match (higher levels weighted more)
    - I (Incorrect): No match or wrong answer selected
    """
    
    async def score(state: TaskState, target: Target) -> Score:
        # Get the selected choice index from the state
        selected_indices = [i for i, choice in enumerate(state.choices) if choice.correct is True]
        
        if not selected_indices:
            return Score(
                value=INCORRECT,
                answer="No answer selected",
                explanation="The model did not select any answer"
            )
        
        selected_index = selected_indices[0]
        
        # Check if the selected answer matches the target
        from inspect_ai._util.answer import answer_character, answer_index
        target_index = answer_index(target.text)
        
        if selected_index == target_index:
            return Score(
                value=CORRECT,
                answer=answer_character(selected_index),
                explanation="Correct answer selected"
            )
        
        # If not exact match, check for partial taxonomic match
        selected_choice_text = state.choices[selected_index].value
        target_choice_text = state.choices[target_index].value
        
        # Parse taxonomic classifications
        selected_taxonomy = parse_taxonomic_classification(selected_choice_text)
        target_taxonomy = parse_taxonomic_classification(target_choice_text)
        
        # Define taxonomic levels in hierarchical order (higher to lower)
        levels = ['kingdom', 'phylum', 'class', 'order', 'family']
        
        # Count matches at each level
        matches = 0
        total_levels = 0
        match_details = []
        
        for level in levels:
            if level in selected_taxonomy and level in target_taxonomy:
                total_levels += 1
                if selected_taxonomy[level] == target_taxonomy[level]:
                    matches += 1
                    match_details.append(f"{level}: ✓")
                else:
                    match_details.append(f"{level}: ✗ (got {selected_taxonomy[level]}, expected {target_taxonomy[level]})")
        
        # Determine if it's a partial match
        if total_levels == 0:
            # No valid taxonomic levels found in either choice
            return Score(
                value=INCORRECT,
                answer=answer_character(selected_index),
                explanation="Could not parse taxonomic levels from the choices"
            )
        
        if matches == total_levels:
            # All levels match but wrong answer selected (Order/Class position differs)
            explanation = f"All taxonomic levels match but the order/position differs from the correct answer\n"
            explanation += f"Selected: {answer_character(selected_index)} - {selected_choice_text}\n"
            explanation += f"Expected: {answer_character(target_index)} - {target_choice_text}\n"
            explanation += "\nTaxonomic comparison:\n"
            explanation += "\n".join(match_details)
            return Score(
                value=INCORRECT,
                answer=answer_character(selected_index),
                explanation=explanation
            )
        elif matches > 0:
            # Partial match
            match_percentage = (matches / total_levels) * 100
            explanation = f"Partial match: {matches}/{total_levels} levels correct ({match_percentage:.0f}%)\n"
            explanation += "\n".join(match_details)
            
            return Score(
                value=PARTIAL,
                answer=answer_character(selected_index),
                explanation=explanation
            )
        else:
            # No matches
            explanation = f"Incorrect: No taxonomic levels match\n"
            explanation += "\n".join(match_details)
            
            return Score(
                value=INCORRECT,
                answer=answer_character(selected_index),
                explanation=explanation
            )
    
    return score

taxon_multiple = json_dataset(
    str(here() / "data-raw/evals/taxon.jsonl"),
    FieldSpec(
        input="input",
        choices="choices",
        target="target",
        metadata=["assessment_id","sis_id","lang","name_type","year_published"],
        id="question_id"),
        shuffle=False
)

taxon_random = json_dataset(
    str(here() / "data-raw/evals/taxon_random.jsonl"),
    FieldSpec(
        input="input",
        choices="choices",
        target="target",
        metadata=["assessment_id","sis_id","lang","name_type","year_published"],
        id="question_id"),
        shuffle=False
)

@task
def taxon_multiple_question():
    """最小限のトークンで動作するタスク（キャッシュ対応）"""
    return Task(
        dataset=taxon_multiple,
        solver=chain(
            # 選択肢を最適化
            optimize_choices(),
            # 短いシステムメッセージ
            system_message(OPTIMIZED_SYSTEM_MESSAGE),
            # キャッシュを有効にしたmultiple choice
            multiple_choice_with_cache(
                template=JSON_ONLY_TEMPLATE,
                cot=False,
                multiple_correct=False,
                cache=CachePolicy(expiry=None)
            )
        ),
        scorer=taxon_partial_scorer(),
    )

@task
def taxon_random_question():
    """ランダムな分類タスク（キャッシュ対応）"""
    return Task(
        dataset=taxon_random,
        solver=chain(
            # 選択肢を最適化
            optimize_choices(),
            # 短いシステムメッセージ
            system_message(OPTIMIZED_SYSTEM_MESSAGE),
            # キャッシュを有効にしたmultiple choice
            multiple_choice_with_cache(
                template=JSON_ONLY_TEMPLATE,
                cot=False,
                multiple_correct=False,
                cache=CachePolicy(expiry=None)
            )
        ),
        scorer=taxon_partial_scorer(),
    )
