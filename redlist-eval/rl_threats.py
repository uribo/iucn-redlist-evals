from inspect_ai import Task, task
from inspect_ai.scorer import Score, Scorer, scorer, Target, accuracy, stderr
from inspect_ai.solver import generate, system_message, TaskState
from inspect_ai.dataset import FieldSpec, csv_dataset
from pyprojroot import here

def normalize_threat(threat: str) -> str:
    """Normalize threat names to handle 'and' vs '&' variations"""
    return threat.replace(' & ', ' and ')

# 標準的な脅威カテゴリ（IUCN基準）
# ref) https://www.iucnredlist.org/resources/threat-classification-scheme
# Normalize categories to use 'and' consistently
THREAT_CATEGORIES = {
    normalize_threat(cat) for cat in [
        "Residential & commercial development",
        "Agriculture & aquaculture", 
        "Energy production & mining",
        "Transportation & service corridors",
        "Biological resource use",
        "Human intrusions & disturbance",
        "Natural system modifications",
        "Invasive & other problematic species, genes & diseases",
        "Pollution",
        "Geological events",
        "Climate change & severe weather",
        "Other options"
    ]
}

SYSTEM_MESSAGE_WITH_CATEGORIES = r"""
You are an expert on wildlife conservation and extinction risk assessment. Given a species name, identify the primary threats that contribute to its extinction risk.

Standard IUCN threat categories:
- Residential & commercial development
- Agriculture & aquaculture
- Energy production & mining
- Transportation & service corridors
- Biological resource use
- Human intrusions & disturbance
- Natural system modifications
- Invasive & other problematic species, genes & diseases
- Pollution
- Geological events
- Climate change & severe weather
- Other options

Output the threat categories as a semicolon-separated list.

Examples:
- Input: "*Salamandrella keyserlingii*" → Output: Residential & commercial development; Energy production & mining, Transportation & service corridors, Natural system modifications; Pollution
- Input: "*Gentiana pneumonanthe*" → Output: Agriculture & aquaculture; Natural system modifications; Pollution

Only output the threat category names, nothing else.
"""

SYSTEM_MESSAGE_NO_CATEGORIES = r"""
You are an expert on wildlife conservation and extinction risk assessment. Given a species name, identify the primary threats that contribute to its extinction risk.

Output the threat categories as a semicolon-separated list using standard IUCN threat classification terminology.

Examples:
- Input: "*Salamandrella keyserlingii*" → Output: Residential & commercial development; Energy production & mining, Transportation & service corridors, Natural system modifications; Pollution
- Input: "*Gentiana pneumonanthe*" → Output: Agriculture & aquaculture; Natural system modifications; Pollution

Only output the threat category names, nothing else.
"""

@scorer(metrics=[accuracy(), stderr()])
def threat_assessment_scorer() -> Scorer:
    """
    Custom scorer for threat assessment that handles threat category lists.
    """
    
    async def score(state: TaskState, target: Target) -> Score:
        completion = state.output.completion.strip()
        
        # Parse target threats (semicolon-separated) and normalize
        target_threats = [threat.strip() for threat in target.text.split(';')]
        target_threats_normalized = [normalize_threat(threat) for threat in target_threats]
        target_set = set(target_threats_normalized)
        
        # Parse predicted threats (semicolon-separated) and normalize
        predicted_threats = [threat.strip() for threat in completion.split(';') if threat.strip()]
        predicted_threats_normalized = [normalize_threat(threat) for threat in predicted_threats]
        predicted_set = set(predicted_threats_normalized)
        
        # Calculate overlap
        correct_threats = target_set.intersection(predicted_set)
        missing_threats = target_set - predicted_set
        extra_threats = predicted_set - target_set
        
        # Check for invalid threat categories
        invalid_threats = predicted_set - THREAT_CATEGORIES
        
        total_target = len(target_set)
        total_predicted = len(predicted_set)
        total_correct = len(correct_threats)
        
        # Scoring logic
        if total_correct == total_target and total_predicted == total_target and not invalid_threats:
            # Perfect match
            return Score(
                value="C",
                answer=completion,
                explanation="All threat categories correctly identified"
            )
        elif total_correct > 0:
            # Partial match
            accuracy_score = total_correct / total_target
            explanation_parts = []
            
            if correct_threats:
                explanation_parts.append(f"Correct: {sorted(correct_threats)}")
            if missing_threats:
                explanation_parts.append(f"Missing: {sorted(missing_threats)}")
            if extra_threats:
                explanation_parts.append(f"Extra: {sorted(extra_threats)}")
            if invalid_threats:
                explanation_parts.append(f"Invalid categories: {sorted(invalid_threats)}")
            
            explanation = f"Partial match ({total_correct}/{total_target} correct, {accuracy_score:.1%})\n" + "\n".join(explanation_parts)
            
            return Score(
                value="P",
                answer=completion,
                explanation=explanation
            )
        else:
            # No correct threats
            explanation_parts = ["No correct threat categories identified."]
            if invalid_threats:
                explanation_parts.append(f"Invalid categories: {sorted(invalid_threats)}")
            
            return Score(
                value="I",
                answer=completion,
                explanation="\n".join(explanation_parts)
            )
    
    return score

@scorer(metrics=[accuracy(), stderr()])
def threat_assessment_flexible_scorer() -> Scorer:
    """
    カテゴリ例示なしバージョン用の柔軟なスコアラー
    標準カテゴリとの完全一致を求めず、意味的に類似した表現も部分点として評価
    """
    
    async def score(state: TaskState, target: Target) -> Score:
        completion = state.output.completion.strip()
        
        # Parse target threats (semicolon-separated) and normalize
        target_threats = [threat.strip() for threat in target.text.split(';')]
        target_threats_normalized = [normalize_threat(threat) for threat in target_threats]
        target_set = set(target_threats_normalized)
        
        # Parse predicted threats (semicolon-separated) and normalize
        predicted_threats = [threat.strip() for threat in completion.split(';') if threat.strip()]
        predicted_threats_normalized = [normalize_threat(threat) for threat in predicted_threats]
        predicted_set = set(predicted_threats_normalized)
        
        # Exact matches (after normalization)
        exact_matches = target_set.intersection(predicted_set)
        
        # Partial matches (簡単なキーワードマッチング)
        partial_matches = set()
        for predicted in predicted_set:
            if predicted not in exact_matches:
                for target in target_set:
                    if target not in exact_matches:
                        # キーワードベースの部分マッチング
                        predicted_lower = predicted.lower()
                        target_lower = target.lower()
                        
                        # 主要キーワードの一致をチェック
                        if ('agriculture' in predicted_lower and 'agriculture' in target_lower) or \
                           ('pollution' in predicted_lower and 'pollution' in target_lower) or \
                           ('development' in predicted_lower and 'development' in target_lower) or \
                           ('mining' in predicted_lower and 'mining' in target_lower) or \
                           ('transportation' in predicted_lower and 'transportation' in target_lower) or \
                           ('invasive' in predicted_lower and 'invasive' in target_lower) or \
                           ('climate' in predicted_lower and 'climate' in target_lower):
                            partial_matches.add((predicted, target))
                            break
        
        total_target = len(target_set)
        total_correct = len(exact_matches)
        total_partial = len(partial_matches)
        
        # Calculate weighted score
        weighted_score = (total_correct + 0.5 * total_partial) / total_target
        
        if total_correct == total_target:
            # Perfect match
            return Score(
                value="C",
                answer=completion,
                explanation="All threat categories correctly identified"
            )
        elif weighted_score >= 0.5:
            # Partial match (including semantic matches)
            explanation_parts = []
            
            if exact_matches:
                explanation_parts.append(f"Exact matches: {sorted(exact_matches)}")
            if partial_matches:
                partial_details = [f"{pred} ≈ {targ}" for pred, targ in partial_matches]
                explanation_parts.append(f"Partial matches: {partial_details}")
            
            missing = target_set - exact_matches - {targ for _, targ in partial_matches}
            if missing:
                explanation_parts.append(f"Missing: {sorted(missing)}")
            
            explanation = f"Weighted score: {weighted_score:.1%}\n" + "\n".join(explanation_parts)
            
            return Score(
                value="P",
                answer=completion,
                explanation=explanation
            )
        else:
            # Low score
            return Score(
                value="I",
                answer=completion,
                explanation=f"Low match score: {weighted_score:.1%}. Expected: {sorted(target_threats)}, Got: {sorted(predicted_threats)}"
            )
    
    return score

redlist_threats = csv_dataset(
    str(here() / "data-raw/evals/threats.csv"),
    FieldSpec(
        input="input",
        target="target",
        metadata=["lang","name_type"],
        id="question_id"),
        shuffle=False,
)

@task
def redlist_threat_factors_with_categories():
    """脅威カテゴリを明示的に提示するバージョン"""
    return Task(
        dataset=redlist_threats,
        solver=[system_message(SYSTEM_MESSAGE_WITH_CATEGORIES), generate(cache=True)],
        scorer=threat_assessment_scorer(),
    )
