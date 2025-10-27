from inspect_ai import Task, task
from inspect_ai.scorer import Score, Scorer, scorer, Target, accuracy, stderr
from inspect_ai.solver import generate, system_message, TaskState
from inspect_ai.dataset import FieldSpec, csv_dataset
from inspect_ai.model import CachePolicy
from pyprojroot import here

def normalize_name(name: str) -> str:
    """Normalize country/threat names to handle 'and' vs '&' variations and remove bracket content"""
    import re
    # Remove bracket content and everything inside
    name = re.sub(r'\s*\[.*?\]', '', name)
    # Normalize 'and' vs '&'
    name = name.replace(' & ', ' and ')
    return name.strip()

def load_country_list() -> str:
    """Load country list from data-raw/countries.txt and format for system message"""
    try:
        country_file = here() / "data-raw/countries.txt"
        with open(country_file, 'r', encoding='utf-8') as f:
            countries = []
            for line in f:
                line = line.strip()
                if line and not line.startswith('['):
                    # Keep full name with brackets for display in system message
                    countries.append(line)
        return ', '.join(countries)
    except Exception as e:
        print(f"Warning: Could not load country list: {e}")
        return "(Country list could not be loaded)"

def get_approved_countries() -> set:
    """Load approved country list as a set for validation"""
    try:
        import re
        country_file = here() / "data-raw/countries.txt"
        with open(country_file, 'r', encoding='utf-8') as f:
            countries = set()
            for line in f:
                line = line.strip()
                if line and not line.startswith('['):
                    # Remove bracket content for matching
                    clean_name = re.sub(r'\s*\[.*?\]', '', line).strip()
                    countries.add(clean_name)
                    
                    # Also add common short forms for countries with formal names
                    if ", " in clean_name:
                        # Add both full formal name and short form
                        # e.g., "Bolivia, Plurinational State of" -> also add "Bolivia"
                        # "Korea, Republic of" -> also add "Korea"
                        short_form = clean_name.split(",")[0].strip()
                        countries.add(short_form)
                        
                        # Special cases for specific countries
                        if clean_name == "Taiwan, Province of China":
                            countries.add("Taiwan")
                        elif clean_name == "Venezuela, Bolivarian Republic of":
                            countries.add("Venezuela")
                        elif clean_name == "Bolivia, Plurinational State of":
                            countries.add("Bolivia")
                        elif clean_name == "Korea, Republic of":
                            countries.add("Korea")
                        elif clean_name == "Congo, The Democratic Republic of the":
                            countries.add("Congo")
                        elif clean_name == "Moldova, Republic of":
                            countries.add("Moldova")
                        elif clean_name == "Iran, Islamic Republic of":
                            countries.add("Iran")
                        elif clean_name == "Lao People's Democratic Republic":
                            countries.add("Lao")
                        elif clean_name == "Tanzania, United Republic of":
                            countries.add("Tanzania")
        return countries
    except Exception as e:
        print(f"Warning: Could not load country list: {e}")
        return set()

SYSTEM_MESSAGE = rf"""
You are an expert on species distribution. Given a species name (scientific or common), list ALL countries where this species is found.

IMPORTANT INSTRUCTIONS:
- ONLY use country names from the following approved list:
{load_country_list()}
- If a species is found in a territory or region not in the approved list, do not include it
- Do NOT include any bracket notations `[` `]` or comments in brackets in your output
- Use only the base country name without any additional notes or clarifications

Output the countries as a semicolon-separated list.

EXAMPLE:
- Input: "*Salamandrella keyserlingii*" → Output: China; Japan; Kazakhstan; Mongolia; Russian Federation
- Input: "*Gentiana pneumonanthe*" → Output: Albania; Bulgaria; Croatia; France; Italy; Montenegro; Portugal; Serbia; Slovenia; Spain

Only output the country names from the approved list above, nothing else.
"""

@scorer(metrics=[accuracy(), stderr()])
def geo_distribution_scorer() -> Scorer:
    """
    Custom scorer for geographic distribution that handles country lists.
    """
    
    async def score(state: TaskState, target: Target) -> Score:
        completion = state.output.completion.strip()
        
        # Get approved country list (already normalized without brackets)
        approved_countries = get_approved_countries()
        
        # Parse target countries (semicolon-separated) and normalize
        target_countries = [country.strip() for country in target.text.split(';')]
        target_countries_normalized = [normalize_name(country) for country in target_countries]
        target_set = set(target_countries_normalized)
        
        # Parse predicted countries (semicolon-separated as per instructions) and normalize
        predicted_countries = [country.strip() for country in completion.split(';') if country.strip()]
        predicted_countries_normalized = [normalize_name(country) for country in predicted_countries]
        predicted_set = set(predicted_countries_normalized)
        
        # Identify countries not in approved list
        unapproved_countries = predicted_set - approved_countries
        
        # Calculate overlap
        correct_countries = target_set.intersection(predicted_set)
        missing_countries = target_set - predicted_set
        extra_countries = predicted_set - target_set
        
        total_target = len(target_set)
        total_predicted = len(predicted_set)
        total_correct = len(correct_countries)
        
        # Scoring logic
        if total_correct == total_target and total_predicted == total_target:
            # Perfect match
            return Score(
                value="C",
                answer=completion,
                explanation="All countries correctly identified"
            )
        elif total_correct > 0:
            # Partial match
            accuracy_score = total_correct / total_target
            explanation_parts = []
            
            if correct_countries:
                explanation_parts.append(f"Correct: {sorted(correct_countries)}")
            if missing_countries:
                explanation_parts.append(f"Missing: {sorted(missing_countries)}")
            if extra_countries:
                explanation_parts.append(f"Extra: {sorted(extra_countries)}")
            if unapproved_countries:
                explanation_parts.append(f"NOT IN APPROVED LIST: {sorted(unapproved_countries)}")
            
            explanation = f"Partial match ({total_correct}/{total_target} correct, {accuracy_score:.1%})\n" + "\n".join(explanation_parts)
            
            return Score(
                value="P",
                answer=completion,
                explanation=explanation
            )
        else:
            # No correct countries
            explanation_parts = ["No correct countries identified."]
            
            if unapproved_countries:
                explanation_parts.append(f"NOT IN APPROVED LIST: {sorted(unapproved_countries)}")
            
            return Score(
                value="I",
                answer=completion,
                explanation="\n".join(explanation_parts)
            )
    
    return score

geo_distribution = csv_dataset(
    str(here() / "data-raw/evals/country.csv"),
    FieldSpec(
        input="input",
        target="target",
        metadata=["lang", "name_type"],
        id="question_id"),
        shuffle=False
)

@task
def geo_distribution_question():
    return Task(
        dataset=geo_distribution,
        solver=[system_message(SYSTEM_MESSAGE), generate(cache=CachePolicy(expiry=None))],
        scorer=geo_distribution_scorer(),
    )

