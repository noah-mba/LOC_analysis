#!/usr/bin/env python3
from pathlib import Path
import re
import pandas as pd
import matplotlib.pyplot as plt
import seaborn as sns

def _detect_project_root() -> Path:
    candidates = []
    try:
        candidates.append(Path(__file__).resolve().parents[3])
    except NameError:
        pass

    cwd = Path.cwd().resolve()
    candidates.extend([cwd, *cwd.parents])
    for candidate in candidates:
        if (candidate / "data" / "raw").exists():
            return candidate
    raise RuntimeError("Could not detect project root containing data/raw.")


PROJECT_ROOT = _detect_project_root()
RAW_DATA_DIR = PROJECT_ROOT / "data" / "raw"
FIGURES_DIR = PROJECT_ROOT / "figures"
TARGET_TYPES = {"action", "color"}
SUBJECT_PATTERN = re.compile(r"^s\d+$", re.IGNORECASE)


def discover_encoding_files(raw_dir: Path) -> list[tuple[str, Path]]:
    files = []
    for subject_dir in sorted(raw_dir.iterdir()):
        if not subject_dir.is_dir() or not SUBJECT_PATTERN.match(subject_dir.name):
            continue
        
        encoding_dir = subject_dir / "loc_label-encoding"
        xlsx_files = sorted(
            p for p in encoding_dir.glob("*.xlsx") if not p.name.startswith("~$")
        )
        if xlsx_files:
            files.append((subject_dir.name, xlsx_files[-1]))
    
    return files


def compute_accuracy_table(file_map: list[tuple[str, Path]]) -> pd.DataFrame:
    rows = []
    for subject, file_path in file_map:
        df = pd.read_excel(file_path)
        df["question_type_raw"] = df["question_type_raw"].astype(str).str.strip().str.lower()
        df["target_resp.corr_raw"] = pd.to_numeric(df["target_resp.corr_raw"], errors="coerce")
        df["direction"] = pd.to_numeric(df["direction"], errors="coerce")
        
        grouped = df[df["question_type_raw"].isin(TARGET_TYPES)].groupby("question_type_raw")["target_resp.corr_raw"].mean()
        
        rows.append({
            "participant": subject,
            "action_mean_accuracy": grouped.get("action"),
            "color_mean_accuracy": grouped.get("color"),
            "overall_mean_accuracy": grouped.mean(),
        })
        
    
    return pd.DataFrame(rows).sort_values("participant").reset_index(drop=True)


# Interactive execution
encoding_files = discover_encoding_files(RAW_DATA_DIR)
summary = compute_accuracy_table(encoding_files)
print(summary)

# Plot results as bar chart with error bars and save under figures/
plt.figure(figsize=(10, 6))
melted = summary.melt(id_vars="participant", value_vars=["action_mean_accuracy", "color_mean_accuracy"], var_name="question_type", value_name="mean_accuracy")
sns.barplot(data=melted, x="question_type", y="mean_accuracy", errorbar="sd")
plt.title("Mean Accuracy by Question Type")
plt.ylabel("Mean Accuracy")
plt.xlabel("Question Type")
plt.ylim(0, 1)
plt.tight_layout()
FIGURES_DIR.mkdir(parents=True, exist_ok=True)
figure_path = FIGURES_DIR / "encoding_accuracy_barplot.png"
plt.savefig(figure_path, dpi=300)
print(f"\nSaved figure to: {figure_path}")
plt.show()
