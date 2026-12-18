# %% [markdown]
# # Check LightGBM model files before sharing them
#
# For each model file (LightGBM text format) this checks:
#
# 1. **Encoding.** Coded variables (e.g. sex = 0/1) have the expected values in
#    the model metadata and in every split, and variables shared by several
#    models are encoded the same way.
# 2. **Predictions.** On a CSV of example rows, the model returns probabilities
#    with a plausible mean, and the predicted risk moves in the expected
#    direction (e.g. lower for women than for men).
# 3. **Disclosure.** Nothing in the file describes `min_cell` individuals or
#    fewer: node counts, node weights (hessian sums, which approximate node
#    sizes), the minimum and maximum of each variable in the training data
#    (each is one individual's value), category lists, file paths in the
#    parameters and pandas category levels.
#
# Optionally, it writes redacted copies: node counts rounded to tens (minimum
# 10), node weights and tree sizes removed, variable ranges replaced by `none`
# and file paths blanked. LightGBM does not use any of these to predict, and
# the copies are checked to give the same predictions.
#
# Run the cells in order from the repository root. Only the Python standard
# library is needed; predictions are computed directly from the trees (binary
# objective, no linear trees).
#
# Author: Adrian G. Zucco

# %% Settings
import csv
import glob
import math
import os
import re

model_files = sorted(glob.glob("final_models/*_trainedModel.txt"))
data_file = "predict_on_new_data/example_data.csv"  # None to skip the prediction checks

# Allowed values of coded variables
categories = {"sex": {0, 1}}
# Variables whose range is set by design rather than by individuals, e.g. {"score": (0, 10)}
ranges = {}
# Expected direction of the mean predicted risk: (variable, a, ">" or "<", b)
expectations = [("sex", 0, ">", 1)]
# Plausible mean predicted risk on the example data. A model that returns
# P(no event) instead of P(event) falls outside it.
mean_risk_range = (0.01, 0.25)

min_cell = 5          # counts of this many individuals or fewer fail
redact_dir = None     # e.g. "final_models/redacted" to write redacted copies

# %% Read model files
PATH_PARAMETERS = ("data", "valid", "input_model", "output_model", "output_result",
                   "forcedsplits_filename", "forcedbins_filename", "initscore_filename",
                   "valid_data_initscores", "convert_model", "save_binary")


class Model:
    """A LightGBM text model split into header, trees and footer."""

    def __init__(self, path):
        self.path = path
        self.name = os.path.basename(path)
        with open(path, newline="") as f:
            lines = f.read().replace("\r\n", "\n").split("\n")
        first_tree = next(i for i, l in enumerate(lines) if l.startswith("Tree="))
        end = lines.index("end of trees")
        self.header, self.footer, self.trees = lines[:first_tree], lines[end:], []
        for line in lines[first_tree:end]:
            if line.startswith("Tree="):
                self.trees.append({"_name": line, "_keys": []})
            elif "=" in line:
                key, value = line.split("=", 1)
                self.trees[-1][key] = value
                self.trees[-1]["_keys"].append(key)
        if any(t.get("is_linear", "0") != "0" for t in self.trees):
            raise ValueError(f"{path}: linear trees are not supported")
        self.info = dict(l.split("=", 1) for l in self.header if "=" in l)
        self.features = self.info["feature_names"].split()
        self.feature_infos = self.info["feature_infos"].split()
        self.parameters = dict(re.match(r"^\[(\w+): ?(.*)\]$", l).groups()
                               for l in self.footer if re.match(r"^\[(\w+): ?(.*)\]$", l))

    def values(self, key):
        """All values of one node attribute across trees."""
        return [float(v) for t in self.trees if key in t for v in t[key].split()]

    def is_categorical(self, feature):
        info = self.feature_infos[self.features.index(feature)]
        return not info.startswith("[") and info != "none"

    def write(self, path):
        out = list(self.header)
        for tree in self.trees:
            out += [tree["_name"]] + [f"{k}={tree[k]}" for k in tree["_keys"]] + [""]
        with open(path, "w", newline="\n") as f:
            f.write("\n".join(out + self.footer))


models = [Model(path) for path in model_files]
for m in models:
    print(f"{m.name}: {len(m.trees)} trees, {len(m.features)} variables, objective {m.info['objective']}")

# %% Predictions from the trees
def _prepare(tree):
    if int(tree["num_leaves"]) == 1:
        return {"single": True, "leaf_value": [float(tree["leaf_value"])]}
    t = {"single": False}
    for key, cast in (("split_feature", int), ("threshold", float), ("decision_type", int),
                      ("left_child", int), ("right_child", int), ("leaf_value", float)):
        t[key] = [cast(x) for x in tree[key].split()]
    if int(tree.get("num_cat", 0)) > 0:
        t["cat_boundaries"] = [int(x) for x in tree["cat_boundaries"].split()]
        t["cat_threshold"] = [int(x) for x in tree["cat_threshold"].split()]
    return t


def _leaf(t, x):
    """Follow one row down a tree, as LightGBM does, and return the leaf index."""
    node = 0
    while node >= 0:
        value, dtype = x[t["split_feature"][node]], t["decision_type"][node]
        if dtype & 1:  # categorical split: is the category in the left bitset?
            go_left = False
            if not math.isnan(value) and int(value) >= 0:
                c = int(t["threshold"][node])
                words = t["cat_threshold"][t["cat_boundaries"][c]:t["cat_boundaries"][c + 1]]
                i = int(value) // 32
                go_left = i < len(words) and bool((words[i] >> (int(value) % 32)) & 1)
        else:  # numerical split, with LightGBM's handling of missing values
            missing = (dtype >> 2) & 3
            if math.isnan(value) and missing != 2:
                value = 0.0
            if (missing == 1 and abs(value) <= 1e-35) or (missing == 2 and math.isnan(value)):
                go_left = bool(dtype & 2)
            else:
                go_left = value <= t["threshold"][node]
        node = t["left_child"][node] if go_left else t["right_child"][node]
    return ~node


def predict(model, rows):
    """Predicted probabilities for rows given as lists in the model's variable order."""
    trees = [_prepare(t) for t in model.trees]
    sigmoid = float(re.search(r"sigmoid:([\d.]+)", model.info["objective"]).group(1))
    out = []
    for x in rows:
        raw = sum(t["leaf_value"][0] if t["single"] else t["leaf_value"][_leaf(t, x)] for t in trees)
        if "average_output" in model.header:
            raw /= len(trees)
        out.append(1 / (1 + math.exp(-sigmoid * raw)))
    return out


def read_rows(path, model):
    with open(path, newline="") as f:
        data = list(csv.DictReader(f))
    missing = [v for v in model.features if v not in data[0]]
    if missing:
        raise ValueError(f"{model.name}: the data have no column for {', '.join(missing)}")
    return [[float(r[v]) if r[v] not in ("", "NA") else math.nan for v in model.features] for r in data]

# %% Checks
results = []  # (model, status, message)


def report(model, status, message):
    results.append((model, status, message))
    print(f"  [{status}] {message}")


def check_encoding(model):
    for feature, allowed in categories.items():
        if feature not in model.features:
            report(model.name, "WARN", f"{feature}: not in this model")
            continue
        j = model.features.index(feature)
        info = model.feature_infos[j]
        if model.is_categorical(feature):
            seen = {float(x) for x in info.split(":")} - {-1.0}
            in_splits = set()
            for t in model.trees:
                if int(t.get("num_cat", 0)) == 0:
                    continue
                bounds = [int(x) for x in t["cat_boundaries"].split()]
                words = [int(x) for x in t["cat_threshold"].split()]
                for f, d, c in zip(t["split_feature"].split(), t["decision_type"].split(), t["threshold"].split()):
                    if int(f) == j and int(d) & 1:
                        block = words[bounds[int(float(c))]:bounds[int(float(c)) + 1]]
                        in_splits |= {32 * w + b for w, word in enumerate(block) for b in range(32) if (word >> b) & 1}
            unexpected = (seen | in_splits) - allowed
            ok = not unexpected
            detail = f"categorical, categories {sorted(seen)}"
        else:
            thresholds = [float(thr) for t in model.trees if "split_feature" in t
                          for f, thr in zip(t["split_feature"].split(), t["threshold"].split()) if int(f) == j]
            outside = [x for x in thresholds if not min(allowed) < x < max(allowed)]
            if info != "none":
                lo, hi = (float(x) for x in info.strip("[]").split(":"))
                outside += [v for v in (lo, hi) if v not in allowed]
            ok = not outside
            detail = f"numeric, {len(thresholds)} splits" + (f", {len(outside)} values outside the expected ones" if outside else "")
        report(model.name, "PASS" if ok else "FAIL", f"{feature}: {detail}, expected {sorted(allowed)}")


def check_predictions(model, rows):
    preds = predict(model, rows)
    if not all(0 <= p <= 1 for p in preds):
        report(model.name, "FAIL", "predictions outside [0, 1]")
    mean = sum(preds) / len(preds)
    ok = mean_risk_range[0] <= mean <= mean_risk_range[1]
    report(model.name, "PASS" if ok else "FAIL",
           f"mean predicted probability {mean:.4f} (range {min(preds):.4f} to {max(preds):.4f}) "
           f"on {len(rows)} rows, expected between {mean_risk_range[0]} and {mean_risk_range[1]}")
    for feature, a, op, b in expectations:
        if feature not in model.features:
            report(model.name, "WARN", f"{feature}: not in this model, expectation skipped")
            continue
        j = model.features.index(feature)
        pa, pb = (sum(predict(model, [r[:j] + [v] + r[j + 1:] for r in rows])) / len(rows) for v in (a, b))
        ok = pa > pb if op == ">" else pa < pb
        report(model.name, "PASS" if ok else "FAIL",
               f"mean risk {pa:.4f} with {feature} = {a} and {pb:.4f} with {feature} = {b} (expected {a} {op} {b})")
    return preds


def check_disclosure(model):
    for key in ("leaf_count", "internal_count"):
        counts = model.values(key)
        small = sum(c <= min_cell for c in counts)
        report(model.name, "FAIL" if small else "PASS",
               f"{key}: {small} of {len(counts)} nodes with {min_cell} or fewer individuals"
               + (f" (smallest {min(counts):g})" if counts else ""))
    for key in ("leaf_weight", "internal_weight"):
        weights = model.values(key)
        if weights:
            report(model.name, "WARN", f"{key}: stored, approximates node sizes (smallest {min(weights):.3g})")
    for feature, info in zip(model.features, model.feature_infos):
        if info == "none" or feature in categories:
            continue
        if not info.startswith("["):
            report(model.name, "WARN", f"{feature}: category list {info} is stored")
            continue
        lo, hi = (float(x) for x in info.strip("[]").split(":"))
        if feature in ranges:
            ok = ranges[feature][0] <= lo and hi <= ranges[feature][1]
            report(model.name, "PASS" if ok else "FAIL", f"{feature}: range [{lo:g}:{hi:g}], declared {ranges[feature]}")
        else:
            report(model.name, "FAIL", f"{feature}: observed minimum and maximum [{lo:g}:{hi:g}] are stored")
    paths = {k: v for k, v in model.parameters.items() if k in PATH_PARAMETERS and v.strip()}
    if paths:
        report(model.name, "WARN", "file paths in parameters: " + ", ".join(f"{k}={v}" for k, v in paths.items()))
    pandas = next((l for l in model.footer if l.startswith("pandas_categorical:")), "")
    if pandas.split(":", 1)[-1].strip() not in ("", "null"):
        report(model.name, "WARN", "pandas category levels are stored")


def compare_models(models):
    common = set.intersection(*(set(m.features) for m in models))
    for m in models:
        extra = sorted(set(m.features) - common)
        if extra:
            report("all", "WARN", f"{m.name}: variables not in every model: {', '.join(extra)}")
    for feature in sorted(common):
        kinds = {m.name: "categorical" if m.is_categorical(feature) else "numeric" for m in models}
        if len(set(kinds.values())) > 1:
            report("all", "WARN", f"{feature}: " + ", ".join(f"{k} {v}" for k, v in kinds.items()))
    report("all", "INFO", f"{len(common)} variables shared by all {len(models)} models")

# %% Run the checks
predictions = {}
for m in models:
    print(f"\n{m.name}")
    check_encoding(m)
    if data_file:
        try:
            predictions[m.name] = check_predictions(m, read_rows(data_file, m))
        except ValueError as e:
            report(m.name, "FAIL", str(e))
    check_disclosure(m)

if len(models) > 1:
    print("\nAcross models")
    compare_models(models)

failed = [r for r in results if r[1] == "FAIL"]
print(f"\n{len(failed)} checks failed" if failed else "\nAll checks passed")

# %% Write redacted copies (optional)
def round_counts(values):
    return " ".join(str(max(10, int(round(float(c) / 10.0)) * 10)) for c in values.split())


def redact(model):
    """Remove disclosive parts in place. Predictions are unchanged."""
    infos = [i if (f in ranges or f in categories or not i.startswith("[")) else "none"
             for f, i in zip(model.features, model.feature_infos)]
    model.header = ["feature_infos=" + " ".join(infos) if l.startswith("feature_infos=") else l
                    for l in model.header if not l.startswith("tree_sizes=")]
    for tree in model.trees:
        for key in ("leaf_count", "internal_count"):
            if key in tree:
                tree[key] = round_counts(tree[key])
        for key in ("leaf_weight", "internal_weight"):
            if key in tree:
                del tree[key]
                tree["_keys"].remove(key)
    model.footer = [f"[{m.group(1)}: ]" if (m := re.match(r"^\[(\w+):", l)) and m.group(1) in PATH_PARAMETERS else l
                    for l in model.footer]


if redact_dir:
    os.makedirs(redact_dir, exist_ok=True)
    for m in models:
        out = os.path.join(redact_dir, m.name)
        redact(m)
        m.write(out)
        if m.name in predictions:
            same = predictions[m.name] == predict(Model(out), read_rows(data_file, m))
            print(f"{out}: {'identical' if same else 'DIFFERENT'} predictions")
        else:
            print(f"{out}: written")
    # Run the "Read model files" cell again with model_files pointing to redact_dir to check the copies
