"""Topic model of DHS-based abstracts for the Health Policy Open revision.

Fits an eight-topic latent Dirichlet allocation (LDA) model to the titles and
abstracts of the papers published 1984 to 2024 in the corrected corpus
(DHS_Final_Data_rebuild.csv, written by prisma_rebuild.R) and writes:

  topics.csv        row_id (0-based row of the corpus file), year, dominant
                    topic and the eight topic proportions for every paper
  topic_terms.csv   the 15 highest-weight terms of each topic

hpo_revision_analysis.R reads topics.csv and cross-tabulates topics by the
geography of the authors and of the data.

Usage:  python3 hpo_topics.py <corpus.csv> <output folder>
Requires: pandas, scikit-learn
"""
import io
import sys
import pathlib
import numpy as np
import pandas as pd
from sklearn.feature_extraction.text import CountVectorizer, ENGLISH_STOP_WORDS
from sklearn.decomposition import LatentDirichletAllocation

corpus = sys.argv[1] if len(sys.argv) > 1 else "prisma_rebuild_outputs/DHS_Final_Data_rebuild.csv"
out = pathlib.Path(sys.argv[2] if len(sys.argv) > 2 else "outputs")
out.mkdir(parents=True, exist_ok=True)

# Read the file line by line so that lines exported in Windows-1252 are repaired
# the same way as in the R scripts.
lines = []
for raw in open(corpus, "rb").read().split(b"\n"):
    try:
        lines.append(raw.decode("utf-8"))
    except UnicodeDecodeError:
        lines.append(raw.decode("cp1252", errors="replace"))
text = "\n".join(lines).lstrip("﻿")
d = pd.read_csv(io.StringIO(text), dtype=str, keep_default_na=False)
d["row_id"] = np.arange(len(d))
d["year"] = pd.to_numeric(d["PubYear"], errors="coerce")
d = d[(d["year"] >= 1984) & (d["year"] <= 2024)].copy()
d["doc"] = (d["ArticleTitle"] + ". " + d["Abstract"]).str.lower()

# Words that occur in almost every DHS abstract carry no topical information
extra = {
    "dhs", "demographic", "health", "survey", "surveys", "data", "study", "studies", "using", "used",
    "use", "results", "result", "conclusion", "conclusions", "methods", "method", "background",
    "objective", "objectives", "aim", "aims", "analysis", "analyses", "analysed", "analyzed", "based",
    "associated", "association", "associations", "factors", "factor", "significant", "significantly",
    "among", "country", "countries", "national", "nationally", "representative", "also", "however",
    "found", "findings", "showed", "shows", "may", "two", "three", "one", "years", "year", "per",
    "ci", "aor", "or", "odds", "ratio", "95", "regression", "logistic", "model", "models", "multilevel",
    "level", "levels", "high", "higher", "low", "lower", "likely", "increase", "increased", "compared",
    "including", "total", "sample", "respondents", "et", "al", "elsevier", "rights", "reserved",
    "copyright", "published", "ltd", "author", "authors", "licence", "license", "open", "access",
    "article", "distributed", "terms", "creative", "commons", "university", "press", "springer",
    "wiley", "bmc", "plos", "the", "nd", "th", "st", "within", "across", "well", "need", "needs",
    "important", "role", "status", "effect", "effects", "evidence", "show", "given",
}
# Country, demonym and region names are removed so that topics describe what is
# studied, not where (geography is analysed separately in the R script)
places = """afghanistan afghan albania angola armenia azerbaijan bangladesh bangladeshi benin bolivia
botswana brazil brazilian burkina faso burundi cambodia cambodian cameroon chad colombia colombian comoros
congo drc ivoire cote ivory dominican ecuador egypt egyptian salvador eritrea eswatini swaziland ethiopia
ethiopian gabon gambia gambian ghana ghanaian guatemala guinea guyana haiti haitian honduras india indian
indonesia indonesian jordan jordanian kazakhstan kenya kenyan kyrgyz lesotho liberia madagascar malawi
malawian maldives mali mauritania mexico mexican moldova morocco mozambique myanmar namibia nepal nepali
nepalese nicaragua niger nigeria nigerian pakistan pakistani papua paraguay peru peruvian philippines
filipino rwanda rwandan sao tome senegal sierra leone south africa african sudan sri lanka tajikistan
tanzania tanzanian thailand timor togo trinidad tunisia turkey turkish uganda ugandan ukraine uzbekistan
vietnam vietnamese yemen zambia zambian zimbabwe sub-saharan saharan ssa africa asia asian latin america
american caribbean east west eastern western southern northern central middle region regions regional
lmic lmics low-income middle-income income""".split()
stop = list(ENGLISH_STOP_WORDS.union(extra).union(places))
vec = CountVectorizer(stop_words=stop, token_pattern=r"(?u)\b[a-z][a-z\-]{2,}\b",
                      min_df=20, max_df=0.4, ngram_range=(1, 2), max_features=6000)
X = vec.fit_transform(d["doc"])
lda = LatentDirichletAllocation(n_components=8, learning_method="batch", max_iter=50,
                                random_state=2026, doc_topic_prior=0.1, topic_word_prior=0.01)
theta = lda.fit_transform(X)
terms = np.array(vec.get_feature_names_out())

top = []
for k, comp in enumerate(lda.components_):
    idx = comp.argsort()[::-1][:15]
    top.append({"topic": k + 1, "terms": "; ".join(terms[idx])})
pd.DataFrame(top).to_csv(out / "topic_terms.csv", index=False)

res = pd.DataFrame(theta, columns=[f"t{k + 1}" for k in range(theta.shape[1])])
res.insert(0, "dominant", theta.argmax(axis=1) + 1)
res.insert(0, "year", d["year"].astype(int).values)
res.insert(0, "row_id", d["row_id"].values)
res.insert(1, "title_start", d["ArticleTitle"].str[:60].values)
res.to_csv(out / "topics.csv", index=False)
print(f"{len(res)} documents, {X.shape[1]} terms; perplexity {lda.perplexity(X):.0f}")
for t in top:
    print(t["topic"], t["terms"])
