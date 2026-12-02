# Organ/site classification v3 (title/abstract only). Source after helpers' packages are loaded.
# These rules identify site-linked mentions, not confirmed primary tumor sites.
# Bare organ names and cancer/tumor/neoplasm without a site never assign a site.
site_organs <- c(
  "Lung cancer" = "lung|pulmonary|bronchial|bronchogenic",
  "Breast cancer" = "breast|mammary",
  "Prostate cancer" = "prostate|prostatic",
  "Pancreatic cancer" = "pancreas|pancreatic",
  "Colorectal cancer" = "colorectal|colon|colonic|rectal|rectum",
  "Thyroid cancer" = "thyroid",
  "Liver cancer" = "liver|hepatic",
  "Stomach cancer" = "stomach|gastric",
  "Esophageal cancer" = "esophagus|oesophagus|esophageal|oesophageal",
  "Kidney cancer" = "kidney|renal",
  "Bladder cancer" = "bladder|urinary bladder",
  "Ovarian cancer" = "ovary|ovarian",
  "Endometrial/uterine cancer" = "endometrium|endometrial|uterus|uterine",
  "Cervical cancer" = "cervix|cervix uteri|uterine cervix", # Not ambiguous cervical alone.
  "Oral cavity cancer" = "oral|oral cavity|mouth|tongue|gingival|buccal",
  "Pharyngeal cancer" = "pharynx|pharyngeal|oropharynx|oropharyngeal|nasopharynx|nasopharyngeal|hypopharynx|hypopharyngeal",
  "Laryngeal cancer" = "larynx|laryngeal",
  "Head and neck cancer" = "head and neck|head neck",
  "Brain/CNS cancer" = "brain|cerebral|central nervous system|spinal cord",
  "Skin cancer" = "skin|cutaneous",
  "Gallbladder cancer" = "gallbladder|gall bladder",
  "Bile duct cancer" = "bile duct|biliary tract",
  "Small intestine cancer" = "small intestine|small intestinal|small bowel|duodenal|duodenum|jejunal|jejunum|ileal|ileum",
  "Anal cancer" = "anal|anus",
  "Testicular cancer" = "testicular|testis|testes",
  "Penile cancer" = "penile|penis",
  "Vulvar cancer" = "vulvar|vulval|vulva",
  "Vaginal cancer" = "vaginal|vagina",
  "Adrenal cancer" = "adrenal|adrenocortical",
  "Bone cancer" = "bone|osseous",
  "Soft tissue cancer" = "soft tissue"
)

# Explicit modifiers only: do not allow arbitrary intervening words, which could
# bridge unrelated organ and cancer statements. Normalize hyphens first.
modifiers <- paste0("(?:(?:ductal|lobular|invasive|infiltrating|medullary|papillary|follicular|",
 "anaplastic|epithelial|serous|mucinous|endometrioid|clear cell|renal cell|",
 "squamous cell|small cell|non small cell|neuroendocrine|primary|malignant|",
 "advanced|metastatic|benign|solid|sporadic|familial) ){0,4}")
lesion <- "(?:cancers?|carcinomas?|adenocarcinomas?|neoplasms?|neoplasia|malignanc(?:y|ies)|tumou?rs?|sarcomas?|melanomas?|lymphomas?|gliomas?|glioblastomas?)"
site_patterns <- purrr::map_chr(site_organs, function(organ) {
  # Forward: pancreatic ductal adenocarcinoma. Reverse: cancer of the breast.
  paste0("\\b(?:(?:", organ, ") ", modifiers, lesion,
         "|", lesion, " (?:of|in) (?:the )?(?:", organ, "))\\b")
})
# Unambiguous site-linked named expressions. Ambiguous abbreviations are excluded.
site_aliases <- c(
  "Kidney cancer" = "\\brenal cell carcinomas?\\b",
  "Liver cancer" = "\\bhepatocellular carcinomas?\\b",
  "Bile duct cancer" = "\\bcholangiocarcinomas?\\b",
  "Cervical cancer" = "\\bcervical (?:cancers?|carcinomas?|neoplasms?|malignanc(?:y|ies))\\b",
  "Adrenal cancer" = "\\badrenocortical carcinomas?\\b",
  "Bone cancer" = "\\bosteosarcomas?\\b"
)
# This separate descriptive field prevents assigning histology to an organ.
histology_patterns <- c(
 "Melanoma"="\\bmelanomas?\\b", "Lymphoma"="\\blymphomas?\\b",
 "Leukemia"="\\bleuk(?:e|ae)mias?\\b", "Myeloma"="\\bmyelomas?\\b",
 "Sarcoma"="\\bsarcomas?\\b", "Glioma"="\\bgliomas?\\b",
 "Glioblastoma"="\\bglioblastomas?\\b", "Neuroendocrine tumor"="\\bneuroendocrine tumou?rs?\\b"
)
normalize_cancer_text <- function(text) {
  text <- tolower(text)
  text <- stringr::str_replace_all(text, "[‐‑–—-]", " ")
  stringr::str_squish(text)
}

# Return both multi-label sites and one auditable row for each matched expression.
# No substring is matched across title/abstract boundaries.
classify_cancer_sites <- function(title, abstract, mesh = character()) {
  # mesh is accepted for backward compatibility but intentionally ignored.
  empty <- tibble::tibble(cancer_site=character(), source=character(), matched_text=character())
  patterns <- c(site_patterns, site_aliases)
  organ_union <- paste0("(?:", paste(unname(site_organs),collapse="|"), ")")
  separator <- "(?:, (?:and |or )?| and | or )"
  list_pattern <- paste0("\\b", organ_union, "(?:",separator,organ_union,"){1,5} ",lesion,"\\b")
  rows <- purrr::imap(list(title=title, abstract=abstract), function(text, field) {
    if (is.na(text) || !nzchar(text)) return(empty)
    clean <- normalize_cancer_text(text)
    direct <- purrr::imap(patterns, function(pattern, label) {
      hits <- unique(stringr::str_extract_all(clean, pattern)[[1]])
      if (!length(hits)) return(NULL)
      tibble::tibble(cancer_site=rep(label,length(hits)), source=rep(field,length(hits)), matched_text=hits)
    }) |> purrr::list_rbind()
    enumerations <- unique(stringr::str_extract_all(clean,list_pattern)[[1]])
    listed <- purrr::map(enumerations,function(phrase) {
      labels <- names(site_organs)[purrr::map_lgl(site_organs, ~ stringr::str_detect(phrase,paste0("\\b(?:",.x,")\\b")))]
      tibble::tibble(cancer_site=labels,source=rep(field,length(labels)),matched_text=rep(phrase,length(labels)))
    }) |> purrr::list_rbind()
    dplyr::bind_rows(empty,direct,listed)
  }) |> purrr::list_rbind()
  rows <- dplyr::distinct(rows)
  # A broad head/neck label is suppressed when a specific subsite is available.
  if (any(rows$cancer_site %in% c("Oral cavity cancer","Pharyngeal cancer","Laryngeal cancer"))) {
    rows <- dplyr::filter(rows, cancer_site != "Head and neck cancer")
  }
  combined <- normalize_cancer_text(paste(na.omit(c(title,abstract)),collapse=". "))
  histology <- names(histology_patterns)[purrr::map_lgl(histology_patterns, ~ stringr::str_detect(combined,.x))]
  # Overall wording is a separate flag, NEVER a replacement cancer-site category.
  overall <- stringr::str_detect(combined,
    "\\b(?:overall cancer|all cancers|all cancer types|any cancer|any malignancy|all malignancies|pan cancer)\\b")
  sites <- unique(rows$cancer_site)
  status <- if(length(sites)) "Site identified" else if(is.na(abstract) || !nzchar(abstract)) {
    "No site identified; abstract unavailable"
  } else if(length(histology)) "Histology mentioned; no site identified" else if(overall) {
    "Overall-cancer wording; no site identified"
  } else "Unclassified; no site matched"
  list(sites=sites, evidence=rows, status=status, histology=histology, overall=overall)
}
