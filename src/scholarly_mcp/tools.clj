(ns scholarly-mcp.tools
  "Exposed MCP tool implementation handlers for the scholarly server."
  (:require
    [clojure.string :as string]
    [clojure.tools.logging :as log]
    [plumcp.core.api.entity-support :as es]
    [plumcp.core.api.entity-gen :as eg]
    [plumcp.core.api.mcp-runtime :as mr]
    [plumcp.core.api.mcp-server :as ms]
    [plumcp.core.deps.runtime :as rt]
    [scholarly-mcp.api :as api]
    [scholarly-mcp.llm-api :as llm])
  (:import
    (java.io
      IOException
      StringReader)
    (java.net
      ConnectException
      SocketTimeoutException
      UnknownHostException)
    (org.apache.lucene.analysis.standard
      StandardAnalyzer)
    (org.apache.lucene.analysis.tokenattributes
      CharTermAttribute)))


;; ==========================================
;; Utility Functions for Validation, SOT & Formatting
;; ==========================================

(defn clean-doi
  "Canonicalize DOI strings for consistent lookup and deduplication."
  [doi]
  (when doi
    (-> (string/lower-case doi)
        (string/replace #"https?://(dx\.)?doi\.org/" "")
        (string/trim))))


(defn valid-doi?
  "Return true if the input normalizes to a valid DOI syntax (10.<4-9 digits>/<suffix>)."
  [doi]
  (let [cleaned (clean-doi doi)]
    (boolean (and cleaned (re-matches #"^10\.\d{4,9}/[^\s]+$" cleaned)))))


(defn valid-semantic-scholar-id?
  "Return true if the input matches a Semantic Scholar paper ID format (40-char SHA or typed prefix)."
  [id]
  (let [trimmed (some-> id string/trim)]
    (boolean
      (and (not (string/blank? trimmed))
           (or (re-matches #"^[0-9a-fA-F]{40}$" trimmed)
               (re-matches #"^(?i)(?:CorpusId:\d+|arXiv:[^\s]+|PMID:\d+|PMCID:PMC\d+|ACL:[^\s]+|MAG:\d+|URL:https?://\S+)$" trimmed))))))


(defn- parse-and-validate-dois
  "Split comma-separated DOIs and partition them into :valid and :invalid sequences."
  [dois]
  (let [items (->> (string/split (or dois "") #",")
                   (map string/trim)
                   (remove string/blank?))]
    {:valid (filterv valid-doi? items)
     :invalid (vec (remove valid-doi? items))}))


(defn- invalid-doi-error
  "Build a standardized MCP error result for an invalid DOI string."
  [doi]
  (es/make-text-tool-result-error
    (str "Invalid DOI format: '" doi "'. Expected format like '10.1038/nature12373'.")))


(defn clean-title
  "Normalize title strings by converting to lower case and removing non-alphanumeric chars."
  [title]
  (when title
    (-> (string/lower-case title)
        (string/replace #"[^a-z0-9]" "")
        (string/trim))))


(defn- exception-message
  "Return a human-readable message with failure context (HTTP status, network timeout, PDF error),
  unwrapping nested causes such as ExecutionException from futures."
  [e]
  (let [root (loop [x e]
               (if-let [cause (.getCause x)]
                 (recur cause)
                 x))
        msg (or (.getMessage root) (str root))
        data (ex-data root)
        status (:status data)]
    (cond
      (= 429 status)
      (str "Rate limit exceeded (HTTP 429) — please retry shortly (" msg ")")

      (= 404 status)
      (str "Resource not found (HTTP 404): " msg)

      (#{401 403} status)
      (str "Authentication/authorization error (HTTP " status "): " msg)

      (and (number? status) (>= status 500))
      (str "Upstream API service error (HTTP " status "): " msg)

      (#{:pdf-encrypted :pdf-corrupt :pdf-empty :pdf-error} (:type data))
      msg

      (instance? SocketTimeoutException root)
      (str "Network timeout while contacting external service: " msg)

      (or (instance? UnknownHostException root)
          (instance? ConnectException root))
      (str "Network connection error (" (.getSimpleName (class root)) "): " msg)

      (instance? IOException root)
      (str "I/O error (" (.getSimpleName (class root)) "): " msg)

      (instance? clojure.lang.ExceptionInfo root)
      msg

      :else
      (str msg " [" (.getSimpleName (class root)) "]"))))


(defn- paper-year
  "Coerce a paper's :year field (integer or string, depending on source) to an integer, or nil if absent."
  [paper]
  (api/parse-year (:year paper)))


(defn- within-year-range?
  "True if the paper's year falls within [from to]; either bound may be nil.
  When a bound is specified, papers without a parseable year are excluded."
  [paper from to]
  (if (or from to)
    (let [y (paper-year paper)]
      (and y
           (or (nil? from) (>= y from))
           (or (nil? to)   (<= y to))))
    true))


(defn- open-access?
  "True if the paper is flagged as open access or carries an OA download URL."
  [paper]
  (boolean (or (:is-oa paper) (:oa-url paper))))


(def source-of-truth-hierarchy
  "Global Source of Truth (SOT) priority order per metadata field when aggregating multiple APIs."
  {:doi ["Crossref" "OpenAlex" "Springer Nature" "Semantic Scholar" "PubMed" "arXiv"]
   :title ["Crossref" "OpenAlex" "Semantic Scholar" "Springer Nature" "PubMed" "arXiv"]
   :year ["Crossref" "OpenAlex" "PubMed" "Springer Nature" "Semantic Scholar" "arXiv"]
   :authors ["Semantic Scholar" "OpenAlex" "Crossref" "Springer Nature" "PubMed" "arXiv"]
   :venue ["Crossref" "OpenAlex" "Springer Nature" "Semantic Scholar" "PubMed" "arXiv"]
   :abstract ["Semantic Scholar" "OpenAlex" "Springer Nature" "arXiv" "Crossref" "PubMed"]
   :citation-count ["OpenAlex" "Semantic Scholar" "Crossref" "Springer Nature" "PubMed" "arXiv"]
   :is-oa ["OpenAlex" "arXiv" "Springer Nature" "Semantic Scholar" "Crossref" "PubMed"]
   :oa-url ["OpenAlex" "arXiv" "Springer Nature" "Semantic Scholar" "Crossref" "PubMed"]
   :url ["OpenAlex" "Semantic Scholar" "arXiv" "PubMed" "Crossref" "Springer Nature"]})


(defn- present-field?
  "True if a paper field value is meaningfully populated."
  [field v]
  (case field
    :authors (boolean (seq (filter identity v)))
    :year (some? v)
    :citation-count (some? v)
    :is-oa (boolean v)
    (and (some? v) (not (string/blank? (str v))))))


(defn- source-rank
  "Return the 0-based priority index of source for field in source-of-truth-hierarchy."
  [field source]
  (let [order (get source-of-truth-hierarchy field [])
        idx (.indexOf ^java.util.List order source)]
    (if (neg? idx) Integer/MAX_VALUE idx)))


(defn- merge-papers-with-sot
  "Merge duplicate paper maps into one authoritative record according to source-of-truth-hierarchy,
  recording :sources and per-field provenance in :field-sources."
  [matches]
  (if (= 1 (count matches))
    (let [p (first matches)]
      (cond-> p
        (:source p) (assoc :sources [(:source p)])))
    (let [base (first matches)
          sources (->> matches (keep :source) distinct vec)
          sot-fields [:id :doi :title :year :authors :venue :abstract :is-oa :oa-url :url]
          chosen (reduce (fn [{:keys [paper field-sources]} field]
                           (let [candidates (filter #(present-field? field (get % field)) matches)]
                             (if (seq candidates)
                               (let [best (first (sort-by #(source-rank field (:source %)) candidates))]
                                 {:paper (assoc paper field (get best field))
                                  :field-sources (cond-> field-sources
                                                   (:source best) (assoc field (:source best)))})
                               {:paper paper :field-sources field-sources})))
                         {:paper base :field-sources {}}
                         sot-fields)
          cite-candidates (filter #(some? (:citation-count %)) matches)
          best-cite (when (seq cite-candidates)
                      (first (sort-by (fn [p] [(- (long (:citation-count p)))
                                               (source-rank :citation-count (:source p))])
                                      cite-candidates)))]
      (cond-> (:paper chosen)
        best-cite (assoc :citation-count (:citation-count best-cite))
        (and best-cite (:source best-cite)) (assoc-in [:field-sources :citation-count] (:source best-cite))
        (seq sources) (assoc :sources sources :source (string/join ", " sources))
        (seq (:field-sources chosen)) (assoc :field-sources (:field-sources chosen))))))


(defn deduplicate-papers
  "Deduplicate a collection of paper maps by clean DOI first, then by clean title,
  resolving conflicting metadata via source-of-truth-hierarchy."
  [papers]
  (let [before-cnt (count papers)
        by-doi (group-by #(clean-doi (:doi %)) (filter :doi papers))
        no-doi (filter #(nil? (:doi %)) papers)
        merged-doi (map (fn [[_ matches]] (merge-papers-with-sot matches)) by-doi)
        all-candidates (concat merged-doi no-doi)
        by-title (group-by #(clean-title (:title %)) all-candidates)
        results (map (fn [[_ matches]] (merge-papers-with-sot matches)) by-title)]
    (log/info "Deduplication: reduced paper list size from" before-cnt "to" (count results))
    results))


(defn format-paper-markdown
  "Format a single paper's metadata into a standard Markdown item."
  [paper]
  (let [cleaned-doi (clean-doi (:doi paper))
        authors (filterv identity (:authors paper))]
    (str "### " (or (:title paper) "(Unknown title)") "\n"
         (when (seq authors)
           (str "* **Authors:** " (string/join ", " authors) "\n"))
         "* **Year:** " (or (:year paper) "?")
         " | **Venue:** " (or (:venue paper) "Unknown") "\n"
         (when-let [citation-count (:citation-count paper)]
           (str "* **Citations:** " citation-count "\n"))
         (when cleaned-doi (str "* **DOI:** [" cleaned-doi "](https://doi.org/" cleaned-doi ")\n"))
         (when (:is-oa paper) (str "* **Open Access:** [Yes](" (or (:oa-url paper) (:url paper)) ")\n"))
         (when (:abstract paper) (str "* **Abstract:** " (:abstract paper) "\n"))
         "\n---\n")))


;; ==========================================
;; MCP Tool: search_papers
;; ==========================================

(defn ^{:mcp-name "search_papers" :mcp-type :tool} search-papers
  "Search papers by topic across multiple academic indexes (OpenAlex, Semantic Scholar, arXiv, PubMed)."
  [{:keys [^{:doc "Search query / topic" :type "string"} query
          ^{:doc "Only include papers published in this year or later (e.g. 2023)" :type "integer"} year-from
          ^{:doc "Only include papers published in this year or earlier (e.g. 2024)" :type "integer"} year-to
          ^{:doc "If true, only return open-access papers" :type "boolean"} oa-only
          ^{:doc "Maximum number of results to return (default 15)" :type "integer"} limit]}]
  (try
    (log/info "Calling search_papers tool for query:" query)
    (if (string/blank? query)
      (do
        (log/warn "search_papers tool received empty query")
        (eg/make-call-tool-result [(eg/make-text-content "Query cannot be empty.")]))
      (let [page-size (or limit 15)
            search-fns [api/search-openalex api/search-semantic-scholar api/search-arxiv
                        api/search-pubmed api/search-crossref api/search-springer]
            futures (mapv #(future (% query page-size)) search-fns)
            all-results (try
                          (vec (apply concat (map deref futures)))
                          (finally
                            (doseq [f futures]
                              (when-not (future-done? f)
                                (future-cancel f)))))
            filtered (->> all-results
                          (filter #(within-year-range? % year-from year-to))
                          (filter #(if oa-only (open-access? %) true)))
            deduped (deduplicate-papers filtered)
            sorted (sort-by #(or (:citation-count %) 0) > deduped)
            report-items (map format-paper-markdown (take page-size sorted))
            report (str "# Search Results for: " query "\n\n"
                        (if (empty? report-items)
                          "No results found."
                          (string/join "\n" report-items)))]
        (log/info "search_papers completed successfully, returning" (count report-items) "items")
        (eg/make-call-tool-result [(eg/make-text-content report)])))
    (catch Exception e
      (log/error e "Error in search-papers tool")
      (es/make-text-tool-result-error (str "Error searching papers: " (exception-message e))))))


;; ==========================================
;; MCP Tool: get_citations
;; ==========================================

(defn ^{:mcp-name "get_citations" :mcp-type :tool} get-citations
  "Find papers citing a specific DOI."
  [{:keys [^{:doc "The DOI of the paper" :type "string"} doi]}]
  (try
    (log/info "Calling get_citations tool for DOI:" doi)
    (cond
      (string/blank? doi)
      (do
        (log/warn "get_citations tool received empty DOI")
        (eg/make-call-tool-result [(eg/make-text-content "DOI cannot be empty.")]))

      (not (valid-doi? doi))
      (do
        (log/warn "get_citations tool received invalid DOI:" doi)
        (invalid-doi-error doi))

      :else
      (let [clean (clean-doi doi)
            oa-citing (api/fetch-openalex-citations clean 10)
            sorted-citing (sort-by #(or (:citation-count %) 0) > oa-citing)
            report-items (map format-paper-markdown (take 15 sorted-citing))
            report (str "# Papers citing DOI: " doi "\n\n"
                        (if (empty? report-items)
                          "No citing papers found in OpenAlex index."
                          (string/join "\n" report-items)))]
        (log/info "get_citations completed successfully, returning" (count report-items) "citations")
        (eg/make-call-tool-result [(eg/make-text-content report)])))
    (catch Exception e
      (log/error e "Error in get-citations tool")
      (es/make-text-tool-result-error (str "Error fetching citations: " (exception-message e))))))


;; ==========================================
;; MCP Tool: get_references
;; ==========================================

(defn ^{:mcp-name "get_references" :mcp-type :tool} get-references
  "Find foundational papers referenced (cited) by a specific DOI."
  [{:keys [^{:doc "The DOI of the paper" :type "string"} doi
           ^{:doc "Maximum number of references to return (default 15, max 50)" :type "integer"} limit]}]
  (try
    (log/info "Calling get_references tool for DOI:" doi)
    (cond
      (string/blank? doi)
      (do
        (log/warn "get_references tool received empty DOI")
        (eg/make-call-tool-result [(eg/make-text-content "DOI cannot be empty.")]))

      (not (valid-doi? doi))
      (do
        (log/warn "get_references tool received invalid DOI:" doi)
        (invalid-doi-error doi))

      :else
      (let [max-refs (min (max 1 (or limit 15)) 50)
            refs (api/fetch-openalex-references doi max-refs)
            sorted-refs (sort-by #(or (:citation-count %) 0) > refs)
            report-items (map format-paper-markdown (take max-refs sorted-refs))
            report (str "# References cited by DOI: " doi "\n\n"
                        (if (empty? report-items)
                          "No referenced papers found in OpenAlex index."
                          (string/join "\n" report-items)))]
        (log/info "get_references completed successfully, returning" (count report-items) "references")
        (eg/make-call-tool-result [(eg/make-text-content report)])))
    (catch Exception e
      (log/error e "Error in get-references tool")
      (es/make-text-tool-result-error (str "Error fetching references: " (exception-message e))))))


;; ==========================================
;; MCP Tool: search_author
;; ==========================================

(defn- format-author-summary-line
  "Format a brief single-line summary for a candidate OpenAlex author."
  [author]
  (let [aff (first (:affiliations author))
        short-id (last (string/split (str (:id author)) #"/"))]
    (str "* **" (or (:name author) "Unknown") "**"
         (when aff (str " (" aff ")"))
         " — " (or (:cited-by-count author) 0) " citations"
         (when short-id (str " | ID: `" short-id "`")))))


(defn ^{:mcp-name "search_author" :mcp-type :tool} search-author
  "Look up an academic author's profile, metrics, and top-cited works via OpenAlex."
  [{:keys [^{:doc "Author name, ORCID (e.g. 0000-0002-1825-0097), or OpenAlex author ID (e.g. A5023888391)" :type "string"} query
           ^{:doc "Maximum number of top works to return (default 10, max 25)" :type "integer"} limit]}]
  (try
    (log/info "Calling search_author tool for query:" query)
    (if (string/blank? query)
      (do
        (log/warn "search_author tool received empty query")
        (eg/make-call-tool-result [(eg/make-text-content "Author query cannot be empty.")]))
      (let [max-works (min (max 1 (or limit 10)) 25)
            authors (api/search-openalex-author query)]
        (if (empty? authors)
          (eg/make-call-tool-result [(eg/make-text-content (str "No matching author found in OpenAlex for: " query))])
          (let [primary (first authors)
                others (rest authors)
                works (api/fetch-author-works (:id primary) max-works)
                sorted-works (sort-by #(or (:citation-count %) 0) > works)
                affs (:affiliations primary)
                topics (:topics primary)
                profile-section (str "# Author Profile: " (or (:name primary) "Unknown") "\n\n"
                                     (when (seq affs)
                                       (str "* **Affiliations:** " (string/join ", " affs) "\n"))
                                     (when (:orcid primary)
                                       (str "* **ORCID:** " (:orcid primary) "\n"))
                                     (when (:id primary)
                                       (str "* **OpenAlex ID:** " (:id primary) "\n"))
                                     "* **Works:** " (or (:works-count primary) 0)
                                     " | **Citations:** " (or (:cited-by-count primary) 0)
                                     (when-let [h (:h-index primary)] (str " | **h-index:** " h))
                                     (when-let [i10 (:i10-index primary)] (str " | **i10-index:** " i10))
                                     "\n"
                                     (when (seq topics)
                                       (str "* **Top Research Topics:** " (string/join ", " topics) "\n")))
                works-section (str "\n## Top Cited Publications\n\n"
                                   (if (empty? sorted-works)
                                     "No publications found for this author."
                                     (string/join "\n" (map format-paper-markdown (take max-works sorted-works)))))
                others-section (when (seq others)
                                 (str "\n## Other Matching Authors\n\n"
                                      (string/join "\n" (map format-author-summary-line others))
                                      "\n"))
                report (str profile-section works-section others-section)]
            (log/info "search_author completed successfully for:" (:name primary))
            (eg/make-call-tool-result [(eg/make-text-content report)])))))
    (catch Exception e
      (log/error e "Error in search-author tool")
      (es/make-text-tool-result-error (str "Error searching author: " (exception-message e))))))


;; ==========================================
;; MCP Tool: analyze_research_trends
;; ==========================================

(defn- format-year-trend-lines
  "Format sorted OpenAlex publication_year buckets into an ASCII bar chart."
  [year-groups]
  (let [parsed (->> year-groups
                    (keep (fn [g]
                            (when-let [y (some->> (or (:key_display_name g) (:key g))
                                                  str
                                                  (re-find #"\d{4}")
                                                  Integer/parseInt)]
                              {:year y :count (or (:count g) 0)})))
                    (sort-by :year)
                    (take-last 12))
        max-cnt (apply max 1 (map :count parsed))]
    (if (empty? parsed)
      "No yearly publication data available."
      (let [bars (map (fn [{:keys [year count]}]
                        (let [bar-len (max 1 (int (Math/round (* 20.0 (/ (double count) max-cnt)))))]
                          (str year " | " (format "%6d" count) " | " (apply str (repeat bar-len "#")))))
                      parsed)
            peak (apply max-key :count parsed)]
        (str "```text\n"
             (string/join "\n" bars)
             "\n```\n"
             "* **Peak Year (in window):** " (:year peak) " (" (:count peak) " works)\n")))))


(defn ^{:mcp-name "analyze_research_trends" :mcp-type :tool} analyze-research-trends
  "Analyze publication velocity, open-access ratio, and top venues for a research topic via OpenAlex."
  [{:keys [^{:doc "Research topic / search query" :type "string"} query
           ^{:doc "Optional start year (inclusive, e.g. 2018)" :type "integer"} year-from
           ^{:doc "Optional end year (inclusive, e.g. 2026)" :type "integer"} year-to]}]
  (try
    (log/info "Calling analyze_research_trends tool for query:" query)
    (if (string/blank? query)
      (do
        (log/warn "analyze_research_trends tool received empty query")
        (eg/make-call-tool-result [(eg/make-text-content "Query cannot be empty.")]))
      (let [f-years (future (api/fetch-openalex-group-by query "publication_year" year-from year-to))
            f-venues (future (api/fetch-openalex-group-by query "primary_location.source.id" year-from year-to))
            f-oa (future (api/fetch-openalex-group-by query "open_access.is_oa" year-from year-to))
            {:keys [total groups]} @f-years
            year-groups groups
            venue-groups (->> (:groups @f-venues)
                              (remove #(string/blank? (:key_display_name %)))
                              (sort-by #(or (:count %) 0) >)
                              (take 8))
            oa-groups (:groups @f-oa)
            oa-count (reduce + 0 (map :count (filter #(contains? #{"true" true} (:key %)) oa-groups)))
            oa-pct (if (pos? total) (format "%.1f%%" (* 100.0 (/ (double oa-count) total))) "0.0%")
            window-label (cond
                           (and year-from year-to) (str " (" year-from "–" year-to ")")
                           year-from (str " (" year-from "+)")
                           year-to (str " (up to " year-to ")")
                           :else "")
            venues-md (if (empty? venue-groups)
                        "No venue breakdown available."
                        (string/join "\n" (map-indexed (fn [idx v]
                                                         (str (inc idx) ". **" (:key_display_name v) "** — " (:count v) " works"))
                                                       venue-groups)))
            report (str "# Research Trends: " query window-label "\n\n"
                        "* **Total Matching Works:** " total "\n"
                        "* **Open Access Share:** " oa-count " / " total " (" oa-pct ")\n\n"
                        "## Yearly Publication Volume\n\n"
                        (format-year-trend-lines year-groups)
                        "\n## Top Publishing Venues\n\n"
                        venues-md "\n")]
        (log/info "analyze_research_trends completed successfully, total works:" total)
        (eg/make-call-tool-result [(eg/make-text-content report)])))
    (catch Exception e
      (log/error e "Error in analyze-research-trends tool")
      (es/make-text-tool-result-error (str "Error analyzing research trends: " (exception-message e))))))


;; ==========================================
;; MCP Tool: find_similar_papers
;; ==========================================

(defn ^{:mcp-name "find_similar_papers" :mcp-type :tool} find-similar-papers
  "Find papers similar to a given paper using Semantic Scholar recommendations."
  [{:keys [^{:doc "DOI of the seed paper (e.g. 10.1038/nature12373), or a Semantic Scholar paper ID" :type "string"} doi]}]
  (try
    (log/info "Calling find_similar_papers tool for DOI:" doi)
    (cond
      (string/blank? doi)
      (do
        (log/warn "find_similar_papers tool received empty DOI")
        (eg/make-call-tool-result [(eg/make-text-content "DOI cannot be empty.")]))

      (and (not (valid-doi? doi))
           (not (valid-semantic-scholar-id? doi)))
      (do
        (log/warn "find_similar_papers tool received invalid identifier:" doi)
        (es/make-text-tool-result-error
          (str "Invalid DOI or Semantic Scholar ID: '" doi "'. Expected a DOI (e.g. '10.1038/nature12373') or Semantic Scholar ID.")))

      :else
      (let [clean (clean-doi doi)
            paper-id (if (valid-doi? doi)
                       (str "DOI:" clean)
                       (string/trim doi))
            similar (api/fetch-semantic-scholar-recommendations paper-id)
            deduped (deduplicate-papers similar)
            sorted (sort-by #(or (:citation-count %) 0) > deduped)
            report-items (map format-paper-markdown (take 10 sorted))
            report (str "# Papers Similar to: " doi "\n\n"
                        (if (empty? report-items)
                          "No similar papers found in Semantic Scholar index."
                          (string/join "\n" report-items)))]
        (log/info "find_similar_papers completed successfully, returning" (count report-items) "items")
        (eg/make-call-tool-result [(eg/make-text-content report)])))
    (catch Exception e
      (log/error e "Error in find-similar-papers tool")
      (es/make-text-tool-result-error (str "Error finding similar papers: " (exception-message e))))))


;; ==========================================
;; MCP Tool: retrieve_full_text
;; ==========================================

(defn ^{:mcp-name "retrieve_full_text" :mcp-type :tool} retrieve-full-text
  "Retrieve metadata and link to open access full text (PDF/HTML) if available."
  [{:keys [^{:doc "The DOI of the paper" :type "string"} doi]}]
  (try
    (log/info "Calling retrieve_full_text tool for DOI:" doi)
    (cond
      (string/blank? doi)
      (do
        (log/warn "retrieve_full_text tool received empty DOI")
        (eg/make-call-tool-result [(eg/make-text-content "DOI cannot be empty.")]))

      (not (valid-doi? doi))
      (do
        (log/warn "retrieve_full_text tool received invalid DOI:" doi)
        (invalid-doi-error doi))

      :else
      (let [paper (api/fetch-openalex-by-doi doi)]
        (if paper
          (let [oa-status (if (:is-oa paper) "Open Access (Free to Read)" "Paywalled / Restricted")
                report (str "# Paper Full-Text Lookup: " (:title paper) "\n\n"
                            "* **Authors:** " (string/join ", " (:authors paper)) "\n"
                            "* **Year:** " (:year paper) "\n"
                            "* **Status:** " oa-status "\n"
                            (when (:is-oa paper)
                              (str "* **OA URL:** [" (or (:oa-url paper) (:url paper)) "](" (or (:oa-url paper) (:url paper)) ")\n"))
                            (when (:abstract paper)
                              (str "\n## Abstract\n" (:abstract paper) "\n"))
                            "\n> Note: For PDFs, please use the OA URL to download the full PDF document directly.")]
            (log/info "retrieve_full_text completed successfully, resolved OA URL:" (:oa-url paper))
            (eg/make-call-tool-result [(eg/make-text-content report)]))
          (do
            (log/warn "Could not resolve DOI in OpenAlex database:" doi)
            (eg/make-call-tool-result [(eg/make-text-content (str "Could not find paper with DOI " doi " in the OpenAlex database."))])))))
    (catch Exception e
      (log/error e "Error in retrieve-full-text tool")
      (es/make-text-tool-result-error (str "Error retrieving full text: " (exception-message e))))))


;; ==========================================
;; MCP Tool: compare_papers
;; ==========================================

(defn- sanitize-table-cell
  "Escape Markdown table pipes and newlines inside a cell string."
  [s]
  (-> (str s)
      (string/replace "|" "\\|")
      (string/replace #"\r?\n" " ")
      (string/trim)))


(defn- format-attributed-cell
  "Format a metadata field for compare_papers with explicit source attribution when missing."
  [paper field value-fn]
  (let [raw (get paper field)
        source-label (or (get-in paper [:field-sources field]) (:source paper) "OpenAlex")]
    (if (present-field? field raw)
      (sanitize-table-cell (value-fn raw))
      (str "_Missing (not in " source-label ")_"))))


(defn ^{:mcp-name "compare_papers" :mcp-type :tool} compare-papers
  "Compare multiple papers side-by-side using their DOIs."
  [{:keys [^{:doc "Comma-separated list of DOIs" :type "string"} dois]}]
  (try
    (log/info "Calling compare_papers tool for DOIs:" dois)
    (if (string/blank? dois)
      (do
        (log/warn "compare_papers tool received empty DOIs list")
        (eg/make-call-tool-result [(eg/make-text-content "Please provide at least one DOI.")]))
      (let [{:keys [valid invalid]} (parse-and-validate-dois dois)]
        (cond
          (seq invalid)
          (do
            (log/warn "compare_papers tool received invalid DOIs:" invalid)
            (es/make-text-tool-result-error
              (str "Invalid DOI format(s): " (string/join ", " invalid)
                   ". Expected format like '10.1038/nature12373'.")))

          (empty? valid)
          (eg/make-call-tool-result [(eg/make-text-content "Please provide at least one DOI.")])

          :else
          (let [papers (keep api/fetch-openalex-by-doi valid)]
            (if (seq papers)
              (let [table-header (str "| Field | " (string/join " | " (map #(str "Paper " %1) (range 1 (inc (count papers))))) " |\n")
                    separator-line (str "| --- | " (string/join " | " (repeat (count papers) "---")) " |\n")
                    source-row (str "| Source | " (string/join " | " (map #(or (:source %) "OpenAlex") papers)) " |\n")
                    title-row (str "| Title | " (string/join " | " (map #(format-attributed-cell % :title identity) papers)) " |\n")
                    authors-row (str "| Authors | " (string/join " | " (map #(format-attributed-cell % :authors (fn [a] (string/join ", " (take 2 (filter identity a))))) papers)) " |\n")
                    year-row (str "| Year | " (string/join " | " (map #(format-attributed-cell % :year str) papers)) " |\n")
                    venue-row (str "| Venue | " (string/join " | " (map #(format-attributed-cell % :venue identity) papers)) " |\n")
                    citations-row (str "| Citations | " (string/join " | " (map #(format-attributed-cell % :citation-count str) papers)) " |\n")
                    oa-row (str "| Open Access | " (string/join " | " (map #(if (:is-oa %) "Yes" "No") papers)) " |\n")
                    abstracts (string/join "\n\n" (map-indexed (fn [idx paper]
                                                                 (let [src (or (get-in paper [:field-sources :abstract]) (:source paper) "OpenAlex")
                                                                       title (or (:title paper) (str "Unknown title (missing from " src ")"))]
                                                                   (str "### Paper " (inc idx) ": " title "\n"
                                                                        (if (present-field? :abstract (:abstract paper))
                                                                          (str "*Source: " src "*\n\n" (:abstract paper))
                                                                          (str "_No abstract available (missing from " src ")._")))))
                                                               papers))
                    report (str "# Side-by-Side Paper Comparison\n\n"
                                table-header separator-line source-row title-row authors-row year-row venue-row citations-row oa-row "\n"
                                "## Abstracts Comparison\n\n"
                                abstracts)]
                (log/info "compare_papers completed successfully comparing" (count papers) "papers")
                (eg/make-call-tool-result [(eg/make-text-content report)]))
              (do
                (log/warn "None of the provided DOIs could be resolved:" dois)
                (eg/make-call-tool-result [(eg/make-text-content "None of the provided DOIs could be resolved in OpenAlex.")])))))))
    (catch Exception e
      (log/error e "Error in compare-papers tool")
      (es/make-text-tool-result-error (str "Error comparing papers: " (exception-message e))))))


;; ==========================================
;; MCP Tool: build_literature_review
;; ==========================================

(defn ^{:mcp-name "build_literature_review" :mcp-type :tool} build-literature-review
  "Synthesize and group papers for a literature review on a topic."
  [{:keys [^{:doc "Topic search term" :type "string"} query]}]
  (try
    (log/info "Calling build_literature_review tool for query:" query)
    (if (string/blank? query)
      (do
        (log/warn "build_literature_review tool received empty query")
        (eg/make-call-tool-result [(eg/make-text-content "Query cannot be empty.")]))
      (let [oa-results (api/search-openalex query)
            ss-results (api/search-semantic-scholar query)
            merged (deduplicate-papers (concat oa-results ss-results))
            sorted (sort-by #(or (:year %) 0) > merged)
            ;; Group by publication year decadal bands or just group by venue
            by-venue (group-by :venue (take 15 sorted))
            review-body (string/join "\n" (for [[venue venue-papers] by-venue
                                                :when venue]
                                            (str "### Venue: " venue "\n\n"
                                                 (string/join "\n" (map (fn [p]
                                                                          (str "* **" (:title p) "** (" (or (:year p) "?") ") by " (string/join ", " (take 3 (filterv identity (:authors p)))) "\n"
                                                                               "  *Citation Count:* " (:citation-count p) "\n"
                                                                               (when (:abstract p) (str "  *Summary:* " (subs (:abstract p) 0 (min (count (:abstract p)) 180)) "...\n"))))
                                                                        venue-papers))
                                                 "\n")))]
        (log/info "build_literature_review completed successfully, generated synthesis for" (count sorted) "papers")
        (eg/make-call-tool-result [(eg/make-text-content (str "# Literature Synthesis: " query "\n\n"
                                                              "This report organizes the top recent papers found by publication venue to assist in drafting a literature review.\n\n"
                                                              review-body))])))
    (catch Exception e
      (log/error e "Error in build-literature-review tool")
      (es/make-text-tool-result-error (str "Error building literature review: " (exception-message e))))))


;; ==========================================
;; MCP Tool: export_citations
;; ==========================================

(defn ^{:mcp-name "export_citations" :mcp-type :tool} export-citations
  "Export references for DOIs in BibTeX or RIS format."
  [{:keys [^{:doc "Comma-separated list of DOIs" :type "string"} dois
           ^{:doc "Format: 'bibtex' or 'ris'" :type "string" :default "bibtex"} format]}]
  (try
    (log/info "Calling export_citations tool for DOIs:" dois "and format:" format)
    (if (string/blank? dois)
      (do
        (log/warn "export_citations tool received empty DOIs list")
        (eg/make-call-tool-result [(eg/make-text-content "DOIs list cannot be empty.")]))
      (let [{:keys [valid invalid]} (parse-and-validate-dois dois)]
        (cond
          (seq invalid)
          (do
            (log/warn "export_citations tool received invalid DOIs:" invalid)
            (es/make-text-tool-result-error
              (str "Invalid DOI format(s): " (string/join ", " invalid)
                   ". Expected format like '10.1038/nature12373'.")))

          (empty? valid)
          (eg/make-call-tool-result [(eg/make-text-content "DOIs list cannot be empty.")])

          :else
          (let [mime-type (if (= (string/lower-case (or format "bibtex")) "ris")
                            "application/x-research-info-systems"
                            "application/x-bibtex")
                citations (map (fn [doi]
                                 (str "% DOI: " doi "\n"
                                      (api/fetch-citation-format doi mime-type) "\n"))
                               valid)
                report (string/join "\n" citations)]
            (log/info "export_citations completed successfully exporting" (count valid) "citations")
            (eg/make-call-tool-result [(eg/make-text-content report)])))))
    (catch Exception e
      (log/error e "Error in export-citations tool")
      (es/make-text-tool-result-error (str "Error exporting citations: " (exception-message e))))))


(defn- analyze-tokens
  "Tokenize text using Lucene's StandardAnalyzer (stop words removed, lowercased)."
  [text]
  (if (string/blank? text)
    []
    (let [analyzer (StandardAnalyzer.)
          token-stream (.tokenStream analyzer "field" (StringReader. text))
          term-attr (.addAttribute token-stream CharTermAttribute)]
      (try
        (.reset token-stream)
        (loop [words []]
          (if (.incrementToken token-stream)
            (recur (conj words (.toString term-attr)))
            words))
        (finally
          (.end token-stream)
          (.close token-stream)
          (.close analyzer))))))


(defn extract-keywords
  "Extract the top keywords from a text snippet using Lucene's StandardAnalyzer."
  [text max-keywords]
  (log/info "Extracting up to" max-keywords "keywords from text snippet of size" (count text))
  (if (string/blank? text)
    ""
    (->> (analyze-tokens text)
         (filter #(> (count %) 3))
         (frequencies)
         (sort-by second >)
         (map first)
         (take max-keywords)
         (string/join " "))))


;; ==========================================
;; MCP Tool: find_nature_papers_by_abstract
;; ==========================================

(defn ^{:mcp-name "find_nature_papers_by_abstract" :mcp-type :tool} find-nature-papers-by-abstract
  "Find related Nature journal papers based on an abstract snippet."
  [{:keys [^{:doc "The abstract text to search similarities for" :type "string"} abstract]}]
  (try
    (log/info "Calling find_nature_papers_by_abstract tool")
    (if (string/blank? abstract)
      (do
        (log/warn "find_nature_papers_by_abstract tool received empty abstract")
        (eg/make-call-tool-result [(eg/make-text-content "Abstract cannot be empty.")]))
      (let [keywords (extract-keywords abstract 4)
            ;; Search OpenAlex restricted to Nature-family venues, plus Semantic Scholar by keywords
            _ (log/info "Nature lookup search query:" keywords)
            results-oa (api/search-openalex keywords nil {:filter "primary_location.source.display_name.search:nature"})
            results-ss (api/search-semantic-scholar keywords)
            combined (concat results-oa results-ss)
            ;; Filter where venue name contains "Nature"
            nature-papers (filter (fn [p]
                                    (and (:venue p)
                                         (string/includes? (string/lower-case (:venue p)) "nature")))
                                  combined)
            deduped (deduplicate-papers nature-papers)
            report-items (map format-paper-markdown (take 10 (sort-by #(or (:citation-count %) 0) > deduped)))
            report (str "# Related Nature Papers found by Abstract Keywords (" keywords ")\n\n"
                        (if (empty? report-items)
                          "No related papers in Nature journals found."
                          (string/join "\n" report-items)))]
        (log/info "find_nature_papers_by_abstract completed successfully, resolved" (count report-items) "Nature papers")
        (eg/make-call-tool-result [(eg/make-text-content report)])))
    (catch Exception e
      (log/error e "Error in find-nature-papers-by-abstract tool")
      (es/make-text-tool-result-error (str "Error searching Nature papers: " (exception-message e))))))


;; ==========================================
;; MCP Tool: summarize_paper
;; ==========================================

(defonce ^{:doc "Atom mapping JSON-RPC message request IDs to promises waiting for client sampling callbacks."}
  pending-promises
  (atom {}))


(defn ^{:mcp-type :callback :mcp-name "summarize-paper-callback"} summarize-paper-callback
  "Callback handler registered with the client to deliver the sampled message result."
  [{:as result}]
  (let [req-id (mr/get-request-id result)
        p (get @pending-promises req-id)]
    (log/info "Received summarize-paper-callback for request ID:" req-id)
    (if p
      (do
        (log/info "Delivering result to pending promise for request ID:" req-id)
        (deliver p result))
      (log/warn "No pending promise found for request ID:" req-id))
    (swap! pending-promises dissoc req-id)))


(defn- client-supports-sampling?
  "Check whether the current client supports native sampling capability."
  [kwargs]
  (let [supported (and (rt/has-session? kwargs)
                       (boolean (get-in (ms/get-client-capabilities kwargs) [:sampling])))]
    (log/debug "Client sampling support check:" supported)
    supported))


(defn- extract-text-from-sampling-result
  "Extract content text from the client's sampling/createMessage result schema."
  [result]
  (let [content (:content result)]
    (cond
      (map? content) (:text content)
      (coll? content) (:text (first content))
      :else nil)))


(defn- call-client-sampling
  "Invoke the MCP client's sampling mechanism to prompt the user's host LLM."
  [kwargs paper-text]
  (log/info "Initiating client-side sampling request for paper summary")
  (let [prompt-text (str "Summarize the following academic paper in detail. Highlight the core contribution, methodology, key findings, and limitations.\n\n"
                         (subs paper-text 0 (min (count paper-text) 120000)))
        sampling-msg (eg/make-sampling-message "user" (eg/make-text-content prompt-text))
        request (eg/make-create-message-request
                  [sampling-msg]
                  2048
                  :systemPrompt "You are an expert research scientist. Provide a clear, detailed, and structured summary of the academic paper.")
        req-id (:id request)
        p (promise)
        callback-ctx (ms/make-callback-context "summarize-paper-callback")]
    (swap! pending-promises assoc req-id p)
    (try
      (log/info "Sending sampling/createMessage request to client, ID:" req-id)
      (ms/send-request-to-client kwargs request callback-ctx)
      ;; Wait for up to 60 seconds for the response
      (let [result (deref p 60000 :timeout)]
        (if (= result :timeout)
          (do
            (log/warn "Client sampling request ID:" req-id "timed out after 60 seconds")
            (swap! pending-promises dissoc req-id)
            nil)
          (do
            (log/info "Successfully received sampling result from client for ID:" req-id)
            (extract-text-from-sampling-result result))))
      (catch Exception e
        (log/error e "Error during client sampling invocation for ID:" req-id)
        (swap! pending-promises dissoc req-id)
        nil))))


(defn- resolve-paper-url
  "Resolve an open-access or DOI URL from either an explicit URL or a DOI."
  [doi url]
  (cond
    (not (string/blank? url))
    url

    (not (string/blank? doi))
    (let [res (retrieve-full-text {:doi doi})
          report-text (-> res :content first :text)]
      (or (when report-text
            (second (re-find #"\* \*\*OA URL:\*\* \[(https?://[^\]]+)\]" report-text)))
          (str "https://doi.org/" (clean-doi doi))))))


(defn ^{:mcp-name "summarize_paper" :mcp-type :tool} summarize-paper
  "Extract and summarize the text of an academic paper using its DOI or direct URL."
  [{:keys [^{:doc "The DOI of the paper" :type "string"} doi
           ^{:doc "Direct URL to PDF or HTML page" :type "string"} url] :as kwargs}]
  (try
    (log/info "Calling summarize_paper tool with DOI:" doi "and URL:" url)
    (cond
      (and (string/blank? doi) (string/blank? url))
      (do
        (log/warn "summarize_paper received empty DOI and URL parameters")
        (eg/make-call-tool-result [(eg/make-text-content "Either 'doi' or 'url' must be provided.")]))

      (and (string/blank? url) (not (valid-doi? doi)))
      (do
        (log/warn "summarize_paper received invalid DOI:" doi)
        (invalid-doi-error doi))

      :else
      (let [target-url (resolve-paper-url doi url)]
        (log/info "Resolved target URL for paper summarization:" target-url)
        (if (string/blank? target-url)
          (do
            (log/warn "Could not resolve any valid URL for DOI:" doi)
            (eg/make-call-tool-result [(eg/make-text-content (str "Could not resolve a valid URL for DOI: " doi))]))
          (let [paper-text (api/download-and-extract-paper target-url)
                _ (log/info "Successfully extracted paper text length:" (count paper-text))
                summary-report (or (when (client-supports-sampling? kwargs)
                                     (call-client-sampling kwargs paper-text))
                                   ;; Fallback to server-side LLMs if configured, or text fallback
                                   (let [gemini-key (api/env-var "GEMINI_API_KEY")
                                         openai-key (api/env-var "OPENAI_API_KEY")
                                         anthropic-key (api/env-var "ANTHROPIC_API_KEY")]
                                     (cond
                                       (not (string/blank? gemini-key))
                                       (do
                                         (log/info "Running fallback: Gemini server summary")
                                         (llm/call-gemini-summary paper-text gemini-key))

                                       (not (string/blank? openai-key))
                                       (do
                                         (log/info "Running fallback: OpenAI server summary")
                                         (llm/call-openai-summary paper-text openai-key))

                                       (not (string/blank? anthropic-key))
                                       (do
                                         (log/info "Running fallback: Anthropic server summary")
                                         (llm/call-anthropic-summary paper-text anthropic-key))

                                       :else
                                       (do
                                         (log/info "Running fallback: Local structural fallback summary")
                                         (api/summarize-text-fallback paper-text)))))]
            (eg/make-call-tool-result [(eg/make-text-content summary-report)])))))
    (catch Exception e
      (log/error e "Error in summarize-paper tool")
      (es/make-text-tool-result-error (str "Error summarizing paper: " (exception-message e))))))


;; ==========================================
;; MCP Tool: inspect_paper_sections
;; ==========================================

(defn- split-long-line
  "Split a single long line into <= ~700-char chunks at whitespace boundaries."
  [line max-len]
  (if (<= (count line) max-len)
    [line]
    (loop [words (string/split line #"\s+")
           curr ""
           acc []]
      (if (empty? words)
        (cond-> acc (not (string/blank? curr)) (conj curr))
        (let [w (first words)
              cand (if (string/blank? curr) w (str curr " " w))]
          (if (and (> (count cand) max-len) (not (string/blank? curr)))
            (recur words "" (conj acc curr))
            (recur (rest words) cand acc)))))))


(defn- chunk-section-passages
  "Split a section's text into search-sized passages (~700 chars) preserving line breaks."
  [heading content]
  (let [raw-blocks (->> (string/split (or content "") #"\r?\n\s*\r?\n")
                        (map string/trim)
                        (remove string/blank?))]
    (mapcat (fn [block]
              (if (<= (count block) 800)
                [{:heading heading :text block}]
                (let [lines (mapcat #(split-long-line % 700) (string/split-lines block))]
                  (loop [remaining lines
                         curr ""
                         acc []]
                    (if (empty? remaining)
                      (cond-> acc
                        (not (string/blank? curr)) (conj {:heading heading :text (string/trim curr)}))
                      (let [next-line (first remaining)
                            candidate (if (string/blank? curr) next-line (str curr "\n" next-line))]
                        (if (and (> (count candidate) 700) (not (string/blank? curr)))
                          (recur remaining "" (conj acc {:heading heading :text (string/trim curr)}))
                          (recur (rest remaining) candidate acc))))))))
            raw-blocks)))


(defn- search-paper-passages
  "Rank passages across parsed sections using Lucene-tokenized query term overlap."
  [sections query]
  (let [q-terms (set (analyze-tokens query))]
    (if (empty? q-terms)
      []
      (->> sections
           (mapcat #(chunk-section-passages (:heading %) (:content %)))
           (keep (fn [{:keys [heading text]}]
                   (let [p-tokens (analyze-tokens text)
                         hits (filter q-terms p-tokens)
                         unique-hits (count (set hits))
                         total-hits (count hits)]
                     (when (pos? unique-hits)
                       {:heading heading
                        :text text
                        :score (+ (* 3 unique-hits) total-hits)}))))
           (sort-by :score >)
           (take 5)))))


(defn- format-section-outline
  "Render a compact Table of Contents for parsed paper sections."
  [sections]
  (if (empty? sections)
    "No structured sections detected."
    (string/join
      "\n"
      (map-indexed
        (fn [idx {:keys [heading content]}]
          (let [words (if (string/blank? content) 0 (count (string/split (string/trim content) #"\s+")))
                preview-raw (-> (or content "")
                                (string/replace #"\s+" " ")
                                string/trim)
                preview (subs preview-raw 0 (min (count preview-raw) 120))]
            (str (inc idx) ". **" heading "** (~" words " words)"
                 (when-not (string/blank? preview)
                   (str " — *" preview (when (> (count preview-raw) 120) "...") "*")))))
        sections))))


(defn ^{:mcp-name "inspect_paper_sections" :mcp-type :tool} inspect-paper-sections
  "Parse an open-access paper into sections and inspect its outline, a target section, or search passages by keyword without an LLM."
  [{:keys [^{:doc "The DOI of the paper" :type "string"} doi
           ^{:doc "Direct URL to PDF or HTML page" :type "string"} url
           ^{:doc "Optional section name filter (e.g. 'method', 'results', 'limitation', 'conclusion')" :type "string"} section
           ^{:doc "Optional keyword query to search passages within the paper" :type "string"} query
           ^{:doc "Maximum characters to return (default 8000)" :type "integer"} max-chars]}]
  (try
    (log/info "Calling inspect_paper_sections tool with DOI:" doi "URL:" url "section:" section "query:" query)
    (cond
      (and (string/blank? doi) (string/blank? url))
      (do
        (log/warn "inspect_paper_sections received empty DOI and URL parameters")
        (eg/make-call-tool-result [(eg/make-text-content "Either 'doi' or 'url' must be provided.")]))

      (and (string/blank? url) (not (valid-doi? doi)))
      (do
        (log/warn "inspect_paper_sections received invalid DOI:" doi)
        (invalid-doi-error doi))

      :else
      (let [target-url (resolve-paper-url doi url)
            cap (min (max 500 (or max-chars 8000)) 30000)
            paper-text (api/download-and-extract-paper target-url)
            sections (api/parse-paper-sections paper-text)
            scoped-sections (if (string/blank? section)
                              sections
                              (let [needle (string/lower-case (string/trim section))]
                                (filter #(string/includes? (string/lower-case (:heading %)) needle) sections)))
            report
            (cond
              (not (string/blank? query))
              (let [matches (search-paper-passages scoped-sections query)]
                (str "# Paper Passage Search: \"" query "\"\n\n"
                     "* **Source:** " target-url "\n"
                     (when-not (string/blank? section) (str "* **Section Filter:** " section "\n"))
                     "\n"
                     (if (empty? matches)
                       (str "No passages matched query \"" query "\".\n\n## Available Sections\n\n"
                            (format-section-outline sections))
                       (let [body (string/join
                                    "\n\n---\n\n"
                                    (map-indexed (fn [idx m]
                                                   (str "### Match " (inc idx) " (Section: " (:heading m) " | Relevance: " (:score m) ")\n\n"
                                                        (:text m)))
                                                 matches))]
                         (subs body 0 (min (count body) cap))))))

              (not (string/blank? section))
              (if (empty? scoped-sections)
                (str "# Section Not Found: \"" section "\"\n\n"
                     "## Available Sections\n\n"
                     (format-section-outline sections))
                (let [joined (string/join
                               "\n\n---\n\n"
                               (map (fn [{:keys [heading content]}]
                                      (str "## " heading "\n\n"
                                           (if (string/blank? content) "(No text in section)" content)))
                                    scoped-sections))
                      truncated? (> (count joined) cap)]
                  (str "# Extracted Sections matching \"" section "\"\n\n"
                       (subs joined 0 (min (count joined) cap))
                       (when truncated? "\n\n*[Truncated to max-chars limit]*"))))

              :else
              (str "# Paper Section Outline\n\n"
                   "* **Source:** " target-url "\n"
                   "* **Total Length:** " (count paper-text) " chars across " (count sections) " sections\n\n"
                   (format-section-outline sections)
                   "\n\n> Tip: Call `inspect_paper_sections` again with `section` (e.g. `\"method\"`) or `query` to read targeted content."))]
        (log/info "inspect_paper_sections completed successfully, sections:" (count sections))
        (eg/make-call-tool-result [(eg/make-text-content report)])))
    (catch Exception e
      (log/error e "Error in inspect-paper-sections tool")
      (es/make-text-tool-result-error (str "Error inspecting paper sections: " (exception-message e))))))
