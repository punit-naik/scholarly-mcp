(ns scholarly-mcp.api
  "Academic database REST client integrations and file extractors."
  (:require
    [cheshire.core :as json]
    [clj-http.client :as http]
    [clojure.string :as string]
    [clojure.tools.logging :as log]
    [clojure.xml :as xml])
  (:import
    (java.io
      ByteArrayInputStream
      IOException)
    (java.time
      Instant
      LocalDate
      OffsetDateTime
      Year
      YearMonth
      ZoneOffset
      ZonedDateTime)
    (java.time.format
      DateTimeFormatter
      DateTimeFormatterBuilder
      DateTimeParseException)
    (java.util
      Locale)
    (org.apache.pdfbox.pdmodel
      PDDocument)
    (org.apache.pdfbox.pdmodel.encryption
      InvalidPasswordException)
    (org.apache.pdfbox.text
      PDFTextStripper)
    (org.jsoup
      Jsoup)))


(def default-headers
  "Polite request headers identifying this MCP server for academic APIs."
  {"User-Agent" "ResearchMCP/0.1.0 (mailto:punit.naik@gmail.com; local development)"})


(defn log-error
  "Log an error message to both standard error and tools.logging."
  [& args]
  (let [msg (string/join " " args)]
    (log/error msg)
    (binding [*out* *err*]
      (println msg))))


(defn safe-json-parse
  "Parse a JSON string safely, returning nil on exception."
  [s]
  (try
    (json/parse-string s true)
    (catch Exception e
      (log/debug e "Failed to parse JSON string")
      nil)))


(defn env-var
  "Retrieve an environment variable by name."
  [name]
  (System/getenv name))


;; ==========================================
;; HTTP Resilience (Exponential Backoff on 429)
;; ==========================================

(def ^:dynamic *retry-delays-ms*
  "Exponential backoff intervals in milliseconds for HTTP 429 rate-limit retries."
  [1000 2000 4000])


(defn retry-sleep
  "Sleep for the given number of milliseconds (extracted for testability)."
  [ms]
  (Thread/sleep (long ms)))


(defn- parse-retry-after-ms
  "Parse an HTTP Retry-After header (in seconds) into milliseconds, bounded to 30s."
  [headers default-ms]
  (let [raw (or (get headers "retry-after")
                (get headers "Retry-After")
                (get headers :retry-after))]
    (if-let [secs (when raw
                    (try
                      (Long/parseLong (string/trim (str raw)))
                      (catch NumberFormatException _ nil)))]
      (min (max 0 (* secs 1000)) 30000)
      default-ms)))


(defn with-rate-limit-retry
  "Execute an HTTP request thunk, retrying with exponential backoff when HTTP 429 is encountered."
  [url request-fn]
  (let [delays *retry-delays-ms*
        max-retries (count delays)]
    (loop [attempt 0]
      (let [outcome (try
                      {:resp (request-fn)}
                      (catch Exception e
                        {:err e}))]
        (if-let [resp (:resp outcome)]
          (if (and (= 429 (:status resp)) (< attempt max-retries))
            (let [delay-ms (parse-retry-after-ms (:headers resp) (nth delays attempt))]
              (log/warn "Rate limited (HTTP 429) calling" url "- retrying in" delay-ms "ms (attempt" (inc attempt) "of" max-retries ")")
              (retry-sleep delay-ms)
              (recur (inc attempt)))
            (if (= 429 (:status resp))
              (throw (ex-info (str "Rate limit exceeded (HTTP 429) for " url)
                              {:status 429 :url url :headers (:headers resp)}))
              resp))
          (let [e (:err outcome)
                data (ex-data e)]
            (if (and (= 429 (:status data)) (< attempt max-retries))
              (let [delay-ms (parse-retry-after-ms (:headers data) (nth delays attempt))]
                (log/warn "Rate limited (HTTP 429) calling" url "- retrying in" delay-ms "ms (attempt" (inc attempt) "of" max-retries ")")
                (retry-sleep delay-ms)
                (recur (inc attempt)))
              (throw e))))))))


(defn http-get-with-retry
  "Perform an HTTP GET request with automatic HTTP 429 exponential backoff."
  [url opts]
  (with-rate-limit-retry url #(http/get url opts)))


(defn http-post-with-retry
  "Perform an HTTP POST request with automatic HTTP 429 exponential backoff."
  [url opts]
  (with-rate-limit-retry url #(http/post url opts)))


;; ==========================================
;; Robust Date / Year Parsing
;; ==========================================

(defn- ci-formatter
  "Build a case-insensitive English DateTimeFormatter for the given pattern."
  [pattern]
  (-> (DateTimeFormatterBuilder.)
      (.parseCaseInsensitive)
      (.appendPattern pattern)
      (.toFormatter Locale/ENGLISH)))


(def ^:private year-parsers
  "Ordered list of [format-label parser-fn] pairs using java.time."
  [["java.time.Year (yyyy)" #(-> (Year/parse %) .getValue)]
   ["java.time.YearMonth (yyyy-MM)" #(-> (YearMonth/parse %) .getYear)]
   ["java.time.LocalDate (ISO_LOCAL_DATE)" #(-> (LocalDate/parse % DateTimeFormatter/ISO_LOCAL_DATE) .getYear)]
   ["java.time.OffsetDateTime (ISO_OFFSET_DATE_TIME)" #(-> (OffsetDateTime/parse % DateTimeFormatter/ISO_OFFSET_DATE_TIME) .getYear)]
   ["java.time.ZonedDateTime (ISO_ZONED_DATE_TIME)" #(-> (ZonedDateTime/parse % DateTimeFormatter/ISO_ZONED_DATE_TIME) .getYear)]
   ["java.time.Instant" #(-> (Instant/parse %) (.atZone ZoneOffset/UTC) .getYear)]
   ["java.time.LocalDate (dd-MM-yyyy)" #(-> (LocalDate/parse % (ci-formatter "dd-MM-yyyy")) .getYear)]
   ["java.time.LocalDate (yyyy/MM/dd)" #(-> (LocalDate/parse % (ci-formatter "yyyy/MM/dd")) .getYear)]
   ["java.time.LocalDate (yyyy MMM d)" #(-> (LocalDate/parse % (ci-formatter "yyyy MMM d")) .getYear)]
   ["java.time.LocalDate (d MMM yyyy)" #(-> (LocalDate/parse % (ci-formatter "d MMM yyyy")) .getYear)]
   ["java.time.LocalDate (MMMM d, yyyy)" #(-> (LocalDate/parse % (ci-formatter "MMMM d, yyyy")) .getYear)]
   ["java.time.YearMonth (yyyy MMM)" #(-> (YearMonth/parse % (ci-formatter "yyyy MMM")) .getYear)]
   ["java.time.YearMonth (MMM yyyy)" #(-> (YearMonth/parse % (ci-formatter "MMM yyyy")) .getYear)]
   ["java.time.YearMonth (MMMM yyyy)" #(-> (YearMonth/parse % (ci-formatter "MMMM yyyy")) .getYear)]])


(defn parse-year
  "Parse a 4-digit publication year from heterogeneous API date strings or numbers using java.time,
  falling back to regex only when structured parsers do not match."
  [date-val]
  (cond
    (nil? date-val)
    nil

    (number? date-val)
    (let [y (int date-val)]
      (when (<= 1000 y 9999)
        (log/debug "Parsed year" y "from numeric input using format: number")
        y))

    :else
    (let [s (string/trim (str date-val))]
      (when-not (string/blank? s)
        (or (some (fn [[fmt-name parser]]
                    (try
                      (let [y (int (parser s))]
                        (when (<= 1000 y 9999)
                          (log/debug "Parsed year" y "from" (pr-str s) "using format:" fmt-name)
                          y))
                      (catch DateTimeParseException _ nil)
                      (catch Exception _ nil)))
                  year-parsers)
            (when-let [match (re-find #"(?<!\d)(?:1[0-9]{3}|20[0-9]{2})(?!\d)" s)]
              (let [y (Integer/parseInt match)]
                (log/debug "Parsed year" y "from" (pr-str s) "using format: regex-fallback")
                y)))))))


;; ==========================================
;; OpenAlex API
;; ==========================================

(defn reconstruct-abstract
  "Reconstruct paper abstract from OpenAlex's inverted index representation."
  [inverted-index]
  (when (seq inverted-index)
    (let [words (for [[word positions] inverted-index
                      pos positions]
                  [pos (name word)])
          sorted-words (sort-by first words)]
      (string/join " " (map second sorted-words)))))


(defn- openalex-item->paper
  "Normalize an OpenAlex work JSON map into the internal paper representation."
  [item]
  {:source "OpenAlex"
   :id (:id item)
   :title (:title item)
   :doi (:doi item)
   :year (or (parse-year (:publication_year item))
             (parse-year (:publication_date item)))
   :authors (map #(get-in % [:author :display_name]) (:authorships item))
   :venue (get-in item [:primary_location :source :display_name])
   :abstract (reconstruct-abstract (:abstract_inverted_index item))
   :citation-count (or (:cited_by_count item) 0)
   :is-oa (get-in item [:open_access :is_oa])
   :oa-url (get-in item [:open_access :oa_url])})


(defn search-openalex
  "Search papers on OpenAlex using the provided query."
  [query & [page-size extra-query-params]]
  (try
    (log/info "Searching OpenAlex for query:" query)
    (let [url "https://api.openalex.org/works"
          resp (http-get-with-retry url {:headers default-headers
                                         :query-params (merge {:search query
                                                               :per_page (or page-size 10)}
                                                              (or extra-query-params {}))})
          body (safe-json-parse (:body resp))
          results (map openalex-item->paper (:results body))]
      (log/info "OpenAlex query returned" (count results) "results")
      results)
    (catch Exception e
      (log-error "OpenAlex search error:" (.getMessage e))
      [])))


(defn fetch-openalex-by-doi
  "Fetch paper metadata from OpenAlex by its DOI."
  [doi]
  (try
    (log/info "Fetching OpenAlex metadata for DOI:" doi)
    (let [clean-doi (string/replace doi #"https?://(dx\.)?doi\.org/" "")
          url (str "https://api.openalex.org/works/https://doi.org/" clean-doi)
          resp (http-get-with-retry url {:headers default-headers})
          item (safe-json-parse (:body resp))]
      (if item
        (do
          (log/info "Found OpenAlex metadata for DOI:" doi)
          (openalex-item->paper item))
        (do
          (log/warn "No paper found in OpenAlex for DOI:" doi)
          nil)))
    (catch Exception e
      (log-error "OpenAlex fetch by DOI error:" (.getMessage e))
      nil)))


(defn fetch-openalex-citations
  "Fetch works citing a specific DOI via OpenAlex."
  [clean-doi & [limit]]
  (let [url (str "https://api.openalex.org/works?filter=cites:https://doi.org/" clean-doi)
        resp (http-get-with-retry url {:headers default-headers
                                       :query-params {:per_page (or limit 10)}})
        body (safe-json-parse (:body resp))]
    (map openalex-item->paper (:results body))))


(defn fetch-openalex-references
  "Fetch papers referenced (cited) by a given DOI via OpenAlex."
  [doi & [limit]]
  (try
    (log/info "Fetching OpenAlex references for DOI:" doi)
    (let [clean-doi (string/replace doi #"https?://(dx\.)?doi\.org/" "")
          work-url (str "https://api.openalex.org/works/https://doi.org/" clean-doi)
          work-resp (http-get-with-retry work-url {:headers default-headers})
          work (safe-json-parse (:body work-resp))
          ref-urls (or (:referenced_works work) [])
          max-refs (min (or limit 15) 50)
          ref-ids (->> ref-urls
                       (keep #(last (string/split (str %) #"/")))
                       (remove string/blank?)
                       (take max-refs))]
      (if (seq ref-ids)
        (let [batch-url "https://api.openalex.org/works"
              batch-resp (http-get-with-retry batch-url {:headers default-headers
                                                         :query-params {:filter (str "ids.openalex:" (string/join "|" ref-ids))
                                                                        :per_page (count ref-ids)
                                                                        :sort "cited_by_count:desc"}})
              batch-body (safe-json-parse (:body batch-resp))
              results (map openalex-item->paper (:results batch-body))]
          (log/info "OpenAlex references query returned" (count results) "works")
          results)
        (do
          (log/info "No referenced_works found in OpenAlex for DOI:" doi)
          [])))
    (catch Exception e
      (log-error "OpenAlex fetch references error:" (.getMessage e))
      [])))


(defn- openalex-author->map
  "Normalize an OpenAlex author JSON map into an internal author profile map."
  [author]
  (let [affs (or (seq (keep :display_name (:last_known_institutions author)))
                 (when-let [single (get-in author [:last_known_institution :display_name])]
                   [single])
                 [])]
    {:id (:id author)
     :name (:display_name author)
     :orcid (:orcid author)
     :affiliations affs
     :works-count (or (:works_count author) 0)
     :cited-by-count (or (:cited_by_count author) 0)
     :h-index (get-in author [:summary_stats :h_index])
     :i10-index (get-in author [:summary_stats :i10_index])
     :topics (->> (:topics author)
                  (take 5)
                  (keep :display_name))}))


(defn search-openalex-author
  "Search or look up an author profile in OpenAlex by name, ORCID, or OpenAlex author ID."
  [query]
  (try
    (log/info "Searching OpenAlex author for query:" query)
    (let [trimmed (string/trim query)
          orcid-match (re-find #"\d{4}-\d{4}-\d{4}-\d{3}[0-9X]" trimmed)
          id-match (re-find #"^A\d+$" (last (string/split trimmed #"/")))
          direct-url (cond
                       orcid-match (str "https://api.openalex.org/authors/https://orcid.org/" orcid-match)
                       id-match (str "https://api.openalex.org/authors/" id-match))]
      (if direct-url
        (let [resp (http-get-with-retry direct-url {:headers default-headers})
              author (safe-json-parse (:body resp))]
          (if (:id author)
            [(openalex-author->map author)]
            []))
        (let [url "https://api.openalex.org/authors"
              resp (http-get-with-retry url {:headers default-headers
                                             :query-params {:search trimmed
                                                            :per_page 5}})
              body (safe-json-parse (:body resp))]
          (mapv openalex-author->map (:results body)))))
    (catch Exception e
      (log-error "OpenAlex author search error:" (.getMessage e))
      [])))


(defn fetch-author-works
  "Fetch top-cited works for an OpenAlex author ID."
  [author-id & [limit]]
  (try
    (log/info "Fetching works for OpenAlex author:" author-id)
    (let [short-id (last (string/split (str author-id) #"/"))
          url "https://api.openalex.org/works"
          resp (http-get-with-retry url {:headers default-headers
                                         :query-params {:filter (str "authorships.author.id:" short-id)
                                                        :sort "cited_by_count:desc"
                                                        :per_page (min (or limit 10) 25)}})
          body (safe-json-parse (:body resp))]
      (map openalex-item->paper (:results body)))
    (catch Exception e
      (log-error "OpenAlex fetch author works error:" (.getMessage e))
      [])))


(defn fetch-openalex-group-by
  "Query OpenAlex /works with a group_by aggregation field and optional year bounds."
  [query group-by & [year-from year-to]]
  (try
    (log/info "Fetching OpenAlex group_by" group-by "for query:" query)
    (let [filters (cond-> []
                    year-from (conj (str "from_publication_date:" year-from "-01-01"))
                    year-to (conj (str "to_publication_date:" year-to "-12-31")))
          params (cond-> {:search query
                          :group_by group-by}
                   (seq filters) (assoc :filter (string/join "," filters)))
          resp (http-get-with-retry "https://api.openalex.org/works" {:headers default-headers
                                                                      :query-params params})
          body (safe-json-parse (:body resp))]
      {:total (or (get-in body [:meta :count]) 0)
       :groups (or (:group_by body) [])})
    (catch Exception e
      (log-error "OpenAlex group_by error:" (.getMessage e))
      {:total 0 :groups []})))


;; ==========================================
;; Semantic Scholar API
;; ==========================================

(defn search-semantic-scholar
  "Search papers on Semantic Scholar using the provided query."
  [query & [page-size]]
  (try
    (log/info "Searching Semantic Scholar for query:" query)
    (let [url "https://api.semanticscholar.org/graph/v1/paper/search"
          api-key (env-var "SEMANTIC_SCHOLAR_API_KEY")
          headers (if api-key
                    (assoc default-headers "x-api-key" api-key)
                    default-headers)
          resp (http-get-with-retry url {:headers headers
                                         :query-params {:query query
                                                        :limit (or page-size 10)
                                                        :fields "title,authors,year,externalIds,citationCount,abstract,url,venue"}})
          body (safe-json-parse (:body resp))
          results (map (fn [item]
                         {:source "Semantic Scholar"
                          :id (:paperId item)
                          :title (:title item)
                          :doi (get-in item [:externalIds :DOI])
                          :year (parse-year (:year item))
                          :authors (map :name (:authors item))
                          :venue (:venue item)
                          :abstract (:abstract item)
                          :citation-count (or (:citationCount item) 0)
                          :url (:url item)})
                       (:data body))]
      (log/info "Semantic Scholar query returned" (count results) "results")
      results)
    (catch Exception e
      (log-error "Semantic Scholar search error:" (.getMessage e))
      [])))


(defn fetch-semantic-scholar-recommendations
  "Fetch paper recommendations from Semantic Scholar for a given paper-id."
  [paper-id]
  (try
    (log/info "Fetching Semantic Scholar recommendations for paper ID:" paper-id)
    (let [url (str "https://api.semanticscholar.org/recommendations/v1/papers/forpaper/" paper-id)
          api-key (env-var "SEMANTIC_SCHOLAR_API_KEY")
          headers (if api-key
                    (assoc default-headers "x-api-key" api-key)
                    default-headers)
          resp (http-get-with-retry url {:headers headers
                                         :query-params {:limit 10
                                                        :fields "title,authors,year,externalIds,citationCount,abstract,url,venue"}})
          body (safe-json-parse (:body resp))
          results (map (fn [item]
                         {:source "Semantic Scholar"
                          :id (:paperId item)
                          :title (:title item)
                          :doi (get-in item [:externalIds :DOI])
                          :year (parse-year (:year item))
                          :authors (map :name (:authors item))
                          :venue (:venue item)
                          :abstract (:abstract item)
                          :citation-count (or (:citationCount item) 0)
                          :url (:url item)})
                       (:recommendedPapers body))]
      (log/info "Semantic Scholar recommendations returned" (count results) "results")
      results)
    (catch Exception e
      (log-error "Semantic Scholar recommendations error:" (.getMessage e))
      [])))


;; ==========================================
;; Crossref API
;; ==========================================

(defn search-crossref
  "Search papers on Crossref using the provided query."
  [query & [page-size]]
  (try
    (log/info "Searching Crossref for query:" query)
    (let [url "https://api.crossref.org/works"
          resp (http-get-with-retry url {:headers default-headers
                                         :query-params {:query query
                                                        :rows (or page-size 10)}})
          body (safe-json-parse (:body resp))
          results (map (fn [item]
                         {:source "Crossref"
                          :id (:DOI item)
                          :title (first (:title item))
                          :doi (:DOI item)
                          :year (or (parse-year (get-in item [:published :date-parts 0 0]))
                                    (parse-year (get-in item [:issued :date-parts 0 0]))
                                    (parse-year (get-in item [:created :date-parts 0 0])))
                          :authors (map (fn [author]
                                          (str (:given author) " " (:family author)))
                                        (:author item))
                          :venue (first (:container-title item))
                          :citation-count (or (:is-referenced-by-count item) 0)})
                       (get-in body [:message :items]))]
      (log/info "Crossref query returned" (count results) "results")
      results)
    (catch Exception e
      (log-error "Crossref search error:" (.getMessage e))
      [])))


(defn fetch-citation-format
  "Resolve the citation details of a DOI in a specific citation format MIME type."
  [doi format-mime]
  (try
    (log/info "Fetching citation format" format-mime "for DOI:" doi)
    (let [clean-doi (string/replace doi #"https?://(dx\.)?doi\.org/" "")
          url (str "https://doi.org/" clean-doi)
          resp (http-get-with-retry url {:headers (assoc default-headers "Accept" format-mime)
                                         :follow-redirects true})]
      (:body resp))
    (catch Exception e
      (log/error e "Error fetching citation format")
      (str "Error fetching citation: " (.getMessage e)))))


;; ==========================================
;; arXiv API
;; ==========================================

(defn extract-child-content
  "Helper to extract content of a specific tag from a parsed XML entry."
  [entry tag-name]
  (first (mapcat :content (filter #(= (:tag %) tag-name) (:content entry)))))


(defn extract-authors
  "Helper to extract list of author names from a parsed arXiv XML entry."
  [entry]
  (let [authors (filter #(= (:tag %) :author) (:content entry))]
    (map (fn [a] (first (mapcat :content (filter #(= (:tag %) :name) (:content a))))) authors)))


(defn parse-arxiv-xml
  "Parse arXiv XML response string into tag maps."
  [xml-str]
  (try
    (let [parsed (xml/parse (ByteArrayInputStream. (.getBytes xml-str "UTF-8")))]
      (filter #(= (:tag %) :entry) (:content parsed)))
    (catch Exception e
      (log-error "Error parsing arXiv XML:" (.getMessage e))
      [])))


(defn search-arxiv
  "Search papers on arXiv using the export query API."
  [query & [page-size]]
  (try
    (log/info "Searching arXiv for query:" query)
    (let [url "https://export.arxiv.org/api/query"
          resp (http-get-with-retry url {:headers default-headers
                                         :query-params {:search_query (str "all:" query)
                                                        :max_results (or page-size 10)}})
          entries (parse-arxiv-xml (:body resp))
          results (map (fn [entry]
                         (let [id (extract-child-content entry :id)
                               title (extract-child-content entry :title)
                               summary (extract-child-content entry :summary)
                               published (extract-child-content entry :published)]
                           {:source "arXiv"
                            :id id
                            :title (when title (string/trim (string/replace title #"\n" " ")))
                            :doi nil
                            :year (parse-year published)
                            :authors (extract-authors entry)
                            :venue "arXiv"
                            :abstract (when summary (string/trim (string/replace summary #"\n" " ")))
                            :citation-count 0
                            :url id
                            :is-oa true
                            :oa-url id}))
                       entries)]
      (log/info "arXiv query returned" (count results) "results")
      results)
    (catch Exception e
      (log-error "arXiv search error:" (.getMessage e))
      [])))


;; ==========================================
;; PubMed API
;; ==========================================

(defn search-pubmed
  "Search papers on PubMed using esearch and esummary APIs."
  [query & [page-size]]
  (try
    (log/info "Searching PubMed for query:" query)
    (let [search-url "https://eutils.ncbi.nlm.nih.gov/entrez/eutils/esearch.fcgi"
          search-resp (http-get-with-retry search-url {:headers default-headers
                                                       :query-params {:db "pubmed"
                                                                      :term query
                                                                      :retmode "json"
                                                                      :retmax (or page-size 10)}})
          search-body (safe-json-parse (:body search-resp))
          ids (get-in search-body [:esearchresult :idlist])]
      (if (seq ids)
        (let [summary-url "https://eutils.ncbi.nlm.nih.gov/entrez/eutils/esummary.fcgi"
              summary-resp (http-get-with-retry summary-url {:headers default-headers
                                                             :query-params {:db "pubmed"
                                                                            :id (string/join "," ids)
                                                                            :retmode "json"}})
              summary-body (safe-json-parse (:body summary-resp))
              results (get-in summary-body [:result])
              parsed (keep (fn [id]
                             (let [doc (get results (keyword id))]
                               (when doc
                                 {:source "PubMed"
                                  :id id
                                  :title (:title doc)
                                  :doi (first (keep (fn [articleid]
                                                      (when (= (:idtype articleid) "doi")
                                                        (:value articleid)))
                                                    (:articleids doc)))
                                  :year (parse-year (:pubdate doc))
                                  :authors (map :name (:authors doc))
                                  :venue (:source doc)
                                  :abstract nil ; esummary does not contain full abstract
                                  :citation-count 0
                                  :url (str "https://pubmed.ncbi.nlm.nih.gov/" id "/")})))
                           ids)]
          (log/info "PubMed query returned" (count parsed) "results")
          parsed)
        (do
          (log/info "PubMed query returned 0 results")
          [])))
    (catch Exception e
      (log-error "PubMed search error:" (.getMessage e))
      [])))


;; ==========================================
;; Springer Nature API
;; ==========================================

(defn search-springer
  "Search papers on Springer Nature metadata API (requires SPRINGER_API_KEY)."
  [query & [page-size]]
  (if-let [api-key (env-var "SPRINGER_API_KEY")]
    (try
      (log/info "Searching Springer Nature for query:" query)
      (let [url "https://api.springernature.com/metadata/v1/json"
            resp (http-get-with-retry url {:headers default-headers
                                           :query-params {:q query
                                                          :api_key api-key
                                                          :p (or page-size 10)}})
            body (safe-json-parse (:body resp))
            results (map (fn [item]
                           {:source "Springer Nature"
                            :id (:doi item)
                            :title (:title item)
                            :doi (:doi item)
                            :year (parse-year (:publicationDate item))
                            :authors (map :creator (:creators item))
                            :venue (:publicationName item)
                            :abstract (:abstract item)
                            :citation-count 0
                            :is-oa (= (:openaccess item) "true")})
                         (:records body))]
        (log/info "Springer Nature query returned" (count results) "results")
        results)
      (catch Exception e
        (log-error "Springer search error:" (.getMessage e))
        []))
    (do
      (log/debug "Springer Nature search skipped: SPRINGER_API_KEY is not configured")
      [])))


;; ==========================================
;; Paper PDF/HTML Extraction & Summarization
;; ==========================================

(defn extract-pdf-text
  "Extract text content from raw PDF bytes using Apache PDFBox, handling encrypted and corrupt files."
  [bytes]
  (when (or (nil? bytes) (zero? (count ^bytes bytes)))
    (throw (ex-info "PDF response is empty (0 bytes)" {:type :pdf-empty})))
  (try
    (log/info "Extracting text from PDF document using PDFBox")
    (with-open [doc (PDDocument/load ^bytes bytes)]
      (when (.isEncrypted doc)
        (throw (ex-info "PDF is password-protected or encrypted and cannot be extracted"
                        {:type :pdf-encrypted})))
      (let [stripper (PDFTextStripper.)]
        (.getText stripper doc)))
    (catch InvalidPasswordException e
      (log/warn "PDF extraction blocked: password-protected or encrypted PDF -" (.getMessage e))
      (throw (ex-info (str "PDF is password-protected or encrypted: " (.getMessage e))
                      {:type :pdf-encrypted}
                      e)))
    (catch clojure.lang.ExceptionInfo e
      (throw e))
    (catch IOException e
      (log/warn "PDF extraction failed due to malformed or corrupted PDF:" (.getMessage e))
      (throw (ex-info (str "PDF appears malformed or corrupted: " (.getMessage e))
                      {:type :pdf-corrupt}
                      e)))
    (catch Exception e
      (log-error "Failed to parse PDF using PDFBox:" (.getMessage e))
      (throw (ex-info (str "PDF extraction failed: " (.getMessage e))
                      {:type :pdf-error}
                      e)))))


(defn extract-html-text
  "Extract text content from HTML string using Jsoup."
  [html-str]
  (try
    (log/info "Extracting text from HTML document using JSoup")
    (let [doc (Jsoup/parse html-str)]
      (-> doc .body .text))
    (catch Exception e
      (log-error "Failed to parse HTML using JSoup:" (.getMessage e))
      (throw e))))


(defn download-and-extract-paper
  "Download a paper from URL (PDF or HTML) and extract its plain text content."
  [url]
  (try
    (log/info "Downloading paper from URL:" url)
    (let [resp (http-get-with-retry url {:headers default-headers
                                         :as :byte-array
                                         :conn-timeout 15000
                                         :socket-timeout 15000
                                         :follow-redirects true})
          content-type (get-in resp [:headers "content-type"] "")
          content-type-lower (string/lower-case (or content-type ""))
          bytes (:body resp)]
      (cond
        (or (string/includes? content-type-lower "application/pdf")
            (string/ends-with? (string/lower-case url) ".pdf"))
        (do
          (log/info "Detected PDF content-type or URL pattern")
          (extract-pdf-text bytes))

        :else
        (do
          (log/info "Detected HTML content-type")
          (extract-html-text (String. bytes "UTF-8")))))
    (catch Exception e
      (log-error "Error downloading/extracting paper from" url ":" (.getMessage e))
      (throw e))))


(def ^:private standard-heading-pattern
  #"^(?i)(?:abstract|introduction|background|related work|prior work|methods|methodology|materials and methods|experimental(?: setup| results)?|results|evaluation|experiments|discussion|limitations|conclusion|conclusions|future work|acknowledg(?:e)?ments|references|bibliography|appendix(?:\s+[A-Z0-9]+)?)$")


(defn heading-line?
  "Return true if a trimmed line looks like an academic paper section heading."
  [line]
  (let [trimmed (string/trim (or line ""))]
    (and (not (string/blank? trimmed))
         (< (count trimmed) 80)
         (boolean
           (or (re-matches #"^(?:[0-9]+(?:\.[0-9]+)*\.?|[IVXLC]+\.)\s+[A-Z].*" trimmed)
               (re-matches #"^[A-Z][A-Z0-9\s,\.\-\:]{2,59}$" trimmed)
               (re-matches standard-heading-pattern trimmed))))))


(defn parse-paper-sections
  "Split extracted paper text into ordered {:heading :content} section maps."
  [text]
  (if (string/blank? text)
    []
    (let [lines (string/split-lines text)
          {:keys [sections current-heading current-lines]}
          (reduce (fn [{:keys [sections current-heading current-lines] :as state} raw-line]
                    (let [line (string/trim raw-line)]
                      (if (heading-line? line)
                        (let [body (string/trim (string/join "\n" current-lines))
                              next-sections (if (or current-heading (not (string/blank? body)))
                                              (conj sections {:heading (or current-heading "Preamble / Header")
                                                              :content body})
                                              sections)]
                          {:sections next-sections
                           :current-heading line
                           :current-lines []})
                        (update state :current-lines conj raw-line))))
                  {:sections [] :current-heading nil :current-lines []}
                  lines)
          final-body (string/trim (string/join "\n" current-lines))]
      (cond-> sections
        (or current-heading (not (string/blank? final-body)))
        (conj {:heading (or current-heading "Preamble / Header")
               :content final-body})))))


(defn summarize-text-fallback
  "Generate a local fallback layout summary from raw text if no LLM key is configured."
  [text]
  (log/info "Generating fallback structural summary (no LLM keys configured)")
  (let [lines (string/split-lines text)
        clean-lines (map string/trim lines)
        head (subs text 0 (min (count text) 6000))
        tail (if (> (count text) 6000)
               (subs text (- (count text) 4000))
               "")
        headings (->> clean-lines
                      (filter heading-line?)
                      (take 25))]
    (str "## Fallback Document Extraction (No LLM Key Configured)\n\n"
         "Configure `GEMINI_API_KEY`, `OPENAI_API_KEY`, or `ANTHROPIC_API_KEY` in the environment to get automated high-quality summary reports on the server.\n\n"
         "### Document Structure / Section Headings Found:\n"
         (if (empty? headings)
           "* No clear heading patterns found.\n"
           (string/join "\n" (map #(str "* " %) headings)))
         "\n\n### Paper Excerpt (First 6,000 characters):\n```text\n"
         head
         "\n```\n\n"
         (when (not (string/blank? tail))
           (str "### Paper Excerpt (Last 4,000 characters):\n```text\n"
                tail
                "\n```\n")))))
