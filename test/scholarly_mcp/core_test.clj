(ns scholarly-mcp.core-test
  (:require
    [clj-http.client :as http]
    [clojure.string :as string]
    [clojure.test :refer [is deftest testing]]
    [plumcp.core.api.mcp-server :as ms]
    [plumcp.core.deps.runtime :as rt]
    [scholarly-mcp.api :as api]
    [scholarly-mcp.core :as core]
    [scholarly-mcp.llm-api :as llm]
    [scholarly-mcp.tools :refer [deduplicate-papers format-paper-markdown extract-keywords valid-doi? valid-semantic-scholar-id? search-papers get-citations get-references search-author analyze-research-trends find-similar-papers retrieve-full-text compare-papers export-citations find-nature-papers-by-abstract build-literature-review summarize-paper inspect-paper-sections]])
  (:import
    (java.io
      ByteArrayOutputStream
      IOException
      StringWriter)
    (java.net
      ConnectException
      SocketTimeoutException
      UnknownHostException)
    (org.apache.pdfbox.pdmodel
      PDDocument
      PDPage
      PDPageContentStream)
    (org.apache.pdfbox.pdmodel.encryption
      AccessPermission
      StandardProtectionPolicy)
    (org.apache.pdfbox.pdmodel.font
      PDType1Font)
    (org.jsoup
      Jsoup)))


(deftest deduplication-test
  (testing "Deduplicating papers by DOI and title"
    (let [papers [{:title "A Great Paper" :doi "10.1234/abc" :citation-count 10}
                  {:title "a great paper" :doi "https://doi.org/10.1234/abc" :citation-count 20 :is-oa true :oa-url "http://oa.com"}
                  {:title "Another Paper" :doi nil}
                  {:title "another paper" :doi nil}]]
      (is (= 2 (count (deduplicate-papers papers))))
      (let [deduped (deduplicate-papers papers)
            first-paper (first (filter #(= (:doi %) "10.1234/abc") deduped))]
        (is (= 20 (:citation-count first-paper)))
        (is (:is-oa first-paper))))))


(deftest doi-cleanup-test
  (testing "DOI normalization"
    (is (= "10.1038/nature14539" (scholarly-mcp.tools/clean-doi "https://doi.org/10.1038/nature14539")))
    (is (= "10.1038/nature14539" (scholarly-mcp.tools/clean-doi "http://dx.doi.org/10.1038/nature14539")))
    (is (= "10.1038/nature14539" (scholarly-mcp.tools/clean-doi "10.1038/Nature14539")))))


(deftest abstract-reconstruction-test
  (testing "OpenAlex abstract inverted index reconstruction"
    (let [index {:The [0 5] :dog [1] :chased [2] :the [3] :cat [4]}]
      (is (= "The dog chased the cat The" (api/reconstruct-abstract index))))))


(deftest extract-keywords-test
  (testing "Lucene-based keyword extraction and stop word removal"
    (let [abstract "The quantum computer is a device that uses quantum mechanics to process information."
          keywords (extract-keywords abstract 3)
          kw-list (string/split keywords #" ")]
      (is (= 3 (count kw-list)))
      (is (string/includes? keywords "quantum"))
      (is (not (string/includes? keywords "the")))
      (is (not (string/includes? keywords "is")))
      (is (not (string/includes? keywords "that"))))))


(def mock-paper
  {:title "Mock Paper"
   :authors ["Alice" "Bob"]
   :year 2024
   :venue "Mock Nature Venue"
   :doi "10.1234/mock"
   :citation-count 42
   :is-oa true
   :oa-url "http://mock.com"
   :abstract "This is a mock paper abstract."})


(deftest tools-test
  (with-redefs [api/search-openalex (constantly [mock-paper])
                api/search-semantic-scholar (constantly [mock-paper])
                api/search-arxiv (constantly [mock-paper])
                api/search-pubmed (constantly [mock-paper])
                api/search-springer (constantly [mock-paper])
                api/fetch-openalex-by-doi (constantly mock-paper)
                api/fetch-citation-format (constantly "mock citation")
                http/get (constantly {:body "{\"results\": []}"})]

    (testing "search_papers tool"
      (let [res (search-papers {:query "test"})
            text (-> res :content first :text)]
        (is (string/includes? text "# Search Results for: test"))
        (is (string/includes? text "Mock Paper"))))

    (testing "get_citations tool"
      (let [res (get-citations {:doi "10.1234/mock"})
            text (-> res :content first :text)]
        (is (string/includes? text "Papers citing DOI"))))

    (testing "retrieve_full_text tool"
      (let [res (retrieve-full-text {:doi "10.1234/mock"})
            text (-> res :content first :text)]
        (is (string/includes? text "Paper Full-Text Lookup"))))

    (testing "compare_papers tool"
      (let [res (compare-papers {:dois "10.1234/mock,10.5678/mock"})
            text (-> res :content first :text)]
        (is (string/includes? text "Side-by-Side Paper Comparison"))))

    (testing "export_citations tool"
      (let [res (export-citations {:dois "10.1234/mock" :format "bibtex"})
            text (-> res :content first :text)]
        (is (string/includes? text "mock citation"))))

    (testing "find_nature_papers_by_abstract tool"
      (let [res (find-nature-papers-by-abstract {:abstract "some quantum computing abstract"})
            text (-> res :content first :text)]
        (is (string/includes? text "Related Nature Papers"))))

    (testing "build_literature_review tool"
      (let [res (build-literature-review {:query "test"})
            text (-> res :content first :text)]
        (is (string/includes? text "Literature Synthesis"))))))


(deftest tool-error-result-test
  (testing "Tool exceptions are marked as MCP errors"
    (with-redefs [api/search-openalex (fn [& _args]
                                        (throw (ex-info "boom" {})))
                  api/search-semantic-scholar (constantly [])
                  api/search-arxiv (constantly [])
                  api/search-pubmed (constantly [])
                  api/search-springer (constantly [])
                  api/search-crossref (constantly [])]
      (let [res (search-papers {:query "test"})
            text (-> res :content first :text)]
        (is (= true (:isError res)))
        (is (string/includes? text "Error searching papers: boom")))))

  (testing "Successful tool calls are not marked as MCP errors"
    (with-redefs [api/search-openalex (constantly [mock-paper])
                  api/search-semantic-scholar (constantly [])
                  api/search-arxiv (constantly [])
                  api/search-pubmed (constantly [])
                  api/search-springer (constantly [])
                  api/search-crossref (constantly [])]
      (let [res (search-papers {:query "test"})]
        (is (= false (:isError res)))))))


(deftest api-additional-functions-test
  (testing "search-crossref api function"
    (with-redefs [http/get (constantly {:body "{\"message\": {\"items\": []}}"})]
      (is (empty? (api/search-crossref "test")))))

  (testing "fetch-semantic-scholar-recommendations api function"
    (with-redefs [http/get (constantly {:body "{\"recommendedPapers\": []}"})]
      (is (empty? (api/fetch-semantic-scholar-recommendations "test-id"))))))


(defn generate-test-pdf
  [text]
  (with-open [doc (PDDocument.)]
    (let [page (PDPage.)]
      (.addPage doc page)
      (with-open [content (PDPageContentStream. doc page)]
        (.beginText content)
        (.setFont content PDType1Font/HELVETICA_BOLD 12)
        (.newLineAtOffset content 100 700)
        (.showText content text)
        (.endText content))
      (let [out (ByteArrayOutputStream.)]
        (.save doc out)
        (.toByteArray out)))))


(deftest paper-summarization-test
  (testing "PDF extraction"
    (let [pdf-bytes (generate-test-pdf "Hello PDF Parser")
          extracted (api/extract-pdf-text pdf-bytes)]
      (is (string/includes? extracted "Hello PDF Parser"))))

  (testing "HTML extraction"
    (let [html "<html><head><title>Ignored</title></head><body><p>This is a test paper full text.</p></body></html>"]
      (is (= "This is a test paper full text." (api/extract-html-text html)))))

  (testing "download-and-extract-paper routing"
    (with-redefs [http/get (fn [url _opts]
                             (cond
                               (string/includes? url "pdf")
                               {:headers {"content-type" "application/pdf"}
                                :body (generate-test-pdf "Mock PDF paper content")}

                               :else
                               {:headers {"content-type" "text/html"}
                                :body (.getBytes "<html><body>Mock HTML paper content</body></html>" "UTF-8")}))]
      (is (string/includes? (api/download-and-extract-paper "http://example.com/paper.pdf") "Mock PDF paper content"))
      (is (string/includes? (api/download-and-extract-paper "http://example.com/paper.html") "Mock HTML paper content"))))

  (testing "Fallback structural extraction formatting"
    (let [text "1. Introduction\nThis is paragraph one.\n2. Methodology\nThis is paragraph two."
          fallback-res (api/summarize-text-fallback text)]
      (is (string/includes? fallback-res "Fallback Document Extraction"))
      (is (string/includes? fallback-res "1. Introduction"))
      (is (string/includes? fallback-res "2. Methodology"))))

  (testing "summarize_paper tool - Fallback summary"
    (with-redefs [api/fetch-openalex-by-doi (constantly mock-paper)
                  api/download-and-extract-paper (constantly "1. Introduction\nPaper text content.")
                  api/env-var (constantly nil)]
      (let [res (summarize-paper {:doi "10.1234/mock"})
            text (-> res :content first :text)]
        (is (string/includes? text "Fallback Document Extraction"))
        (is (string/includes? text "1. Introduction")))))

  (testing "summarize_paper tool - Gemini summary"
    (with-redefs [api/fetch-openalex-by-doi (constantly mock-paper)
                  api/download-and-extract-paper (constantly "Paper text content.")
                  api/env-var (fn [name] (when (= name "GEMINI_API_KEY") "mock-gemini-key"))
                  http/post (constantly {:body "{\"candidates\": [{\"content\": {\"parts\": [{\"text\": \"Gemini Mocked Summary\"}]}}]}"})]
      (let [res (summarize-paper {:doi "10.1234/mock"})
            text (-> res :content first :text)]
        (is (= "Gemini Mocked Summary" text)))))

  (testing "summarize_paper tool - client sampling"
    (let [called-sampling? (atom false)]
      (with-redefs [api/fetch-openalex-by-doi (constantly mock-paper)
                    api/download-and-extract-paper (constantly "Paper text content.")
                    rt/has-session? (constantly true)
                    ms/get-client-capabilities (constantly {:sampling {}})
                    ms/send-request-to-client (fn [_context request _callback-context]
                                                (reset! called-sampling? true)
                                                (let [req-id (:id request)]
                                                  (future
                                                    (Thread/sleep 10)
                                                    (scholarly-mcp.tools/summarize-paper-callback
                                                      (rt/?>assoc {:content {:type "text", :text "Sampling Mocked Summary"}}
                                                                  @(requiring-resolve 'plumcp.core.deps.runtime/?request-id)
                                                                  req-id)))))]
        (let [res (summarize-paper {:doi "10.1234/mock"})
              text (-> res :content first :text)]
          (is @called-sampling?)
          (is (= "Sampling Mocked Summary" text)))))))

(deftest dedup-nil-citation-count-test
  (testing "Deduplication tolerates nil citation counts"
    (let [papers [{:title "A Great Paper" :doi "10.1234/abc" :citation-count nil}
                  {:title "a great paper" :doi "https://doi.org/10.1234/abc" :citation-count 20}]
          deduped (deduplicate-papers papers)]
      (is (= 1 (count deduped)))
      (is (= 20 (:citation-count (first deduped)))))))

(deftest format-paper-markdown-nil-fields-test
  (testing "Missing fields do not render as the literal string 'nil'"
    (let [md (format-paper-markdown {:title "Sparse Paper" :year nil :venue nil :citation-count nil})]
      (is (not (string/includes? md "nil")))
      (is (string/includes? md "* **Year:** ?"))
      (is (string/includes? md "**Venue:** Unknown"))
      (is (not (string/includes? md "**Authors:**")))
      (is (not (string/includes? md "**Citations:**"))))))

(deftest search-papers-nil-citation-count-test
  (testing "search_papers does not crash when a source returns nil citation counts"
    (with-redefs [api/search-openalex (constantly [{:title "OA Paper" :doi "10.1/oa" :citation-count 5}])
                  api/search-semantic-scholar (constantly [{:title "SS Nil Count Paper" :doi "10.1/ss" :citation-count nil}])
                  api/search-arxiv (constantly [])
                  api/search-pubmed (constantly [])
                  api/search-springer (constantly [])
                  api/search-crossref (constantly [])]
      (let [res (search-papers {:query "test"})
            text (-> res :content first :text)]
        (is (= false (:isError res)))
        (is (string/includes? text "SS Nil Count Paper"))
        (is (not (string/includes? text "nil")))))))

(deftest find-similar-papers-test
  (testing "find_similar_papers returns recommended papers formatted as markdown"
    (with-redefs [api/fetch-semantic-scholar-recommendations
                  (constantly [{:title "Similar One" :doi "10.2/sim1" :citation-count 30}
                               {:title "Similar Two" :doi "10.2/sim2" :citation-count nil}])]
      (let [res (find-similar-papers {:doi "10.1000/seed"})
            text (-> res :content first :text)]
        (is (= false (:isError res)))
        (is (string/includes? text "Similar One"))
        (is (string/includes? text "Similar Two"))
        (is (not (string/includes? text "nil"))))))

  (testing "find_similar_papers with a blank DOI returns a friendly message"
    (let [res (find-similar-papers {:doi ""})
          text (-> res :content first :text)]
      (is (= false (:isError res)))
      (is (string/includes? text "DOI cannot be empty.")))))

(deftest search-papers-filters-test
  (testing "year-from filters out older papers"
    (with-redefs [api/search-openalex (fn [_q _n] [{:title "Old Paper" :doi "10.3/old" :year 2015 :citation-count 5}])
                  api/search-semantic-scholar (constantly [{:title "New Paper" :doi "10.3/new" :year 2024 :citation-count 9}])
                  api/search-arxiv (constantly [])
                  api/search-pubmed (constantly [])
                  api/search-crossref (constantly [])
                  api/search-springer (constantly [])]
      (let [res (search-papers {:query "test" :year-from 2020})
            text (-> res :content first :text)]
        (is (= false (:isError res)))
        (is (string/includes? text "New Paper"))
        (is (not (string/includes? text "Old Paper"))))))

  (testing "oa-only keeps only open-access papers"
    (with-redefs [api/search-openalex (fn [_q _n] [{:title "Closed Paper" :doi "10.3/closed" :year 2024 :citation-count 5}])
                  api/search-semantic-scholar (constantly [{:title "OA Paper" :doi "10.3/oa" :year 2024 :is-oa true :oa-url "http://oa.example/paper" :citation-count 9}])
                  api/search-arxiv (constantly [])
                  api/search-pubmed (constantly [])
                  api/search-crossref (constantly [])
                  api/search-springer (constantly [])]
      (let [res (search-papers {:query "test" :oa-only true})
            text (-> res :content first :text)]
        (is (= false (:isError res)))
        (is (string/includes? text "OA Paper"))
        (is (not (string/includes? text "Closed Paper"))))))

  (testing "limit is passed through as the per-source page size"
    (let [seen (atom nil)]
      (with-redefs [api/search-openalex (fn [_q n] (reset! seen n) [])
                    api/search-semantic-scholar (constantly [])
                    api/search-arxiv (constantly [])
                    api/search-pubmed (constantly [])
                    api/search-crossref (constantly [])
                    api/search-springer (constantly [])]
        (search-papers {:query "test" :limit 7})
        (is (= 7 @seen))))))


(deftest get-citations-sorting-test
  (testing "get_citations sorts citing papers by citation count and tolerates nil counts"
    (with-redefs [http/get (constantly {:body "{\"results\": [{\"title\": \"Low Cited\", \"cited_by_count\": 1}, {\"title\": \"High Cited\", \"cited_by_count\": 500}, {\"title\": \"Nil Count\"}]}"})]
      (let [res (get-citations {:doi "10.1234/mock"})
            text (-> res :content first :text)
            high-pos (.indexOf text "High Cited")
            low-pos (.indexOf text "Low Cited")
            nil-pos (.indexOf text "Nil Count")]
        (is (= false (:isError res)))
        (is (not (string/includes? text "nil")))
        (is (< high-pos low-pos nil-pos))))))


(deftest nature-tool-openalex-filter-test
  (testing "find_nature_papers_by_abstract passes an OpenAlex source filter instead of free-text 'venue:Nature'"
    (let [oa-args (atom nil)]
      (with-redefs [api/search-openalex (fn [& args]
                                          (reset! oa-args args)
                                          [])
                    api/search-semantic-scholar (constantly [{:title "Nature Mock" :doi "10.4/nat" :venue "Nature" :citation-count 5}])]
        (let [res (find-nature-papers-by-abstract {:abstract "some quantum computing abstract"})
              text (-> res :content first :text)]
          (is (= false (:isError res)))
          (is (string/includes? text "Nature Mock"))
          (is (not (string/includes? (first @oa-args) "venue:")))
          (is (= "primary_location.source.display_name.search:nature"
                 (:filter (nth @oa-args 2)))))))))


(deftest get-references-test
  (testing "fetch-openalex-references resolves referenced_works in a batch query"
    (let [calls (atom [])]
      (with-redefs [http/get (fn [url opts]
                               (swap! calls conj [url opts])
                               (if (string/includes? url "works/https://doi.org/")
                                 {:body "{\"referenced_works\": [\"https://openalex.org/W111\", \"https://openalex.org/W222\"]}"}
                                 {:body "{\"results\": [{\"id\": \"https://openalex.org/W222\", \"title\": \"Foundational Paper\", \"publication_year\": 2018, \"cited_by_count\": 1200, \"doi\": \"https://doi.org/10.1000/found\"}]}"}))]
        (let [refs (api/fetch-openalex-references "https://doi.org/10.1234/seed" 10)]
          (is (= 1 (count refs)))
          (is (= "Foundational Paper" (:title (first refs))))
          (is (= 1200 (:citation-count (first refs))))
          (is (= "ids.openalex:W111|W222" (get-in (second @calls) [1 :query-params :filter])))))))

  (testing "fetch-openalex-references skips batch call when referenced_works is empty"
    (let [call-count (atom 0)]
      (with-redefs [http/get (fn [_url _opts]
                               (swap! call-count inc)
                               {:body "{\"referenced_works\": []}"})]
        (is (empty? (api/fetch-openalex-references "10.1234/empty")))
        (is (= 1 @call-count)))))

  (testing "get_references formats sorted references and handles blank DOI"
    (let [blank-res (get-references {:doi "  "})]
      (is (= false (:isError blank-res)))
      (is (string/includes? (-> blank-res :content first :text) "DOI cannot be empty.")))
    (with-redefs [api/fetch-openalex-references
                  (constantly [{:title "Paper Low" :doi "10.1/low" :citation-count 5}
                               {:title "Paper High" :doi "10.1/high" :citation-count 500}])]
      (let [res (get-references {:doi "10.1234/seed"})
            text (-> res :content first :text)]
        (is (= false (:isError res)))
        (is (string/includes? text "# References cited by DOI: 10.1234/seed"))
        (is (< (.indexOf text "Paper High") (.indexOf text "Paper Low")))))))


(deftest search-author-test
  (testing "search-openalex-author detects ORCID and OpenAlex IDs vs name queries"
    (let [called-urls (atom [])]
      (with-redefs [http/get (fn [url _opts]
                               (swap! called-urls conj url)
                               (if (string/includes? url "/authors/")
                                 {:body "{\"id\": \"https://openalex.org/A123\", \"display_name\": \"Ada Lovelace\", \"orcid\": \"https://orcid.org/0000-0002-1825-0097\", \"works_count\": 10, \"cited_by_count\": 5000, \"summary_stats\": {\"h_index\": 9, \"i10_index\": 8}, \"last_known_institutions\": [{\"display_name\": \"Analytical Engine Lab\"}], \"topics\": [{\"display_name\": \"Computing\"}]}"}
                                 {:body "{\"results\": [{\"id\": \"https://openalex.org/A999\", \"display_name\": \"Alan Turing\", \"works_count\": 20, \"cited_by_count\": 9000}]}"}))]
        (let [by-orcid (api/search-openalex-author "0000-0002-1825-0097")
              by-id (api/search-openalex-author "A123")
              by-name (api/search-openalex-author "Alan Turing")]
          (is (= "https://api.openalex.org/authors/https://orcid.org/0000-0002-1825-0097" (first @called-urls)))
          (is (= "https://api.openalex.org/authors/A123" (second @called-urls)))
          (is (= "https://api.openalex.org/authors" (nth @called-urls 2)))
          (is (= "Ada Lovelace" (:name (first by-orcid))))
          (is (= 9 (:h-index (first by-id))))
          (is (= "Alan Turing" (:name (first by-name))))))))

  (testing "search_author renders profile metrics, top works, and disambiguation candidates"
    (let [blank-res (search-author {:query ""})]
      (is (= false (:isError blank-res)))
      (is (string/includes? (-> blank-res :content first :text) "Author query cannot be empty.")))
    (with-redefs [api/search-openalex-author
                  (constantly [{:id "https://openalex.org/A123"
                                :name "Geoffrey Hinton"
                                :orcid "https://orcid.org/0000-0001-0000-0000"
                                :affiliations ["University of Toronto"]
                                :works-count 300
                                :cited-by-count 800000
                                :h-index 180
                                :i10-index 280
                                :topics ["Deep Learning" "Neural Networks"]}
                               {:id "https://openalex.org/A456"
                                :name "G. Hinton"
                                :affiliations ["Other Institute"]
                                :cited-by-count 42}])
                  api/fetch-author-works
                  (constantly [{:title "ImageNet Classification" :year 2012 :citation-count 150000 :doi "10.1/alexnet"}])]
      (let [res (search-author {:query "Geoffrey Hinton" :limit 5})
            text (-> res :content first :text)]
        (is (= false (:isError res)))
        (is (string/includes? text "# Author Profile: Geoffrey Hinton"))
        (is (string/includes? text "**h-index:** 180"))
        (is (string/includes? text "University of Toronto"))
        (is (string/includes? text "ImageNet Classification"))
        (is (string/includes? text "## Other Matching Authors"))
        (is (string/includes? text "G. Hinton"))))))


(deftest analyze-research-trends-test
  (testing "fetch-openalex-group-by passes year filter bounds and parses meta.count"
    (let [seen-params (atom nil)]
      (with-redefs [http/get (fn [_url opts]
                               (reset! seen-params (:query-params opts))
                               {:body "{\"meta\": {\"count\": 420}, \"group_by\": [{\"key\": \"2024\", \"key_display_name\": \"2024\", \"count\": 120}]}"})]
        (let [res (api/fetch-openalex-group-by "graph rag" "publication_year" 2020 2025)]
          (is (= 420 (:total res)))
          (is (= 1 (count (:groups res))))
          (is (= "from_publication_date:2020-01-01,to_publication_date:2025-12-31" (:filter @seen-params)))))))

  (testing "analyze_research_trends formats yearly sparklines, OA percentage, and top venues"
    (let [blank-res (analyze-research-trends {:query ""})]
      (is (= false (:isError blank-res)))
      (is (string/includes? (-> blank-res :content first :text) "Query cannot be empty.")))
    (with-redefs [api/fetch-openalex-group-by
                  (fn [_query group-by & _bounds]
                    (case group-by
                      "publication_year"
                      {:total 100
                       :groups [{:key "2023" :key_display_name "2023" :count 25}
                                {:key "2024" :key_display_name "2024" :count 75}]}
                      "primary_location.source.id"
                      {:total 100
                       :groups [{:key "S1" :key_display_name "NeurIPS" :count 40}
                                {:key "S2" :key_display_name "arXiv" :count 60}]}
                      "open_access.is_oa"
                      {:total 100
                       :groups [{:key "true" :key_display_name "true" :count 65}
                                {:key "false" :key_display_name "false" :count 35}]}))]
      (let [res (analyze-research-trends {:query "retrieval augmented generation" :year-from 2023 :year-to 2024})
            text (-> res :content first :text)]
        (is (= false (:isError res)))
        (is (string/includes? text "# Research Trends: retrieval augmented generation (2023–2024)"))
        (is (string/includes? text "**Total Matching Works:** 100"))
        (is (string/includes? text "**Open Access Share:** 65 / 100 (65.0%)"))
        (is (string/includes? text "**Peak Year (in window):** 2024 (75 works)"))
        (is (string/includes? text "**arXiv** — 60 works"))
        (is (string/includes? text "**NeurIPS** — 40 works"))))))


(def sample-full-paper-text
  (str "My Great Paper Title\n"
       "Abstract\n"
       "We study hybrid retrieval over scientific literature.\n\n"
       "1. Introduction\n"
       "Background on scholarly search and citation graphs.\n\n"
       "2. Methodology\n"
       "We trained a dense retriever with batch size 64 and AdamW optimizer.\n\n"
       "3. Limitations\n"
       "Evaluation was restricted to English open-access preprints.\n\n"
       "References\n"
       "[1] Vaswani et al. 2017."))


(deftest inspect-paper-sections-test
  (testing "parse-paper-sections splits paper into ordered sections"
    (let [sections (api/parse-paper-sections sample-full-paper-text)
          headings (mapv :heading sections)]
      (is (= ["Preamble / Header" "Abstract" "1. Introduction" "2. Methodology" "3. Limitations" "References"]
             headings))
      (is (string/includes? (:content (nth sections 3)) "AdamW optimizer"))))

  (testing "inspect_paper_sections returns outline, section content, and Lucene passage search"
    (let [blank-res (inspect-paper-sections {})]
      (is (= false (:isError blank-res)))
      (is (string/includes? (-> blank-res :content first :text) "Either 'doi' or 'url' must be provided.")))
    (with-redefs [api/fetch-openalex-by-doi (constantly mock-paper)
                  api/download-and-extract-paper (constantly sample-full-paper-text)]
      (let [outline-res (inspect-paper-sections {:doi "10.1234/mock"})
            outline-txt (-> outline-res :content first :text)
            method-res (inspect-paper-sections {:doi "10.1234/mock" :section "method"})
            method-txt (-> method-res :content first :text)
            missing-res (inspect-paper-sections {:doi "10.1234/mock" :section "appendix"})
            missing-txt (-> missing-res :content first :text)
            search-res (inspect-paper-sections {:url "http://mock.com/paper.pdf" :query "AdamW optimizer batch size"})
            search-txt (-> search-res :content first :text)]
        (is (= false (:isError outline-res)))
        (is (string/includes? outline-txt "# Paper Section Outline"))
        (is (string/includes? outline-txt "**2. Methodology**"))
        (is (string/includes? method-txt "## 2. Methodology"))
        (is (string/includes? method-txt "batch size 64"))
        (is (not (string/includes? method-txt "Vaswani")))
        (is (string/includes? missing-txt "# Section Not Found: \"appendix\""))
        (is (string/includes? search-txt "# Paper Passage Search"))
        (is (string/includes? search-txt "Section: 2. Methodology"))
        (is (string/includes? search-txt "AdamW optimizer"))))))


(deftest rate-limit-retry-backoff-test
  (testing "http-get-with-retry retries HTTP 429 with exponential backoff and succeeds"
    (let [attempts (atom 0)
          sleeps (atom [])]
      (with-redefs [api/retry-sleep (fn [ms] (swap! sleeps conj ms))
                    http/get (fn [_url _opts]
                               (let [n (swap! attempts inc)]
                                 (if (< n 3)
                                   (throw (ex-info "Rate limited" {:status 429 :headers {}}))
                                   {:status 200 :body "{\"ok\": true}"})))]
        (let [resp (api/http-get-with-retry "https://api.example.org/works" {})]
          (is (= 3 @attempts))
          (is (= [1000 2000] @sleeps))
          (is (= "{\"ok\": true}" (:body resp)))))))

  (testing "http-get-with-retry respects Retry-After header and rethrows after max retries"
    (let [attempts (atom 0)
          sleeps (atom [])]
      (with-redefs [api/retry-sleep (fn [ms] (swap! sleeps conj ms))
                    http/get (fn [_url _opts]
                               (swap! attempts inc)
                               (throw (ex-info "Too Many Requests" {:status 429 :headers {"retry-after" "3"}})))]
        (binding [api/*retry-delays-ms* [500 1000]]
          (is (thrown-with-msg? clojure.lang.ExceptionInfo #"Too Many Requests"
                                (api/http-get-with-retry "https://api.example.org/works" {})))
          (is (= 3 @attempts))
          (is (= [3000 3000] @sleeps)))))))


(deftest date-parsing-test
  (testing "parse-year handles heterogeneous formats via java.time and regex fallback"
    (is (= 2024 (api/parse-year "2024")))
    (is (= 2024 (api/parse-year "2024-05")))
    (is (= 2024 (api/parse-year "2024-05-19")))
    (is (= 2024 (api/parse-year "2024-05-19T12:34:56Z")))
    (is (= 2024 (api/parse-year "15-03-2024")))
    (is (= 2024 (api/parse-year "2024/03/15")))
    (is (= 2024 (api/parse-year "2024 Jan 15")))
    (is (= 2024 (api/parse-year "2024 Jan")))
    (is (= 2024 (api/parse-year "Mar 2024")))
    (is (= 2023 (api/parse-year "2023 Jan-Feb")))
    (is (= 2022 (api/parse-year 2022)))
    (is (nil? (api/parse-year "ab")))
    (is (nil? (api/parse-year "")))
    (is (nil? (api/parse-year nil)))))


(defn generate-encrypted-test-pdf
  [text]
  (with-open [doc (PDDocument.)]
    (let [page (PDPage.)]
      (.addPage doc page)
      (with-open [content (PDPageContentStream. doc page)]
        (.beginText content)
        (.setFont content PDType1Font/HELVETICA_BOLD 12)
        (.newLineAtOffset content 100 700)
        (.showText content text)
        (.endText content))
      (let [policy (StandardProtectionPolicy. "owner-pass" "user-pass" (AccessPermission.))]
        (.protect doc policy)
        (let [out (ByteArrayOutputStream.)]
          (.save doc out)
          (.toByteArray out))))))


(deftest pdf-robustness-test
  (testing "extract-pdf-text classifies empty, corrupted, and encrypted PDFs cleanly"
    (try
      (api/extract-pdf-text (byte-array 0))
      (is false "Expected exception for empty PDF")
      (catch clojure.lang.ExceptionInfo e
        (is (= :pdf-empty (:type (ex-data e))))))

    (try
      (api/extract-pdf-text (.getBytes "not actually a pdf" "UTF-8"))
      (is false "Expected exception for corrupted PDF")
      (catch clojure.lang.ExceptionInfo e
        (is (= :pdf-corrupt (:type (ex-data e))))))

    (let [enc-bytes (generate-encrypted-test-pdf "Secret PDF")]
      (try
        (api/extract-pdf-text enc-bytes)
        (is false "Expected exception for encrypted PDF")
        (catch clojure.lang.ExceptionInfo e
          (is (= :pdf-encrypted (:type (ex-data e)))))))))


(deftest doi-validation-test
  (testing "valid-doi? and valid-semantic-scholar-id? validate formats accurately"
    (is (valid-doi? "10.1038/nature12373"))
    (is (valid-doi? "https://doi.org/10.1145/3703155"))
    (is (not (valid-doi? "10.1/short")))
    (is (not (valid-doi? "not-a-doi")))
    (is (not (valid-doi? "12345")))
    (is (valid-semantic-scholar-id? "649def34f8be52c8b66281af98ae884c09aef38b"))
    (is (valid-semantic-scholar-id? "arXiv:2101.00001"))
    (is (not (valid-semantic-scholar-id? "not-an-id"))))

  (testing "Tools reject invalid DOIs without making network requests"
    (let [called? (atom false)]
      (with-redefs [http/get (fn [& _] (reset! called? true) {:body "{}"})
                    api/fetch-openalex-by-doi (fn [& _] (reset! called? true) nil)
                    api/fetch-openalex-references (fn [& _] (reset! called? true) [])
                    api/fetch-semantic-scholar-recommendations (fn [& _] (reset! called? true) [])
                    api/fetch-citation-format (fn [& _] (reset! called? true) "")]
        (doseq [res [(get-citations {:doi "not-a-doi"})
                     (get-references {:doi "10.1/bad"})
                     (find-similar-papers {:doi "bad-id"})
                     (retrieve-full-text {:doi "xyz"})
                     (compare-papers {:dois "10.1038/nature12373,bad-doi"})
                     (export-citations {:dois "bad-doi"})
                     (summarize-paper {:doi "bad-doi"})
                     (inspect-paper-sections {:doi "bad-doi"})]]
          (is (= true (:isError res)))
          (is (string/includes? (-> res :content first :text) "Invalid")))
        (is (not @called?))))))


(deftest source-of-truth-and-attribution-test
  (testing "deduplicate-papers enforces source-of-truth hierarchy across DOI and title merges"
    (let [papers [{:source "Semantic Scholar"
                   :title "Conflicting Study"
                   :doi "10.1000/sot"
                   :year 2022
                   :authors ["A. Researcher" "B. Coauthor"]
                   :venue "S2 Venue"
                   :abstract "Rich S2 abstract."
                   :citation-count 15}
                  {:source "Crossref"
                   :title "Conflicting Study (Authoritative)"
                   :doi "https://doi.org/10.1000/sot"
                   :year 2023
                   :authors ["A. R."]
                   :venue "Nature Machine Intelligence"
                   :citation-count 10}
                  {:source "OpenAlex"
                   :title "No DOI Match"
                   :doi nil
                   :year 2021
                   :citation-count 5}
                  {:source "Semantic Scholar"
                   :title "no doi match!"
                   :doi nil
                   :year 2020
                   :abstract "Recovered abstract"
                   :citation-count 8}]
          deduped (deduplicate-papers papers)
          sot-paper (first (filter #(= "10.1000/sot" (scholarly-mcp.tools/clean-doi (:doi %))) deduped))
          title-paper (first (filter #(string/includes? (:title %) "No DOI") deduped))]
      (is (= 2 (count deduped)))
      (is (= 2023 (:year sot-paper)))
      (is (= "Conflicting Study (Authoritative)" (:title sot-paper)))
      (is (= ["A. Researcher" "B. Coauthor"] (:authors sot-paper)))
      (is (= "Rich S2 abstract." (:abstract sot-paper)))
      (is (= "Crossref" (get-in sot-paper [:field-sources :year])))
      (is (= "Semantic Scholar" (get-in sot-paper [:field-sources :authors])))
      (is (= 2021 (:year title-paper)))
      (is (= "Recovered abstract" (:abstract title-paper)))
      (is (= 8 (:citation-count title-paper)))))

  (testing "compare_papers explicitly attributes missing fields to their source"
    (with-redefs [api/fetch-openalex-by-doi
                  (fn [doi]
                    (if (string/includes? doi "10.1000")
                      {:source "OpenAlex" :title "Complete Paper" :authors ["Alice"] :year 2024 :venue "Nature" :citation-count 10 :is-oa true :abstract "Full abstract."}
                      {:source "OpenAlex" :title "Sparse Paper" :authors [] :year nil :venue nil :citation-count 0 :is-oa false :abstract nil}))]
      (let [res (compare-papers {:dois "10.1000/a,10.2000/b"})
            text (-> res :content first :text)]
        (is (= false (:isError res)))
        (is (string/includes? text "_Missing (not in OpenAlex)_"))
        (is (string/includes? text "_No abstract available (missing from OpenAlex)._"))
        (is (string/includes? text "*Source: OpenAlex*"))))))


(deftest descriptive-error-context-test
  (testing "Tools surface HTTP status codes and network/PDF failure causes in error responses"
    (with-redefs [api/fetch-openalex-by-doi (fn [_] (throw (ex-info "Too Many Requests" {:status 429})))]
      (let [res (retrieve-full-text {:doi "10.1038/nature12373"})
            text (-> res :content first :text)]
        (is (= true (:isError res)))
        (is (string/includes? text "HTTP 429"))))

    (with-redefs [api/search-openalex (fn [& _] (throw (SocketTimeoutException. "read timed out")))
                  api/search-semantic-scholar (constantly [])
                  api/search-arxiv (constantly [])
                  api/search-pubmed (constantly [])
                  api/search-springer (constantly [])
                  api/search-crossref (constantly [])]
      (let [res (search-papers {:query "test"})
            text (-> res :content first :text)]
        (is (= true (:isError res)))
        (is (string/includes? text "Network timeout"))))))


(deftest core-main-test
  (testing "-main prints startup banner and launches stdio MCP server"
    (let [captured (atom nil)
          err-writer (StringWriter.)]
      (with-redefs [ms/run-mcp-server (fn [opts] (reset! captured opts))]
        (binding [*err* err-writer]
          (core/-main)))
      (is (string/includes? (str err-writer) "Starting Scholarly MCP Server on stdio..."))
      (is (= core/info (:info @captured)))
      (is (= :stdio (:transport @captured)))
      (is (seq (:vars @captured))))))


(deftest llm-api-full-coverage-test
  (testing "call-gemini-summary handles empty content and exceptions"
    (with-redefs [http/post (constantly {:body "{}"})]
      (is (string/includes? (llm/call-gemini-summary "paper" "k") "empty content")))
    (with-redefs [http/post (fn [_ _] (throw (ex-info "gemini boom" {})))]
      (is (string/includes? (llm/call-gemini-summary "paper" "k") "Gemini summary failed: gemini boom"))))

  (testing "call-openai-summary handles success, empty content, and exceptions"
    (with-redefs [http/post (constantly {:body "{\"choices\": [{\"message\": {\"content\": \"OpenAI Summary\"}}]}"})]
      (is (= "OpenAI Summary" (llm/call-openai-summary "paper" "k"))))
    (with-redefs [http/post (constantly {:body "{}"})]
      (is (string/includes? (llm/call-openai-summary "paper" "k") "empty content")))
    (with-redefs [http/post (fn [_ _] (throw (ex-info "openai boom" {})))]
      (is (string/includes? (llm/call-openai-summary "paper" "k") "OpenAI summary failed: openai boom"))))

  (testing "call-anthropic-summary handles success, empty content, and exceptions"
    (with-redefs [http/post (constantly {:body "{\"content\": [{\"text\": \"Anthropic Summary\"}]}"})]
      (is (= "Anthropic Summary" (llm/call-anthropic-summary "paper" "k"))))
    (with-redefs [http/post (constantly {:body "{}"})]
      (is (string/includes? (llm/call-anthropic-summary "paper" "k") "empty content")))
    (with-redefs [http/post (fn [_ _] (throw (ex-info "anthropic boom" {})))]
      (is (string/includes? (llm/call-anthropic-summary "paper" "k") "Anthropic summary failed: anthropic boom")))))


(deftest api-helpers-and-resilience-test
  (testing "log-error, safe-json-parse, retry-sleep, and response-map 429 retries"
    (let [err-writer (StringWriter.)]
      (binding [*err* err-writer]
        (api/log-error "err" "detail"))
      (is (string/includes? (str err-writer) "err detail")))
    (is (nil? (api/safe-json-parse "{not-json")))
    (api/retry-sleep 0)
    (is (nil? (api/parse-year 999)))
    (is (= 2024 (api/parse-year "2024-05-19T12:34:56+02:00[Europe/Paris]")))

    (let [attempts (atom 0)
          sleeps (atom [])]
      (with-redefs [api/retry-sleep (fn [ms] (swap! sleeps conj ms))
                    http/get (fn [_ _]
                               (if (= 1 (swap! attempts inc))
                                 {:status 429 :headers {"Retry-After" "not-a-num"}}
                                 {:status 200 :body "{\"ok\": true}"}))
                    http/post (fn [_ _]
                                {:status 200 :body "{\"posted\": true}"})]
        (is (= "{\"ok\": true}" (:body (api/http-get-with-retry "https://example.org" {}))))
        (is (= [1000] @sleeps))
        (is (= "{\"posted\": true}" (:body (api/http-post-with-retry "https://example.org" {}))))))

    (with-redefs [api/retry-sleep (constantly nil)
                  http/get (constantly {:status 429 :headers {:retry-after 1}})]
      (binding [api/*retry-delays-ms* [10]]
        (is (thrown-with-msg? clojure.lang.ExceptionInfo #"Rate limit exceeded"
                              (api/http-get-with-retry "https://example.org" {})))))))


(deftest api-clients-full-coverage-test
  (testing "OpenAlex client functions and error paths"
    (with-redefs [http/get (constantly {:body "{\"results\": [{\"id\": \"W1\", \"title\": \"OA Work\", \"publication_year\": 2024, \"authorships\": [{\"author\": {\"display_name\": \"Ada\"}}], \"primary_location\": {\"source\": {\"display_name\": \"Nature\"}}, \"abstract_inverted_index\": {\"Hello\": [0]}, \"cited_by_count\": 5, \"open_access\": {\"is_oa\": true, \"oa_url\": \"http://oa\"}}]}"})]
      (let [res (api/search-openalex "quantum")]
        (is (= 1 (count res)))
        (is (= "OA Work" (:title (first res)))))
      (is (= 1 (count (api/fetch-openalex-citations "10.1234/test" 5))))
      (is (= 1 (count (api/fetch-author-works "https://openalex.org/A1" 5)))))

    (with-redefs [http/get (fn [_ _] (throw (ex-info "oa down" {})))]
      (is (empty? (api/search-openalex "q")))
      (is (nil? (api/fetch-openalex-by-doi "10.1234/a")))
      (is (empty? (api/fetch-openalex-references "10.1234/a")))
      (is (empty? (api/search-openalex-author "Ada")))
      (is (empty? (api/fetch-author-works "A1")))
      (is (= {:total 0 :groups []} (api/fetch-openalex-group-by "q" "publication_year"))))

    (with-redefs [http/get (constantly {:body "{\"id\": \"W1\", \"title\": \"Found\"}"})]
      (is (= "Found" (:title (api/fetch-openalex-by-doi "10.1234/found")))))
    (with-redefs [http/get (constantly {:body "null"})]
      (is (nil? (api/fetch-openalex-by-doi "10.1234/missing"))))

    (with-redefs [http/get (constantly {:body "{}"})]
      (is (empty? (api/search-openalex-author "A999")))
      (is (= {:total 0 :groups []} (api/fetch-openalex-group-by "q" "publication_year" nil 2024))))

    (with-redefs [http/get (constantly {:body "{\"id\": \"https://openalex.org/A1\", \"display_name\": \"Fallback Inst\", \"last_known_institution\": {\"display_name\": \"MIT\"}}"})]
      (let [a (first (api/search-openalex-author "A1"))]
        (is (= ["MIT"] (:affiliations a)))
        (is (= 0 (:works-count a))))))

  (testing "Semantic Scholar, Crossref, arXiv, PubMed, and Springer clients"
    (with-redefs [api/env-var (fn [k] (when (= k "SEMANTIC_SCHOLAR_API_KEY") "s2-key"))
                  http/get (constantly {:body "{\"data\": [{\"paperId\": \"P1\", \"title\": \"S2 Paper\", \"externalIds\": {\"DOI\": \"10.1000/s2\"}, \"year\": 2024, \"authors\": [{\"name\": \"Bob\"}], \"venue\": \"ICML\", \"abstract\": \"Abs\", \"citationCount\": 3, \"url\": \"http://s2\"}], \"recommendedPapers\": [{\"paperId\": \"P2\", \"title\": \"Rec Paper\", \"year\": 2023}]}"})]
      (is (= "S2 Paper" (:title (first (api/search-semantic-scholar "test")))))
      (is (= "Rec Paper" (:title (first (api/fetch-semantic-scholar-recommendations "P1"))))))

    (with-redefs [api/env-var (constantly nil)
                  http/get (fn [_ _] (throw (ex-info "s2 down" {})))]
      (is (empty? (api/search-semantic-scholar "test")))
      (is (empty? (api/fetch-semantic-scholar-recommendations "P1"))))

    (with-redefs [http/get (constantly {:body "{\"message\": {\"items\": [{\"DOI\": \"10.1000/cr\", \"title\": [\"CR Paper\"], \"created\": {\"date-parts\": [[2021]]}, \"author\": [{\"given\": \"Jane\", \"family\": \"Doe\"}], \"container-title\": [\"Science\"], \"is-referenced-by-count\": 7}]}}"})]
      (let [cr (first (api/search-crossref "test"))]
        (is (= "CR Paper" (:title cr)))
        (is (= ["Jane Doe"] (:authors cr)))
        (is (= 2021 (:year cr)))))

    (with-redefs [http/get (fn [_ _] (throw (ex-info "cr down" {})))]
      (is (empty? (api/search-crossref "test"))))

    (with-redefs [http/get (constantly {:body "@article{k, title={T}}"})]
      (is (string/includes? (api/fetch-citation-format "10.1000/x" "application/x-bibtex") "@article")))
    (with-redefs [http/get (fn [_ _] (throw (ex-info "doi down" {})))]
      (is (string/includes? (api/fetch-citation-format "10.1000/x" "application/x-bibtex") "Error fetching citation: doi down")))

    (let [arxiv-xml "<feed><entry><id>http://arxiv.org/abs/2401.0001</id><title>ArXiv\n Title</title><summary>Sum\n mary</summary><published>2024-01-01T00:00:00Z</published><author><name>Alice</name></author></entry></feed>"]
      (with-redefs [http/get (constantly {:body arxiv-xml})]
        (let [ax (first (api/search-arxiv "test"))]
          (is (= "ArXiv  Title" (:title ax)))
          (is (= 2024 (:year ax)))
          (is (= ["Alice"] (:authors ax)))))
      (is (empty? (api/parse-arxiv-xml "<broken-xml")))
      (with-redefs [http/get (fn [_ _] (throw (ex-info "arxiv down" {})))]
        (is (empty? (api/search-arxiv "test")))))

    (with-redefs [http/get (fn [url _]
                             (if (string/includes? url "esearch")
                               {:body "{\"esearchresult\": {\"idlist\": [\"123\", \"999\"]}}"}
                               {:body "{\"result\": {\"123\": {\"title\": \"PM Paper\", \"pubdate\": \"2023 Mar\", \"authors\": [{\"name\": \"Lee\"}], \"source\": \"BMJ\", \"articleids\": [{\"idtype\": \"other\", \"value\": \"x\"}, {\"idtype\": \"doi\", \"value\": \"10.1000/pm\"}]}}}"})) ]
      (let [pm (api/search-pubmed "test")]
        (is (= 1 (count pm)))
        (is (= "10.1000/pm" (:doi (first pm))))))
    (with-redefs [http/get (constantly {:body "{\"esearchresult\": {\"idlist\": []}}"})]
      (is (empty? (api/search-pubmed "none"))))
    (with-redefs [http/get (fn [_ _] (throw (ex-info "pm down" {})))]
      (is (empty? (api/search-pubmed "test"))))

    (with-redefs [api/env-var (constantly nil)]
      (is (empty? (api/search-springer "test"))))
    (with-redefs [api/env-var (constantly "sp-key")
                  http/get (constantly {:body "{\"records\": [{\"doi\": \"10.1000/sp\", \"title\": \"SP Paper\", \"publicationDate\": \"2024-02-01\", \"creators\": [{\"creator\": \"Kim\"}], \"publicationName\": \"Nature\", \"abstract\": \"Abs\", \"openaccess\": \"true\"}]}"})]
      (let [sp (first (api/search-springer "test"))]
        (is (= "SP Paper" (:title sp)))
        (is (:is-oa sp))))
    (with-redefs [api/env-var (constantly "sp-key")
                  http/get (fn [_ _] (throw (ex-info "sp down" {})))]
      (is (empty? (api/search-springer "test")))))

  (testing "PDF/HTML extraction edge cases and fallback text lengths"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"empty"
                          (api/extract-pdf-text nil)))
    (let [empty-pw-pdf (with-open [doc (PDDocument.)]
                         (.addPage doc (PDPage.))
                         (.protect doc (StandardProtectionPolicy. "owner" "" (AccessPermission.)))
                         (let [out (ByteArrayOutputStream.)]
                           (.save doc out)
                           (.toByteArray out)))]
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"encrypted"
                            (api/extract-pdf-text empty-pw-pdf))))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"PDF extraction failed"
                          (api/extract-pdf-text [1 2 3])))
    (with-redefs [api/extract-pdf-text (fn [_] (throw (RuntimeException. "unexpected")))]
      (is (thrown? RuntimeException (api/download-and-extract-paper "http://example.com/a.pdf"))))
    (let [pdf-bytes (generate-test-pdf "Mock")]
      (with-redefs [http/get (constantly {:headers {} :body (.getBytes "<html><body>No CT</body></html>" "UTF-8")})]
        (is (= "No CT" (api/download-and-extract-paper "http://example.com/page"))))
      (is (string? (api/extract-pdf-text pdf-bytes))))
    (is (thrown? Exception (api/extract-html-text nil)))
    (is (empty? (api/parse-paper-sections "")))
    (is (= ["ABSTRACT" "METHODS"] (mapv :heading (api/parse-paper-sections "ABSTRACT\nMETHODS"))))
    (let [long-text (str (apply str (repeat 6500 "x")) "\nend")]
      (is (string/includes? (api/summarize-text-fallback long-text) "No clear heading patterns found."))
      (is (string/includes? (api/summarize-text-fallback long-text) "Last 4,000 characters")))))


(deftest tools-edge-cases-full-coverage-test
  (testing "exception-message handles all status and exception categories"
    (with-redefs [api/fetch-openalex-by-doi (fn [_] (throw (ex-info "Missing" {:status 404})))]
      (is (string/includes? (-> (retrieve-full-text {:doi "10.1038/nature12373"}) :content first :text) "HTTP 404")))
    (with-redefs [api/fetch-openalex-by-doi (fn [_] (throw (ex-info "Forbidden" {:status 403})))]
      (is (string/includes? (-> (retrieve-full-text {:doi "10.1038/nature12373"}) :content first :text) "HTTP 403")))
    (with-redefs [api/fetch-openalex-by-doi (fn [_] (throw (ex-info "Server Down" {:status 503})))]
      (is (string/includes? (-> (retrieve-full-text {:doi "10.1038/nature12373"}) :content first :text) "HTTP 503")))
    (with-redefs [api/fetch-openalex-by-doi (fn [_] (throw (UnknownHostException. "no dns")))]
      (is (string/includes? (-> (retrieve-full-text {:doi "10.1038/nature12373"}) :content first :text) "UnknownHostException")))
    (with-redefs [api/fetch-openalex-by-doi (fn [_] (throw (ConnectException. "refused")))]
      (is (string/includes? (-> (retrieve-full-text {:doi "10.1038/nature12373"}) :content first :text) "ConnectException")))
    (with-redefs [api/fetch-openalex-by-doi (fn [_] (throw (IOException. "disk err")))]
      (is (string/includes? (-> (retrieve-full-text {:doi "10.1038/nature12373"}) :content first :text) "I/O error")))
    (with-redefs [api/fetch-openalex-by-doi (fn [_] (throw (ex-info "PDF corrupt" {:type :pdf-corrupt})))]
      (is (string/includes? (-> (retrieve-full-text {:doi "10.1038/nature12373"}) :content first :text) "PDF corrupt")))
    (with-redefs [api/fetch-openalex-by-doi (fn [_] (throw (RuntimeException.)))]
      (is (string/includes? (-> (retrieve-full-text {:doi "10.1038/nature12373"}) :content first :text) "RuntimeException"))))

  (testing "Blank inputs, missing results, and tool catch blocks"
    (is (string/includes? (-> (search-papers {:query ""}) :content first :text) "Query cannot be empty."))
    (is (string/includes? (-> (get-citations {:doi ""}) :content first :text) "DOI cannot be empty."))
    (is (string/includes? (-> (get-references {:doi ""}) :content first :text) "DOI cannot be empty."))
    (is (string/includes? (-> (retrieve-full-text {:doi ""}) :content first :text) "DOI cannot be empty."))
    (is (string/includes? (-> (compare-papers {:dois ""}) :content first :text) "Please provide at least one DOI."))
    (is (string/includes? (-> (compare-papers {:dois ","}) :content first :text) "Please provide at least one DOI."))
    (is (string/includes? (-> (build-literature-review {:query ""}) :content first :text) "Query cannot be empty."))
    (is (string/includes? (-> (export-citations {:dois ""}) :content first :text) "DOIs list cannot be empty."))
    (is (string/includes? (-> (export-citations {:dois ","}) :content first :text) "DOIs list cannot be empty."))
    (is (= "" (extract-keywords "" 3)))
    (is (string/includes? (-> (find-nature-papers-by-abstract {:abstract ""}) :content first :text) "Abstract cannot be empty."))
    (is (string/includes? (-> (summarize-paper {}) :content first :text) "Either 'doi' or 'url' must be provided."))

    (with-redefs [api/search-openalex (constantly [{:title "Undated"}])
                  api/search-semantic-scholar (constantly [])
                  api/search-arxiv (constantly [])
                  api/search-pubmed (constantly [])
                  api/search-crossref (constantly [])
                  api/search-springer (constantly [])]
      (is (string/includes? (-> (search-papers {:query "q" :year-to 2025}) :content first :text) "No results found.")))

    ;; Slow future cancellation branch when another search future throws
    (with-redefs [api/search-openalex (fn [& _] (throw (ex-info "fast-fail" {})))
                  api/search-semantic-scholar (fn [& _] (Thread/sleep 200) [])
                  api/search-arxiv (constantly [])
                  api/search-pubmed (constantly [])
                  api/search-crossref (constantly [])
                  api/search-springer (constantly [])]
      (is (= true (:isError (search-papers {:query "q"})))))

    (with-redefs [api/fetch-openalex-citations (fn [_ _] (throw (ex-info "cit err" {})))]
      (is (= true (:isError (get-citations {:doi "10.1038/nature12373"})))))
    (with-redefs [api/fetch-openalex-references (constantly [])]
      (is (string/includes? (-> (get-references {:doi "10.1038/nature12373"}) :content first :text) "No referenced papers found")))
    (with-redefs [api/fetch-openalex-references (fn [& _] (throw (ex-info "ref err" {})))]
      (is (= true (:isError (get-references {:doi "10.1038/nature12373"})))))

    (with-redefs [api/search-openalex-author (constantly [])]
      (is (string/includes? (-> (search-author {:query "Nobody"}) :content first :text) "No matching author found")))
    (with-redefs [api/search-openalex-author (constantly [{:id "A1"}])
                  api/fetch-author-works (constantly [])]
      (is (string/includes? (-> (search-author {:query "Unknown"}) :content first :text) "No publications found")))
    (with-redefs [api/search-openalex-author (fn [_] (throw (ex-info "auth err" {})))]
      (is (= true (:isError (search-author {:query "Ada"})))))

    (with-redefs [api/fetch-openalex-group-by (constantly {:total 0 :groups []})]
      (is (string/includes? (-> (analyze-research-trends {:query "q"}) :content first :text) "No yearly publication data"))
      (is (string/includes? (-> (analyze-research-trends {:query "q" :year-from 2020}) :content first :text) "(2020+)"))
      (is (string/includes? (-> (analyze-research-trends {:query "q" :year-to 2024}) :content first :text) "(up to 2024)")))
    (with-redefs [api/fetch-openalex-group-by (fn [& _] (throw (ex-info "trend err" {})))]
      (is (= true (:isError (analyze-research-trends {:query "q"})))))

    (with-redefs [api/fetch-semantic-scholar-recommendations (constantly [])]
      (is (string/includes? (-> (find-similar-papers {:doi "649def34f8be52c8b66281af98ae884c09aef38b"}) :content first :text) "No similar papers found")))
    (with-redefs [api/fetch-semantic-scholar-recommendations (fn [_] (throw (ex-info "sim err" {})))]
      (is (= true (:isError (find-similar-papers {:doi "10.1038/nature12373"})))))

    (with-redefs [api/fetch-openalex-by-doi (constantly nil)]
      (is (string/includes? (-> (retrieve-full-text {:doi "10.1038/nature12373"}) :content first :text) "Could not find paper"))
      (is (string/includes? (-> (compare-papers {:dois "10.1038/nature12373"}) :content first :text) "None of the provided DOIs")))
    (with-redefs [api/fetch-openalex-by-doi (fn [_] (throw (ex-info "cmp err" {})))]
      (is (= true (:isError (compare-papers {:dois "10.1038/nature12373"})))))

    (with-redefs [api/search-openalex (constantly [{:title "Undated" :venue "V" :citation-count 1}])
                  api/search-semantic-scholar (constantly [])]
      (is (string/includes? (-> (build-literature-review {:query "q"}) :content first :text) "Undated")))
    (with-redefs [api/search-openalex (fn [_] (throw (ex-info "rev err" {})))]
      (is (= true (:isError (build-literature-review {:query "q"})))))

    (with-redefs [api/fetch-citation-format (constantly "TY  - JOUR")]
      (is (string/includes? (-> (export-citations {:dois "10.1038/nature12373" :format "ris"}) :content first :text) "TY  - JOUR")))
    (with-redefs [api/fetch-citation-format (fn [_ _] (throw (ex-info "exp err" {})))]
      (is (= true (:isError (export-citations {:dois "10.1038/nature12373"})))))

    (with-redefs [api/search-openalex (constantly [])
                  api/search-semantic-scholar (constantly [{:title "Other" :venue "ICML"}])]
      (is (string/includes? (-> (find-nature-papers-by-abstract {:abstract "quantum computing algorithms"}) :content first :text) "No related papers")))
    (with-redefs [api/search-openalex (fn [& _] (throw (ex-info "nat err" {})))]
      (is (= true (:isError (find-nature-papers-by-abstract {:abstract "quantum"}))))))

  (testing "format-paper-markdown nil title and :url fallback"
    (let [md (format-paper-markdown {:is-oa true :url "http://fallback.org"})]
      (is (string/includes? md "(Unknown title)"))
      (is (string/includes? md "http://fallback.org"))))

  (testing "summarize_paper sampling edge cases, LLM fallbacks, and error handling"
    (scholarly-mcp.tools/summarize-paper-callback
      (rt/?>assoc {} @(requiring-resolve 'plumcp.core.deps.runtime/?request-id) "non-existent-id"))

    (binding [scholarly-mcp.tools/*sampling-timeout-ms* 5]
      (with-redefs [api/fetch-openalex-by-doi (constantly nil)
                    api/download-and-extract-paper (constantly "Paper text.")
                    api/env-var (constantly nil)
                    rt/has-session? (constantly true)
                    ms/get-client-capabilities (constantly {:sampling {}})
                    ms/send-request-to-client (constantly nil)]
        (is (string/includes? (-> (summarize-paper {:doi "10.1038/nature12373"}) :content first :text)
                              "Fallback Document Extraction"))))

    (with-redefs [api/fetch-openalex-by-doi (constantly mock-paper)
                  api/download-and-extract-paper (constantly "Paper text.")
                  api/env-var (fn [k] (when (= k "OPENAI_API_KEY") "oa-k"))
                  llm/call-openai-summary (constantly "OpenAI Fallback")
                  rt/has-session? (constantly true)
                  ms/get-client-capabilities (constantly {:sampling {}})
                  ms/send-request-to-client (fn [_ _ _] (throw (ex-info "rpc err" {})))]
      (is (= "OpenAI Fallback" (-> (summarize-paper {:doi "10.1038/nature12373"}) :content first :text))))

    (with-redefs [api/fetch-openalex-by-doi (constantly mock-paper)
                  api/download-and-extract-paper (constantly "Paper text.")
                  api/env-var (fn [k] (when (= k "ANTHROPIC_API_KEY") "ant-k"))
                  llm/call-anthropic-summary (constantly "Anthropic Fallback")
                  rt/has-session? (constantly true)
                  ms/get-client-capabilities (constantly {:sampling {}})
                  ms/send-request-to-client (fn [_ req _]
                                              (future
                                                (scholarly-mcp.tools/summarize-paper-callback
                                                  (rt/?>assoc {:content [{:type "text" :text "Coll Summary"}]}
                                                              @(requiring-resolve 'plumcp.core.deps.runtime/?request-id)
                                                              (:id req)))))]
      (is (= "Coll Summary" (-> (summarize-paper {:doi "10.1038/nature12373"}) :content first :text))))

    (with-redefs [api/fetch-openalex-by-doi (constantly mock-paper)
                  api/download-and-extract-paper (constantly "Paper text.")
                  api/env-var (fn [k] (when (= k "ANTHROPIC_API_KEY") "ant-k"))
                  llm/call-anthropic-summary (constantly "Anthropic Fallback")
                  rt/has-session? (constantly true)
                  ms/get-client-capabilities (constantly {:sampling {}})
                  ms/send-request-to-client (fn [_ req _]
                                              (future
                                                (scholarly-mcp.tools/summarize-paper-callback
                                                  (rt/?>assoc {:content :unexpected}
                                                              @(requiring-resolve 'plumcp.core.deps.runtime/?request-id)
                                                              (:id req)))))]
      (is (= "Anthropic Fallback" (-> (summarize-paper {:doi "10.1038/nature12373"}) :content first :text))))

    (with-redefs [api/download-and-extract-paper (fn [_] (throw (ex-info "sum err" {})))]
      (is (= true (:isError (summarize-paper {:url "http://example.com/a.pdf"}))))))

  (testing "inspect_paper_sections chunking, truncation, empty sections, and error paths"
    (let [long-para (apply str (repeat 200 "word "))
          rich-text (str "1. EmptySection\n\n"
                         "2. LongSection\nshort line\n" long-para "\n")]
      (with-redefs [api/download-and-extract-paper (constantly rich-text)]
        (is (string/includes? (-> (inspect-paper-sections {:url "http://example.com/p" :query "!!!"}) :content first :text)
                              "No passages matched"))
        (is (string/includes? (-> (inspect-paper-sections {:url "http://example.com/p" :query "nonexistentterm"}) :content first :text)
                              "No passages matched"))
        (is (string/includes? (-> (inspect-paper-sections {:url "http://example.com/p" :section "LongSection" :query "word"}) :content first :text)
                              "Section Filter"))
        (is (string/includes? (-> (inspect-paper-sections {:url "http://example.com/p" :section "EmptySection"}) :content first :text)
                              "(No text in section)"))
        (is (string/includes? (-> (inspect-paper-sections {:url "http://example.com/p" :section "LongSection" :max-chars 500}) :content first :text)
                              "[Truncated to max-chars limit]"))
        (is (string/includes? (-> (inspect-paper-sections {:url "http://example.com/p"}) :content first :text)
                              "..."))))
    (with-redefs [api/download-and-extract-paper (constantly "")]
      (is (string/includes? (-> (inspect-paper-sections {:url "http://example.com/empty"}) :content first :text)
                            "No structured sections detected.")))
    (with-redefs [api/download-and-extract-paper (fn [_] (throw (ex-info "inspect err" {})))]
      (is (= true (:isError (inspect-paper-sections {:url "http://example.com/bad"})))))))
