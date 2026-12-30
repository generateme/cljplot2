(ns cljplot2.readme-gallery-test
  "The README's gallery (`cljplot2.readme-gallery`): its list, images and tables agree; nothing is drawn."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [cljplot2.readme-gallery :as gallery]
            [notebook-utils :as nu]))

(set! *warn-on-reflection* true)

(deftest readme-tables-test
  (testing "the README's gallery is the one its list generates (else run `clojure -M:gallery`)"
    (let [readme (slurp "README.md")]
      (is (= readme (gallery/with-gallery readme)))))
  (testing "boundary: a hand edit between the markers is overwritten, the text around them kept, a missing marker fails"
    (let [text "before\n<!-- gallery:start -->\nedited\n<!-- gallery:end -->\nafter $1\n"
          generated (gallery/with-gallery text)]
      (is (not (str/includes? generated "edited")))
      (is (str/starts-with? generated "before\n<!-- gallery:start -->\n"))
      (is (str/ends-with? generated "<!-- gallery:end -->\nafter $1\n")))
    (is (= {:key :readme} (try (gallery/with-gallery "no markers") (catch clojure.lang.ExceptionInfo e (ex-data e)))))))

(deftest images-test
  (testing "the image directory holds exactly the listed images (else run `clojure -M:gallery`)"
    (is (= (sort (map #(str (:file %) ".png") gallery/picks))
           (sort (map #(.getName ^java.io.File %) (.listFiles (io/file gallery/image-dir))))))))

(deftest picks-test
  (testing "every pick's heading exists in its notebook"
    (let [anchors (memoize #(set (map first (nu/page-sections %))))]
      (is (= [] (vec (remove #(contains? (anchors (:page %)) (:heading %)) gallery/picks))))))
  (testing "file names and alt texts are given and differ"
    (doseq [k [:file :alt]]
      (is (every? (comp not str/blank? k) gallery/picks) k)
      (is (apply distinct? (map k gallery/picks)) k)))
  (testing "boundary: a pick without a plot names its page, heading and plot"
    (let [pick {:page "use_cases.flow" :heading "no-such-heading" :plot 2}]
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"No plot 2 under the heading \"no-such-heading\" of the page use_cases.flow"
                            (#'gallery/picked-plot {"use_cases.flow" {}} pick))))))
