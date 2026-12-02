(ns tree-data.integration-test
  (:require [clojure.string :as str]
            [clojure.test :as test :refer [deftest is testing]]
            [tree-data.core :as tree]
            [tree-data.html-transform :as html]
            [tree-data.query :as query]
            [tree-data.schema :as schema]))

(def university-schema-spec
  {:root "university"
   :types {:course {:type :int :min 1 :max 6}}
   :elements
   {"university"
    {:attributes {"name" {:type :non-empty-string :required true}}
     :children [:sequence {:element "faculty" :min 1 :max :unbounded}]}

    "faculty"
    {:attributes {"id" {:type :non-empty-string :required true}}
     :children [:sequence {:element "student" :min 1 :max :unbounded}]}

    "student"
    {:attributes {"id"     {:type :int :min 1 :required true}
                  "course" {:type :course :required true}
                  "status" [:enum "active" "graduated"]}
     :children [:all "name" "major"]}

    "name"  {:value :non-empty-string}
    "major" {:value :non-empty-string}}})

(def university-template
  (html/create-template
    [{:match "/university"
      :tag "main"
      :attributes {:rename {"name" "data-university"}}}
     {:match "//faculty"
      :tag "section"
      :attributes {:set {"class" "faculty"}}}
     {:match "//student"
      :tag "article"
      :attributes {:rename {"id" "data-id"}
                   :set {"class" "student"}}}
     {:match "//student/name"
      :tag "h2"
      :attributes {:copy false}}
     {:match "//student/major"
      :tag "p"
      :attributes {:copy false}}]))

(deftest full-library-pipeline-test
  (testing "Полный проход: core -> сохранение/загрузка -> schema -> query -> html-transform"
    (let [smc-file    (java.io.File/createTempFile "integration-doc" ".smc")
          schema-file (java.io.File/createTempFile "integration-schema" ".edn")
          html-file   (java.io.File/createTempFile "integration-out" ".html")
          smc-path    (.getAbsolutePath smc-file)
          schema-path (.getAbsolutePath schema-file)
          html-path   (.getAbsolutePath html-file)]
      (try
        (let [initial-doc
              (-> (tree/create-tree "university" {"name" "НГУ"} [])
                  (tree/add-child [] (tree/create-node "faculty" {"id" "fit"} []))
                  (tree/add-child ["faculty"]
                                  (tree/create-node "student" {"id" "1" "course" "2"}
                                                    [["name" {} ["Анна"]]
                                                     ["major" {} ["Информатика"]]]))
                  (tree/add-child ["faculty"]
                                  (tree/create-node "student" {"id" "2" "course" "4"}
                                                    [["major" {} ["Математика"]]
                                                     ["name" {} ["Иван"]]])))
              _ (tree/save-tree initial-doc smc-path)
              _ (schema/save-schema university-schema-spec schema-path)
              loaded-doc    (tree/load-tree smc-path)
              loaded-schema (schema/load-schema schema-path)]

          ;; 1. Исходный документ соответствует загруженной из EDN схеме.
          (is (true? (schema/valid? loaded-doc loaded-schema)))

          ;; 2. Поиск и модификация через язык запросов.
          (let [fourth-year (query/select-nodes loaded-doc "//student[@course='4']")
                updated-doc (query/update-nodes loaded-doc "//student"
                                                #(assoc-in % [1 "status"] "active"))]
            (is (= 1 (count fourth-year)))
            (is (= "2" (get (tree/node-attributes (first fourth-year)) "id")))

            ;; 3. После модификации документ также соответствует схеме.
            (is (true? (schema/valid? updated-doc loaded-schema)))

            ;; 4. Сохранение обновленного SMC и преобразование в HTML.
            (tree/save-tree updated-doc smc-path)
            (is (= html-path
                   (html/transform-smc-to-html smc-path university-template html-path)))
            (let [rendered (slurp html-path)]
              (is (str/includes? rendered "<main data-university=\"НГУ\">"))
              (is (str/includes? rendered "<section id=\"fit\" class=\"faculty\">"))
              (is (str/includes? rendered "status=\"active\""))
              (is (str/includes? rendered "<h2>Анна</h2><p>Информатика</p>"))
              (is (str/includes? rendered "<p>Математика</p><h2>Иван</h2>")))))
        (finally
          (.delete smc-file)
          (.delete schema-file)
          (.delete html-file))))))

(deftest validation-guided-repair-pipeline-test
  (testing "Обнаружение ошибок схемой, точечное исправление по :path и рендеринг в HTML"
    (let [compiled (schema/create-schema university-schema-spec)
          broken-doc
          (tree/create-tree
            "university" {"name" "НГУ"}
            [["faculty" {"id" "fit"}
              [["student" {"id" "1" "course" "9"}
                [["name" {} ["Анна"]]
                 ["major" {} [""]]]]]]])
          first-check (schema/validate broken-doc compiled)]
      (is (false? (:valid? first-check)))
      (is (= [:invalid-attribute-value :invalid-value-type]
             (mapv :code (:errors first-check))))

      ;; Используем пути :path из ошибок валидации для исправления узлов.
      (let [[attr-err val-err] (:errors first-check)
            repaired-doc
            (-> broken-doc
                (tree/update-attributes (:path attr-err)
                                        (assoc (tree/node-attributes (tree/find-node broken-doc (:path attr-err)))
                                               "course" "3"))
                (tree/update-content (:path val-err) ["Программирование"]))
            second-check (schema/validate repaired-doc compiled)]
        (is (true? (:valid? second-check)))
        (let [rendered (html/transform-to-html repaired-doc university-template)]
          (is (str/includes? rendered "course=\"3\""))
          (is (str/includes? rendered "<p>Программирование</p>")))))))

(defn -main [& _]
  (when-not (test/successful? (test/run-tests 'tree-data.integration-test))
    (System/exit 1)))
