(ns tree-data.schema-test
  (:require [clojure.string :as str]
            [clojure.test :as test :refer [deftest is testing]]
            [tree-data.core :as tree]
            [tree-data.query :as q]
            [tree-data.schema :as s]))

(def university-schema
  (s/create-schema
    {:root "university"
     :types {:entity-id  [:regex #"^[A-Za-z0-9_-]+$"]
             :course-num {:type :int :min 1 :max 6}
             :grade      {:type :int :min 2 :max 5}}
     :elements
     {"university"
      {:attributes {"name" {:type :non-empty-string :required true}
                    "founded" {:type :int :min 1700 :max 2100}}
       :children [:sequence
                  {:element "faculty" :min 1 :max :unbounded}
                  {:element "library" :min 0 :max 1}]}

      "faculty"
      {:attributes {"id"     {:type :entity-id :required true}
                    "active" :boolean}
       :children [:sequence
                  {:element "dean" :min 0 :max 1}
                  {:element "student" :min 1 :max :unbounded}]}

      "dean"
      {:value :non-empty-string}

      "student"
      {:attributes {"id"     {:type :entity-id :required true}
                    "course" {:type :course-num :required true}
                    "form"   [:enum "budget" "contract"]}
       :children [:all
                  {:element "name" :min 1 :max 1}
                  {:element "gpa"  :min 0 :max 1}
                  {:element "grades" :min 0 :max 1}]}

      "name"
      {:value {:type :string :min-length 2 :max-length 80}}

      "gpa"
      {:value {:type :number :min 2.0 :max 5.0}}

      "grades"
      {:value {:type :array :of :grade :min-items 1 :max-items 10}}

      "library"
      {:children [:choice {:min 0 :max :unbounded}
                  "book"
                  "journal"]}

      "book"
      {:attributes {"isbn" {:type :string :pattern "^[0-9-]+$" :required true}}
       :value :non-empty-string}

      "journal"
      {:attributes {"issue" {:type :int :min 1 :required true}}
       :value :non-empty-string}}}))

(def valid-university-doc
  (tree/create-tree
    "university"
    {"name" "НГУ" "founded" "1959"}
    [["faculty" {"id" "fit" "active" "true"}
      [["dean" {} ["Иванов И. И."]]
       ["student" {"id" "s-1" "course" "3" "form" "budget"}
        [["grades" {} [[5 4 5]]]
         ["name" {} ["Анна"]]
         ["gpa" {} [4.67]]]]
       ["student" {"id" "s-2" "course" "1"}
        [["name" {} ["Иван"]]]]]]
     ["library" {}
      [["book" {"isbn" "978-5-000"} ["Clojure Programming"]]
       ["journal" {"issue" "12"} ["Вестник НГУ"]]]]]))

(defn error-codes [res]
  (mapv :code (:errors res)))

(deftest valid-document-validation
  (testing "Корректный документ проходит валидацию"
    (let [res (s/validate valid-university-doc university-schema)]
      (is (true? (:valid? res)))
      (is (empty? (:errors res)))
      (is (true? (s/valid? valid-university-doc university-schema)))
      (is (= "Документ соответствует схеме." (s/format-errors res))))
    (is (identical? university-schema (s/create-schema university-schema)))))

(deftest schema-definition-errors
  (testing "Ошибки в описании самой схемы выбрасывают ExceptionInfo"
    (doseq [bad-schema
            [nil
             []
             {}
             {:elements {}}
             {:elements {"" {}}}
             {:elements {"a" {}} :unknown true}
             {:root "missing" :elements {"a" {}}}
             {:root 123 :elements {"a" {}}}
             {:types {"bad" :int} :elements {"a" {}}}
             {:types {:int :string} :elements {"a" {}}}
             {:types {:a :b :b :a} :elements {"x" {:value :a}}}
             {:elements {"a" {:value :unknown-type}}}
             {:elements {"a" {:attributes {"x" :nil}}}}
             {:elements {"a" {:attributes {"x" :object}}}}
             {:elements {"a" {:attributes {"x" :array}}}}
             {:elements {"a" {:attributes {"x" [:enum 1 2]}}}}
             {:elements {"a" {:value [:regex "[unclosed"]}}}
             {:elements {"a" {:value {:type :int :min 10 :max 5}}}}
             {:elements {"a" {:value {:type :int :min 1.5}}}}
             {:elements {"a" {:value {:type :string :min-length 5 :max-length 2}}}}
             {:elements {"a" {:value :string :values :string}}}
             {:elements {"a" {:value :string :mixed true}}}
             {:elements {"a" {:any-content true :children ["a"]}}}
             {:elements {"a" {:children "undeclared"}}}
             {:elements {"a" {:children [:sequence]}}}
             {:elements {"a" {:children [:choice]}}}
             {:elements {"a" {:children [:sequence {:min 3 :max 1} "a"]}}}
             {:elements {"a" {:children [:sequence [:all "a"]]}}}
             {:elements {"a" {:children [:all {:max 2} "a"]}}}
             {:elements {"a" {:children [:all "a" "a"]}}}
             {:elements {"a" {:children [:all :*]}}}]]
      (is (thrown? clojure.lang.ExceptionInfo
                   (s/create-schema bad-schema))
          (pr-str bad-schema)))))

(deftest document-and-node-structure-errors
  (let [schema {:root "root"
                :elements {"root" {:children [:sequence {:element "item" :min 0 :max :unbounded}]}
                           "item" {:value :string}}}]
    (testing "Некорректная оболочка документа"
      (doseq [bad-doc [nil
                       ["root" {} []]
                       {}
                       {:root ["root" {} []] :extra 1}]]
        (let [res (s/validate bad-doc schema)]
          (is (false? (:valid? res)))
          (is (= [:invalid-document] (error-codes res)))
          (is (= "/" (:location (first (:errors res))))))))

    (testing "Некорректная структура корневого и дочерних узлов"
      (doseq [bad-root ["not-vec"
                        ["root" {}]
                        [123 {} []]
                        ["root" {"id" 123} []]
                        ["root" [] []]
                        ["root" {} "not-vec"]]]
        (let [res (s/validate {:root bad-root} schema)]
          (is (= [:invalid-node-structure] (error-codes res)))))

      (let [bad-child-attrs {:root ["root" {} [["item" {"id" 10} ["ok"]]]]}
            bad-child-body  {:root ["root" {} [["item" {} "не вектор"]]]}
            bad-smc-val     {:root ["root" {} [:keyword-value]]}]
        (is (= [:invalid-node-structure] (error-codes (s/validate bad-child-attrs schema))))
        (is (= "/root/item" (:location (first (:errors (s/validate bad-child-attrs schema))))))
        (is (= [:invalid-node-structure] (error-codes (s/validate bad-child-body schema))))
        (is (= [:invalid-node-structure] (error-codes (s/validate bad-smc-val schema))))))

    (testing "Недопустимый или неизвестный корневой элемент и множественные корни"
      (let [wrong-root (tree/create-tree "item" {} ["текст"])
            unknown-root (tree/create-tree "other" {} [])
            multi-root-schema {:root ["root" "item"]
                               :elements (:elements schema)}
            any-root-schema {:elements (:elements schema)}]
        (is (= [:invalid-root] (error-codes (s/validate wrong-root schema))))
        (is (= [:invalid-root :unknown-element]
               (error-codes (s/validate unknown-root schema))))
        (is (true? (s/valid? wrong-root multi-root-schema)))
        (is (true? (s/valid? wrong-root any-root-schema)))
        (is (= [:unknown-element]
               (error-codes (s/validate unknown-root any-root-schema))))))))

(deftest attribute-validation-tests
  (let [schema {:root "person"
                :elements
                {"person"
                 {:attributes {"id"     {:type :int :min 1 :required true}
                               "score"  {:type :float :min 0.0 :max 100.0}
                               "amount" {:type :number :min -10 :max 10}
                               "active" :boolean
                               "code"   {:type :string :min-length 2 :max-length 4 :pattern "^[A-Z]+$"}
                               "tag"    [:or :int [:enum "none" "auto"]]}
                  :children [:sequence {:element "open" :min 0 :max 1}]}
                 "open"
                 {:attributes {"id" {:required true}}
                  :allow-extra-attributes true}}}]
    (testing "Корректные атрибуты всех типов"
      (let [doc (tree/create-tree "person"
                                  {"id" "42"
                                   "score" "95.5"
                                   "amount" "-3.25"
                                   "active" "false"
                                   "code" "ABCD"
                                   "tag" "auto"}
                                  [["open" {"id" "x" "custom" "allowed"} []]])]
        (is (true? (s/valid? doc schema)))))

    (testing "Отсутствие обязательного, лишний атрибут и неверные значения"
      (let [doc (tree/create-tree "person"
                                  {"score" "150.0"
                                   "amount" "abc"
                                   "active" "yes"
                                   "code" "a"
                                   "tag" "bad"
                                   "extra" "1"}
                                  [])
            res (s/validate doc schema)
            by-loc (into {} (map (juxt :location :code)) (:errors res))]
        (is (false? (:valid? res)))
        (is (= :missing-attribute (get by-loc "/person/@id")))
        (is (= :unexpected-attribute (get by-loc "/person/@extra")))
        (is (= :invalid-attribute-value (get by-loc "/person/@score")))
        (is (= :invalid-attribute-value (get by-loc "/person/@amount")))
        (is (= :invalid-attribute-value (get by-loc "/person/@active")))
        (is (= :invalid-attribute-value (get by-loc "/person/@code")))
        (is (= :invalid-attribute-value (get by-loc "/person/@tag")))))))

(deftest content-values-and-types-tests
  (let [schema {:root "data"
                :elements
                {"data"
                 {:children [:sequence
                             "empty-node"
                             "opt-val"
                             "tuple-node"
                             "list-node"
                             "mixed-node"
                             "json-node"
                             "any-node"]}
                 "empty-node" {}
                 "opt-val"    {:value {:type [:or :int :nil] :required false}}
                 "tuple-node" {:values [:tuple :string :int :boolean :float]}
                 "list-node"  {:values {:type :primitive :min 2 :max 3}}
                 "mixed-node" {:mixed true
                               :children [:choice {:min 0 :max :unbounded} "b"]}
                 "b"          {:value :string}
                 "json-node"  {:value {:type :object
                                       :fields {"title" {:type :non-empty-string :required true}
                                                "tags"  {:type :array :of :string :min-items 1 :max-items 3}
                                                "meta"  :object}}}
                 "any-node"   {:any-content true}}}]
    (testing "Корректные примитивные, смешанные и вложенные JSON-подобные значения"
      (let [doc (tree/create-tree
                  "data" {}
                  [["empty-node" {} []]
                   ["opt-val" {} [nil]]
                   ["tuple-node" {} ["Анна" 22 true 4.5]]
                   ["list-node" {} ["a" 1 false]]
                   ["mixed-node" {} ["Привет, " ["b" {} ["мир"]] "!"]]
                   ["json-node" {} [{"title" "Отчёт"
                                     "tags" '("clojure" "smc")
                                     "meta" {"v" 1}}]]
                   ["any-node" {} [42 "raw" ["undeclared" {} ["ok"]] ["b" {} ["да"]]]]])]
        (is (true? (s/valid? doc schema)))))

    (testing "Ошибки типов и количества значений содержимого"
      (let [doc (tree/create-tree
                  "data" {}
                  [["empty-node" {} ["лишний текст"]]
                   ["opt-val" {} ["не число и не nil"]]
                   ["tuple-node" {} ["Анна" "не int"]]
                   ["list-node" {} ["одно"]]
                   ["mixed-node" {} [123 ["b" {} [456]]]]
                   ["json-node" {} [{"tags" ["a" 99 "c" "d"]
                                     "unknown" true}]]
                   ["any-node" {} [["b" {} [777]]]]])
            res (s/validate doc schema)
            locs (set (map :location (:errors res)))]
        (is (false? (:valid? res)))
        (is (contains? locs "/data/empty-node/value[1]"))
        (is (contains? locs "/data/opt-val/value[1]"))
        (is (contains? locs "/data/tuple-node"))
        (is (contains? locs "/data/tuple-node/value[2]"))
        (is (contains? locs "/data/list-node"))
        (is (contains? locs "/data/mixed-node/value[1]"))
        (is (contains? locs "/data/mixed-node/b/value[1]"))
        (is (contains? locs "/data/json-node/value[1]/title"))
        (is (contains? locs "/data/json-node/value[1]/unknown"))
        (is (contains? locs "/data/json-node/value[1]/tags"))
        (is (contains? locs "/data/json-node/value[1]/tags[2]"))
        ;; Внутри :any-content известные элементы схемы тоже проверяются.
        (is (contains? locs "/data/any-node/b/value[1]")))))

  (testing "Числовые ограничения и кратность списка в :values"
    (let [num-schema
          (s/create-schema
            {:root "nums"
             :elements
             {"nums"    {:children [:sequence
                                    "floats"
                                    "ints"
                                    "at-least-one-int"
                                    "bounded-count"
                                    "both"]}
              "floats"           {:values {:type :float :min 0.0 :max 1.0}}
              "ints"             {:values {:type :int :min 1 :max 10}}
              "at-least-one-int" {:values {:type :int :min 1 :max :unbounded}}
              "bounded-count"    {:values {:type :int :min-items 2 :max-items 3}}
              "both"             {:values {:type {:type :float :min 0.0 :max 1.0}
                                           :min 2 :max 3}}}})]
      (is (true? (s/valid?
                   (tree/create-tree
                     "nums" {}
                     [["floats" {} [0.0 0.5 1.0]]
                      ["ints" {} [1 5 10]]
                      ["at-least-one-int" {} [100]]
                      ["bounded-count" {} [-5 42]]
                      ["both" {} [0.2 0.8]]])
                   num-schema)))
      (let [res (s/validate
                  (tree/create-tree
                    "nums" {}
                    [["floats" {} [1.5]]
                     ["ints" {} [99]]
                     ["at-least-one-int" {} []]
                     ["bounded-count" {} [1]]
                     ["both" {} [2.0]]])
                  num-schema)]
        (is (false? (:valid? res)))
        (is (= [:invalid-value-type
                :invalid-value-type
                :invalid-value-count
                :invalid-value-count
                :invalid-value-count
                :invalid-value-type]
               (error-codes res)))))))

(deftest children-order-and-cardinality-tests
  (testing "Нежадное сопоставление sequence и вложенных групп с обнуляемыми повторениями"
    (let [ambiguous-schema
          {:root "r"
           :elements {"r" {:children [:sequence
                                      {:element "a" :min 0 :max 2}
                                      "a"
                                      [:choice {:min 0 :max :unbounded}
                                       {:element "b" :min 0 :max 1}
                                       "c"]]}
                      "a" {}
                      "b" {}
                      "c" {}}}]
      (is (true? (s/valid? (tree/create-tree "r" {} [["a" {} []]]) ambiguous-schema)))
      (is (true? (s/valid? (tree/create-tree "r" {} [["a" {} []] ["a" {} []] ["a" {} []]]) ambiguous-schema)))
      (is (true? (s/valid? (tree/create-tree "r" {} [["a" {} []] ["b" {} []] ["c" {} []]]) ambiguous-schema)))
      (is (false? (s/valid? (tree/create-tree "r" {}) ambiguous-schema)))))

  (testing "Различение ошибок порядка, количества, недопустимых и неизвестных элементов"
    (let [seq-schema
          {:root "doc"
           :elements {"doc"    {:children [:sequence
                                           "header"
                                           {:element "item" :min 2 :max 3}
                                           {:element "footer" :min 0 :max 1}]}
                      "header" {}
                      "item"   {:attributes {"id" {:required true}}}
                      "footer" {}
                      "other"  {}}}]
      ;; Нарушение порядка (количества верные: 1 header, 2 item, но header в конце)
      (let [wrong-order (tree/create-tree "doc" {}
                          [["item" {"id" "1"} []]
                           ["item" {"id" "2"} []]
                           ["header" {} []]])
            res (s/validate wrong-order seq-schema)]
        (is (= [:invalid-element-order] (error-codes res))))

      ;; Нарушение порядка при наличии элемента с :max :unbounded
      (let [unbounded-seq {:root "u"
                           :elements {"u" {:children [:sequence
                                                      {:element "f" :min 1 :max :unbounded}
                                                      {:element "l" :min 0 :max 1}]}
                                      "f" {}
                                      "l" {}}}
            res (s/validate (tree/create-tree "u" {} [["l" {} []] ["f" {} []]])
                            unbounded-seq)]
        (is (= [:invalid-element-order] (error-codes res))))

      ;; Нарушение порядка для необязательных элементов [:sequence a? b?] при ["b" "a"]
      (let [opt-seq {:root "r"
                     :elements {"r" {:children [:sequence
                                                {:element "a" :min 0 :max 1}
                                                {:element "b" :min 0 :max 1}]}
                                "a" {}
                                "b" {}}}
            res (s/validate (tree/create-tree "r" {} [["b" {} []] ["a" {} []]]) opt-seq)]
        (is (= [:invalid-element-order] (error-codes res))))

      ;; Недостаточно элементов (меньше :min)
      (let [too-few (tree/create-tree "doc" {}
                      [["header" {} []]
                       ["item" {"id" "1"} []]])
            res (s/validate too-few seq-schema)]
        (is (= [:invalid-element-count] (error-codes res))))

      ;; Превышение :max
      (let [too-many (tree/create-tree "doc" {}
                       [["header" {} []]
                        ["item" {"id" "1"} []]
                        ["item" {"id" "2"} []]
                        ["item" {"id" "3"} []]
                        ["item" {"id" "4"} []]])
            res (s/validate too-many seq-schema)]
        (is (= [:invalid-element-count] (error-codes res)))
        (is (= "/doc/item[4]" (:location (first (:errors res))))))

      ;; Недопустимый элемент из схемы, неизвестный элемент и одновременная проверка дочерних атрибутов
      (let [mixed-bad (tree/create-tree "doc" {}
                        [["header" {} []]
                         ["other" {} []]
                         ["ufo" {} []]
                         ["item" {} []]
                         ["item" {"id" "2"} []]])
            res (s/validate mixed-bad seq-schema)]
        (is (= [:unexpected-element :unknown-element :missing-attribute]
               (error-codes res))))))

  (testing "Группа :all (произвольный порядок с контролем кратности)"
    (let [all-schema
          {:root "card"
           :elements {"card"   {:children [:all {:min 0 :max 1}
                                           "title"
                                           {:element "author" :min 1 :max 2}
                                           {:element "note"   :min 0 :max 1}]}
                      "title"  {:value :string}
                      "author" {:value :string}
                      "note"   {:value :string}
                      "extra"  {}}}]
      (is (true? (s/valid? (tree/create-tree "card") all-schema)))
      (is (true? (s/valid? (tree/create-tree "card" {}
                             [["author" {} ["А"]]
                              ["note" {} ["Прим."]]
                              ["title" {} ["Книга"]]
                              ["author" {} ["Б"]]])
                           all-schema)))
      (let [bad-all (tree/create-tree "card" {}
                      [["author" {} ["А"]]
                       ["author" {} ["Б"]]
                       ["author" {} ["В"]]
                       ["extra" {} []]])
            res (s/validate bad-all all-schema)]
        ;; extra недопустим, title отсутствует, author превышен (3 > 2)
        (is (= [:unexpected-element :invalid-element-count :invalid-element-count]
               (error-codes res))))))

  (testing "Локальные inline-схемы одноимённых элементов и подстановочный элемент :*"
    (let [inline-schema
          {:root "root"
           :elements
           {"root" {:children [:sequence
                               {:element "section"
                                :schema {:children [:sequence
                                                    {:element "title" :schema {:value :string}}]}}
                               {:element "code-box"
                                :schema {:children [:sequence
                                                    {:element "title" :schema {:value :int}}
                                                    :*]}}]}
            "any-known" {:attributes {"k" {:required true}}}}}]
      (is (true? (s/valid? (tree/create-tree "root" {}
                             [["section" {} [["title" {} ["Глава 1"]]]]
                              ["code-box" {} [["title" {} [101]]
                                              ["custom-wild" {} []]]]])
                           inline-schema)))
      (let [bad (tree/create-tree "root" {}
                  [["section" {} [["title" {} [101]]]]
                   ["code-box" {} [["title" {} ["не число"]]
                                   ["any-known" {} []]]]])
            res (s/validate bad inline-schema)]
        (is (= [:invalid-value-type :invalid-value-type :missing-attribute]
               (error-codes res)))))))

(deftest error-paths-integration-and-formatting
  (testing "Пути :path из ошибок совместимы с tree-data.core/find-node и tree-data.query/select-nodes"
    (let [broken-doc
          (tree/create-tree
            "university"
            {"name" "НГУ"}
            [["faculty" {"id" "fit"}
              [["student" {"id" "s-1" "course" "2"}
                [["name" {} ["Анна"]]]]
               ["student" {"id" "bad id!" "course" "9"}
                [["name" {} ["А"]]]]]]])
          res (s/validate broken-doc university-schema)
          formatted (s/format-errors res)]
      (is (= 3 (count (:errors res))))
      (is (= [["faculty" ["student" 2]]
              ["faculty" ["student" 2]]
              ["faculty" ["student" 2] "name"]]
             (mapv :path (:errors res))))
      (doseq [err (:errors res)]
        (is (some? (tree/find-node broken-doc (:path err))))
        (is (= 1 (count (q/select-nodes broken-doc (:path err) ".")))))
      (is (str/includes? formatted "1. [invalid-attribute-value]"))
      (is (str/includes? formatted "/university/faculty/student[2]/@id"))
      (is (str/includes? formatted "/university/faculty/student[2]/@course"))
      (is (str/includes? formatted "/university/faculty/student[2]/name/value[1]")))))

(deftest edn-file-persistence-and-deep-tree
  (testing "Сохранение и загрузка схемы из EDN-файла"
    (let [temp-file (java.io.File/createTempFile "test-schema" ".edn")
          file-path (.getAbsolutePath temp-file)]
      (try
        (is (= file-path (s/save-schema university-schema file-path)))
        (let [loaded (s/load-schema file-path)]
          (is (true? (s/valid? valid-university-doc loaded))))
        (is (thrown? clojure.lang.ExceptionInfo (s/save-schema university-schema "schema.txt")))
        (is (thrown? clojure.lang.ExceptionInfo (s/load-schema "schema.txt")))
        (finally
          (.delete temp-file)))))

  (testing "Глубоко вложенное рекурсивное дерево (1500 уровней) без переполнения стека"
    (let [deep-schema
          (s/create-schema
            {:root "branch"
             :elements {"branch" {:children [:choice "branch" "leaf"]}
                        "leaf"   {:attributes {"id" {:type :int :required true}}
                                  :value :string}}})
          valid-leaf ["leaf" {"id" "1"} ["дно"]]
          valid-doc  {:root (reduce (fn [n _] ["branch" {} [n]]) valid-leaf (range 1500))}
          bad-leaf   ["leaf" {"id" "not-int"} [42]]
          bad-doc    {:root (reduce (fn [n _] ["branch" {} [n]]) bad-leaf (range 1500))}]
      (is (true? (s/valid? valid-doc deep-schema)))
      (let [res (s/validate bad-doc deep-schema)]
        (is (= [:invalid-attribute-value :invalid-value-type]
               (error-codes res)))
        (is (= 1500 (count (:path (first (:errors res))))))))))

(defn -main [& _]
  (when-not (test/successful? (test/run-tests 'tree-data.schema-test))
    (System/exit 1)))
