(require '[tree-data.core :as tree]
         '[tree-data.schema :as s])

(def schema
  (s/create-schema
    {:root "university"
     :types {:course {:type :int :min 1 :max 6}
             :grade  {:type :int :min 2 :max 5}}
     :elements
     {"university"
      {:attributes {"name" {:type :non-empty-string :required true}}
       :children [:sequence
                  {:element "faculty" :min 1 :max :unbounded}
                  {:element "library" :min 0 :max 1}]}

      "faculty"
      {:attributes {"id"     {:type :non-empty-string :required true}
                    "active" :boolean}
       :children [:sequence {:element "student" :min 1 :max :unbounded}]}

      "student"
      {:attributes {"id"     {:type :int :min 1 :required true}
                    "course" {:type :course :required true}
                    "form"   [:enum "budget" "contract"]}
       :children [:all
                  "name"
                  {:element "grades" :min 0 :max 1}]}

      "name"
      {:value :non-empty-string}

      "grades"
      {:value [:array :grade]}

      "library"
      {:children [:choice {:min 0 :max :unbounded} "book"]}

      "book"
      {:attributes {"id" {:type :int :required true}}
       :value :non-empty-string}}}))

(def valid-doc
  (tree/create-tree
    "university"
    {"name" "НГУ"}
    [["faculty" {"id" "fit" "active" "true"}
      [["student" {"id" "1" "course" "3" "form" "budget"}
        [["grades" {} [[5 4 5]]]
         ["name" {} ["Анна"]]]]]]
     ["library" {}
      [["book" {"id" "10"} ["Clojure"]]]]]))

(println "Проверка корректного документа:")
(println (s/format-errors (s/validate valid-doc schema)))

(def invalid-doc
  (tree/create-tree
    "university"
    {}
    [["library" {}
      [["book" {"id" "abc"} [42]]]]
     ["faculty" {"id" "fit" "extra" "no"}
      []]]))

(println "\nПроверка некорректного документа:")
(println (s/format-errors (s/validate invalid-doc schema)))
