(ns broch.core-test
  (:require [broch.core :as b]
            [broch.impl :as impl]
            [broch.numbers :refer [add sub mul div js-ratio->number]]
            [clojure.test :refer [deftest is are testing run-tests]]
            [cljs.reader :refer [read-string]]))

(declare thrown? thrown-with-msg?)

(def unit-fns (->> (ns-interns 'broch.core)
                   (filter (fn [[_ v]]
                             (try (b/quantity? (v))
                                  (catch js/Error _ false))))
                   (map second)))
(deftest readers
  (doseq [u unit-fns]
    (let [quantity (u 123)]
      (is (= quantity (read-string (pr-str quantity)))))))

(deftest printing
  (are [x y] (= x y)
    "#broch/quantity[0.25 \"km\"]" (pr-str (b/kilometers 0.25))
    "#broch/quantity[1.852 \"km\"]" (pr-str (b/kilometers (b/nautical-miles 1)))))

(deftest api
  (testing "for units"
    (let [m (b/meters 123)]
      (is (b/quantity? m))
      (are [x y] (= x y)
        :length (b/measure m)
        "m" (b/symbol m)
        {:length 1 :broch/scaled 1} (b/composition m)
        123 (b/num m)
        1234 (b/num (b/with-num m 1234))
        #broch/quantity[124 "m"] (b/boxed inc m)
        (b/from-edn [123 "m"]) m
        [123 "m"] (b/to-edn m))))
  (testing "for numbers"
    (let [n 123.456]
      (is (not (b/quantity? n)))
      (are [x y] (= x y)
        nil (b/measure n)
        nil (b/symbol n)
        nil (b/composition n)
        n (b/num n)
        124.456 (b/boxed inc n)))))

(deftest nicest
  (are [x y] (= x y)
    [100 "NM"] (b/to-edn (b/nicest (b/meters 185200)))
    [185.2 "km"] (b/to-edn (b/nicest (b/meters 185200) [b/meters b/kilometers]))
    [0.1016 "m"] (b/to-edn (b/nicest #broch/quantity[1/3 "ft"] [b/feet b/meters])))
  (is (thrown? ExceptionInfo (b/nicest (b/meters 1) [1]))))


(deftest composition
  (testing "computing scale"
    (is (== 1 (:broch/scaled (b/composition (b/kilograms-per-cubic-meter 1)))))
    (is (= (div 5 18) (:broch/scaled (b/composition (b/kilometers-per-hour 1)))))
    (is (== 3600000 (:broch/scaled (b/composition (b/kilowatt-hours 1)))))))

(deftest invertible-conversion
  (doseq [u unit-fns]
    (let [units-of-same-measure (filter #(= (b/measure (u)) (b/measure (%))) unit-fns)]
      (doseq [v units-of-same-measure]
        (testing (str "Functions: \n" u "\n" v)
          (is (= (b/num (u 123)) (b/num (u (v (u 123)))))))))))

(deftest conversion
  (testing "accuracy"
    (is (= 32.808398950131235 (js-ratio->number (b/num (b/feet (b/meters 10))))))
    (is (= 393.7007874015748 (js-ratio->number (b/num (b/inches (b/meters 10))))))
    (is (= 10.936132983377078 (js-ratio->number (b/num (b/yards (b/meters 10))))))
    (is (= 0.006213711922373339 (js-ratio->number (b/num (b/miles (b/meters 10))))))
    (is (= 4046.8564224 (b/num (b/square-meters (b/acres 1))))))
  (testing "prefers closest unit"
    (is (= "m/s" (b/symbol (b/* #broch/quantity[3 "m/s²"] #broch/quantity[3 "s"]))))
    (is (= "kWh" (b/symbol (b/* #broch/quantity[12 "kW"] #broch/quantity[5 "h"]))))
    (is (= "lbs/in²" (b/symbol (b// #broch/quantity[2 "lbs"] #broch/quantity[30 "in²"]))))
    (is (= "t/h" (b/symbol (b// #broch/quantity[2 "t"] #broch/quantity[1 "h"])))))
  (testing "changing denominator"
    (is (= #broch/quantity[36 "km/h"] #broch/quantity[36 "km/h"]))
    (is (= #broch/quantity[36 "km/h"] (b/kilometers-per-hour (b/meters-per-second 10))))
    (is (= (b/kilograms-per-square-meter (b/kilograms-per-square-centimeter 10))
           (b// (b/kilograms 10) (b/square-meters (b/square-centimeters 1))))))
  (testing "finds closest option for composition without an unscaled unit"
    (assert (not (get @impl/symbol-registry "NM/l")))       ; <- must not exist for this test to be valid
    (b/defunit nautical-miles-per-cubic-meter :distance-per-volume "NM/m³" {b/nautical-miles 1 b/cubic-meters -1})
    (is (= "NM/m³" (b/symbol (b// (b/nautical-miles 3) (b/liters 1000)))))

    (assert (not (get @impl/symbol-registry "cm/l")))       ; <- must not exist for this test to be valid
    (b/defunit centimeters-per-deciliter :distance-per-volume "cm/dl" {b/centimeters 1 b/deciliters -1})
    (is (= "cm/dl" (b/symbol (b// (b/centimeters 1) (b/liters 10)))))))

(deftest comparison
  (is (= #broch/quantity[1000 "m"] #broch/quantity[1 "km"]))
  (is (b/< #broch/quantity[1 "ft"] #broch/quantity[1 "m"]))
  (is (b/> #broch/quantity[1 "h"] #broch/quantity[1 "min"]))
  (testing "numbers and ratios, in either order"
    (doseq [unit [identity b/meters]
            :let [third (unit (b// 1 3))
                  half  (unit (b// 1 2))
                  one   (unit 1)]]
      (is (b/< third one))
      (is (b/> one third))
      (is (not (b/< one third)))
      (is (not (b/> third one)))
      (is (not (b/< third third)))
      (is (not (b/> third third)))
      (is (b/< third half one))
      (is (b/> one half third))
      (is (not (b/< third one half)))
      (is (b/<= third third one))
      (is (b/>= one third third))))
  (testing "different measures can't be compared"
    (is (thrown? js/Error (b/< (b/meters 1) (b/seconds 2))))))

(deftest arithmetic
  (are [x y] (= x y)
    #broch/quantity[-0.609344 "km"] (b/- #broch/quantity[1 "km"] #broch/quantity[1 "mi"])
    #broch/quantity[149.8496 "m"] (b/+ (b/meters 134) (b/feet 52))
    #broch/quantity[118.1504 "m"] (b/- (b/meters 134) (b/feet 52))
    #broch/quantity[402 "m"] (b/* (b/meters 134) 3)
    #broch/quantity[134/3 "m"] (b// (b/meters 134) 3)
    #broch/quantity[3 "m/s"] (b// #broch/quantity[9 "m"] #broch/quantity[3 "s"])
    #broch/quantity[2 "h"] (b// #broch/quantity[4 "Wh"] #broch/quantity[2 "W"])
    #broch/quantity[2 "h"] (b// #broch/quantity[4 "kWh"] (b/* 1000 #broch/quantity[2 "W"]))
    #broch/quantity[2 "J"] (b/* #broch/quantity[1 "N"] #broch/quantity[2 "m"])
    #broch/quantity[0.5 "Hz"] (b// 1 #broch/quantity[2 "s"])))

(deftest advanced-arithmetic
  (are [x y] (= x y)
    1.5 (b// #broch/quantity[3 "m"] #broch/quantity[2 "m"])
    #broch/quantity[0.012 "N"] (b// #broch/quantity[12 "J"] #broch/quantity[1 "km"])
    #broch/quantity[12000 "J"] (b/* #broch/quantity[12 "N"] #broch/quantity[1 "km"])
    #broch/quantity[1/450 "m/s²"] (b// #broch/quantity[8 "m/s"] #broch/quantity[1 "h"])))

(deftest number-handling
  (testing "regular numbers"
    (is (not (b/quantity? 123)))
    (is (nil? (b/measure 123)))
    (is (nil? (b/symbol 123)))
    (is (= 123 (b/num 123)))
    (is (thrown? js/Error (b/with-num 1 123)))
    (is (= 2 (b/boxed #(b/+ % 1) 1)))
    (is  (b// (b/meters 4) -2)))
  (testing "JSRatios"
    (is (not (b/quantity? (b// 1 3))))
    (is (nil? (b/measure (b// 1 3))))
    (is (nil? (b/symbol (b// 1 3))))
    (is (= (b// 1 3) (b/num (b// 1 3))))
    (is (thrown? js/Error (b/with-num 1 (b// 1 3))))
    (is (= (b// 4 3) (b/boxed #(b/+ % 1) (b// 1 3))))
    (is (= (b/kilograms 0) (b/max (b/kilograms 0) (b// (b/kilograms -1) 3))))
    (is (= (b/kilograms 0) (b/min (b/kilograms 0) (b// (b/kilograms 1) 3))))
    (is (b/< (b// (b/kilograms -1) 3) (b/kilograms 0)))
    (is (b/> (b/kilograms 0) (b// (b/kilograms -1) 3))))
  (testing "negative divisors"
    (is (= (b/meters -2) (b// (b/meters 4) -2)))
    (is (= (b// -1 3) (b// 1 -3)))
    (is (= (b// 1 3) (b// -1 -3)))
    (is (b/< (b// (b/kilograms 1) -3) (b/kilograms 0)))
    (is (= (b/kilograms 0) (b/max (b// (b/kilograms 1) -3) (b/kilograms 0)))))
  (testing "dividing by zero throws"
    (is (thrown-with-msg? js/Error #"Divide by zero" (b// 1 0)))
    (is (thrown-with-msg? js/Error #"Divide by zero" (b// 0 0)))
    (is (thrown-with-msg? js/Error #"Divide by zero" (b// (b// 1 3) 0)))
    (is (thrown-with-msg? js/Error #"Divide by zero" (b// (b/meters 1) 0)))
    (is (thrown-with-msg? js/Error #"Divide by zero" (b// (b/meters 1) (b/seconds 0))))
    (is (= 0 (b// 0 3)))))

(deftest nil-handling
  (is (thrown? js/Error (b/measure nil)))
  (is (thrown? js/Error (b/symbol nil)))
  (is (thrown? js/Error (b/num nil)))
  (is (= (b/nautical-miles nil) (b/nautical-miles (b/meters nil)))))

(deftest compatible-units
  (is (= (b/nautical-miles 1) (b/nautical-miles (b/meters 1852))))
  (is (= (b/hertz 1) (b/hertz (b/becquerels 1)))))


(deftest min-max
  (is (= (b/meters 10) (b/min (b/meters 10))))
  (is (= (b/meters 7) (b/min (b/meters 10) (b/meters 7))))
  (is (= (b/meters 7) (b/min (b/meters 10) 7)))

  (is (= (b/meters 10) (b/max (b/meters 10))))
  (is (= (b/meters 10) (b/max (b/meters 10) (b/meters 7))))
  (is (= (b/meters 10) (b/max (b/meters 10) 7)))

  (is (= (b/meters 10) (b/min (b/meters 10) (b/max (b/kilometers 7) (b/meters 8)))))
  (is (= (b/kilometers 7) (b/max (b/meters 10) (b/kilometers 7) 88))))

(deftest symbol->measure-test
  (is (= :mass (b/symbol->measure "kg")))
  (is (= :speed (b/symbol->measure "m/s")))
  (is (nil? (b/symbol->measure "undefined"))))

(deftest measure->symbol-test
  (is (contains? (b/measure->symbols :mass) "kg"))
  (is (contains? (b/measure->symbols :speed) "m/s"))
  (is (empty? (b/measure->symbols :undefined)))
  )

(deftest standard-unit-test
  (is (= "kg" (b/standard-unit :mass)))
  (is (= "m/s" (b/standard-unit :speed))))

(deftest symbol->composition-test
  (is (= {:broch/scaled 1, :mass 1} (b/symbol->composition "kg")))
  (is (= {:length 1, :broch/scaled 1, :time -1} (b/symbol->composition "m/s"))))


(comment
  (run-tests)
  )
