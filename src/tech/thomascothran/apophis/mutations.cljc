(ns tech.thomascothran.apophis.mutations)

(def default-swaps
  {`if #{`if-not}
   `if-not #{`if}
   `and  #{`or}
   `when #{`when-not}
   `when-not #{`when}
   `filter #{`remove}
   `empty? #{`seq `not-empty}
   `seq #{`empty?}
   `some? #{`any?}
   `boolean #{`not}
   `< #{`= `>}
   `+ #{`-}
   `* #{`/}
   `= #{`not=}})
