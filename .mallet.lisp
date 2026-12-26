(:mallet-config
 (:extends :default)

 ;; The files are indented by Emacs, with tabs.
 (:disable :no-tabs)

 ;; The file ends inside a form.  It is an experiment that nothing loads.
 (:ignore "Experiments/redraw2.lisp")

 ;; (nth-value 1 (ignore-errors ...)) is how the tests get a condition to
 ;; look at.
 (:for-paths ("Tests" "Applications/Demo/Tests")
   (:disable :no-ignore-errors)))
