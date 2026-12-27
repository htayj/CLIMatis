# Find names that two files define in the same package. The second definition
# replaces the first one, and otherwise only a clean build says so. What is in
# COMMON-LISP-USER is left out, because these are programs that are not loaded
# together.

FNR == 1 { package = "common-lisp-user" }

{ line = tolower($0) }

line ~ /^\((cl:)?in-package / {
  package = line
  sub(/^\((cl:)?in-package +#?:?/, "", package)
  sub(/\).*$/, "", package)
}

package != "common-lisp-user" && match(line, /^\((defun|defmacro|defgeneric|defvar|defparameter|defconstant|defclass|defstruct|define-condition) +/) {
  operator = substr(line, 2, RLENGTH - 1)
  sub(/ +$/, "", operator)
  name = substr(line, RLENGTH + 1)
  if (name ~ /^\(setf /) {
    sub(/\).*$/, ")", name)
  } else {
    sub(/^\(/, "", name)
    sub(/[ ()].*$/, "", name)
  }
  sub(/::/, ":", name)
  kind = "class"
  if (operator ~ /^(defun|defmacro|defgeneric)$/) kind = "function"
  if (operator ~ /^(defvar|defparameter|defconstant)$/) kind = "variable"
  key = kind " " (index(name, ":") ? name : package ":" name)
  if (!(key in file)) {
    file[key] = FILENAME
    row[key] = FNR
  } else if (file[key] != FILENAME) {
    print FILENAME ":" FNR ":1: warning: The " kind " " name " is also defined in " \
      file[key] ":" row[key] " [defined-twice]"
  }
}
