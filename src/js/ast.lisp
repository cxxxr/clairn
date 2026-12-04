;;;; The abstract syntax tree of the JavaScript engine.
;;;;
;;;; The parser (parser.lisp) produces it; the later passes (lift.lisp,
;;;; scope.lisp, compile-*.lisp) consume it.  A node is a list whose car is a
;;;; keyword.  Names (identifiers, property names, labels, operators) are
;;;; Lisp strings in UTF-16 code units, like every JavaScript string of the
;;;; engine.  "expr" is an expression node, "stmt" a statement node,
;;;; "pattern" a binding or assignment pattern.
;;;;
;;;; ---- Program
;;;;
;;;;   (:program BODY . PLIST)
;;;;       BODY   list of stmt (and module items when :module)
;;;;       PLIST  :strict BOOL    the code starts with "use strict" or is a module
;;;;              :module BOOL
;;;;
;;;; ---- Functions
;;;;
;;;;   (:function NAME PARAMS BODY . PLIST)
;;;;       NAME    string or NIL
;;;;       PARAMS  list of pattern (see Patterns); the last may be (:rest pattern)
;;;;       BODY    list of stmt.  An arrow function with an expression body
;;;;               has BODY = ((:return expr)).
;;;;       PLIST   :kind      :normal | :arrow | :method | :getter | :setter
;;;;                          | :constructor (class constructor without heritage)
;;;;                          | :derived-constructor
;;;;                          | :field-init  (never made by the parser)
;;;;               :generator BOOL
;;;;               :async     BOOL
;;;;               :strict    BOOL   strict code (inherited or by directive, class bodies)
;;;;               :simple    BOOL   the parameter list is simple (identifiers only)
;;;;               :start :end       offsets into the source, for Function.prototype.toString
;;;;                                 (for methods: from the start of the property name or
;;;;                                 of the "static"/"async"/"get"/"*" before it)
;;;;               :line             1-based line of :start
;;;;
;;;;   (:class NAME HERITAGE MEMBERS . PLIST)
;;;;       NAME      string or NIL
;;;;       HERITAGE  expr or NIL
;;;;       MEMBERS   list of (:member KIND KEY VALUE STATIC)
;;;;           KIND   :constructor | :method | :get | :set | :field | :static-block
;;;;           KEY    string (canonical property name; a numeric literal key is
;;;;                  converted with Number::toString) | (:computed expr)
;;;;                  | (:private NAME)   NAME without the #
;;;;                  | NIL for :static-block
;;;;           VALUE  a :function node (for :constructor :method :get :set),
;;;;                  expr or NIL (the initializer of a :field),
;;;;                  list of stmt (:static-block)
;;;;           STATIC BOOL
;;;;       PLIST     :start :end   offsets of the class text
;;;;       The body of a class is strict code.  There is at most one
;;;;       :constructor member; its function has :kind :constructor or
;;;;       :derived-constructor.
;;;;
;;;; ---- Expressions
;;;;
;;;;   (:num VALUE)                 VALUE a double-float, or an integer when the
;;;;                                literal is integral and |VALUE| < 2^29
;;;;   (:str STRING)
;;;;   (:bigint INTEGER)
;;;;   (:regex PATTERN FLAGS)       both strings, not validated by the parser
;;;;   (:template STRINGS EXPRS)    untagged; (length STRINGS) = (length EXPRS) + 1,
;;;;                                STRINGS are the cooked strings
;;;;   (:tagged-template TAG COOKED RAW EXPRS)
;;;;                                TAG expr (a :member/:index keeps its this),
;;;;                                COOKED list of string-or-NIL (NIL = invalid escape),
;;;;                                RAW list of string
;;;;   (:true) (:false) (:null) (:this)
;;;;   (:id NAME)
;;;;   (:array ELEMENTS)            element: expr | (:hole) | (:spread expr)
;;;;   (:object PROPERTIES)         property:
;;;;       (:prop KEY expr)             KEY: string | (:computed expr)
;;;;       (:method KEY function)       function has :kind :method
;;;;       (:get KEY function) (:set KEY function)
;;;;       (:spread expr)
;;;;       (:proto expr)                __proto__: expr  (not shorthand, not computed)
;;;;       {a} is (:prop "a" (:id "a")).
;;;;       In an object literal that turns out to be a pattern,
;;;;       {a = 1} is only valid as a pattern; the parser converts it or
;;;;       signals a SyntaxError.
;;;;   (:function ...) (:class ...)
;;;;   (:unary OP expr)             OP: "-" "+" "!" "~" "typeof" "void" "delete"
;;;;   (:update OP PREFIX expr)     OP: "++" "--"; PREFIX BOOL
;;;;   (:binary OP left right)      OP: "+" "-" "*" "/" "%" "**" "==" "!=" "===" "!=="
;;;;                                "<" ">" "<=" ">=" "<<" ">>" ">>>" "&" "|" "^"
;;;;                                "in" "instanceof"
;;;;   (:private-in NAME expr)      #NAME in expr
;;;;   (:logical OP left right)     OP: "&&" "||" "??"
;;;;   (:assign OP target expr)     OP: "=" "+=" "-=" "*=" "/=" "%=" "**=" "<<=" ">>="
;;;;                                ">>>=" "&=" "|=" "^=" "&&=" "||=" "??="
;;;;                                target: (:id) (:member) (:index) (:private-member)
;;;;                                (:super-member) (:super-index), or, when OP is
;;;;                                "=", (:array-pattern) / (:object-pattern)
;;;;   (:cond test then else)
;;;;   (:call callee ARGS)          ARGS: list of expr | (:spread expr)
;;;;   (:optional-call callee ARGS) callee?.(args)
;;;;   (:new callee ARGS)
;;;;   (:member object NAME)        object.NAME
;;;;   (:optional-member object NAME)      object?.NAME
;;;;   (:index object expr)         object[expr]
;;;;   (:optional-index object expr)       object?.[expr]
;;;;   (:private-member object NAME)       object.#NAME
;;;;   (:optional-private-member object NAME)
;;;;   (:optional-chain expr)       wraps a whole chain that contains ?. ; when an
;;;;                                :optional-* link inside (reached through the
;;;;                                object/callee positions) finds null or
;;;;                                undefined, the value of the :optional-chain
;;;;                                is undefined.  (a?.b).c is
;;;;                                (:member (:optional-chain (:optional-member a "b")) "c").
;;;;   (:super-member NAME) (:super-index expr) (:super-call ARGS)
;;;;   (:seq EXPRS)                 comma operator, two or more
;;;;   (:yield expr-or-NIL DELEGATE)
;;;;   (:await expr)
;;;;   (:new-target) (:import-meta)
;;;;   (:import-call expr)          import(expr)
;;;;
;;;;   There is no node for parentheses.
;;;;
;;;; ---- Patterns (binding and assignment)
;;;;
;;;;   (:id NAME)                             or, in assignments, any simple target
;;;;   (:array-pattern ELEMENTS)              element: pattern | (:hole)
;;;;                                          | (:default pattern expr) | (:rest pattern)
;;;;   (:object-pattern PROPERTIES)           property: (:prop KEY value)
;;;;                                          KEY as in :object; value: pattern
;;;;                                          | (:default pattern expr);
;;;;                                          or (:rest pattern)
;;;;   A parameter with an initializer is (:default pattern expr); the rest
;;;;   parameter is (:rest pattern).
;;;;
;;;; ---- Statements
;;;;
;;;;   (:var KIND DECLARATIONS)     KIND :var | :let | :const
;;;;                                declaration: (pattern init-expr-or-NIL)
;;;;   (:function-declaration function)
;;;;   (:class-declaration class)
;;;;   (:expr expr)
;;;;   (:block STMTS)
;;;;   (:empty)
;;;;   (:if test then else-or-NIL)
;;;;   (:for init test update body) init: NIL | (:var ...) | expr; test, update: expr or NIL
;;;;   (:for-in left right body)    left: (:var KIND ((pattern NIL))) or a target/pattern
;;;;                                (Annex B "for (var x = 1 in o)": (:var :var ((pattern init))))
;;;;   (:for-of left right body AWAIT)
;;;;   (:while test body)
;;;;   (:do-while body test)
;;;;   (:return expr-or-NIL)
;;;;   (:break LABEL-or-NIL) (:continue LABEL-or-NIL)
;;;;   (:throw expr)
;;;;   (:try BLOCK HANDLER FINALIZER)   BLOCK list of stmt; HANDLER NIL or
;;;;                                (pattern-or-NIL . list of stmt); FINALIZER NIL
;;;;                                or (:finally . list of stmt)
;;;;   (:switch discriminant CASES) case: (test-expr-or-NIL . list of stmt);
;;;;                                NIL test is "default"
;;;;   (:labeled LABEL stmt)
;;;;   (:with object body)
;;;;   (:debugger)
;;;;
;;;; ---- Module items (only directly in the body of a module program)
;;;;
;;;;   (:import SPECIFIER BINDINGS)   SPECIFIER string; binding: (IMPORTED LOCAL) with
;;;;                                  IMPORTED a string ("default" for the default
;;;;                                  import) or :namespace
;;;;   (:export-named BINDINGS SPECIFIER-or-NIL)   binding: (LOCAL EXPORTED); with a
;;;;                                  SPECIFIER, LOCAL is the name in that module
;;;;   (:export-all SPECIFIER EXPORTED-or-NIL)     export * from / export * as x from
;;;;   (:export-default node)         node: expr, or (:function-declaration f) /
;;;;                                  (:class-declaration c) (whose name may be NIL)
;;;;   (:export-declaration stmt)     stmt: :var, :function-declaration, :class-declaration

(defpackage :clairn/js/ast
  (:use :cl :clairn/util))
(in-package :clairn/js/ast)

(defmacro node-type (node) `(car ,node))

(defun function-node-plist (fn) (cddddr fn))
(defun function-node-name (fn) (second fn))
(defun function-node-params (fn) (third fn))
(defun function-node-body (fn) (fourth fn))
(defun function-node-prop (fn key) (getf (cddddr fn) key))
