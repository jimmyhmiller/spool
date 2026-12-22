(ns spool.java.javadoc
  "The classes with which a tool parses Java sources and their comments. A JVM
  without its development kit has them too, and answers that there is no
  compiler, as this runtime does."
  (:require [clojure.string :as str]
            [spool.java :refer [defclass! defstatics!]]))

(doseq [[name & bases] [["javax.swing.text.html.HTML$Tag" "java.lang.Object"]
                        ["javax.swing.text.html.HTMLEditorKit$Parser" "java.lang.Object"]
                        ["javax.swing.text.html.HTMLEditorKit$ParserCallback" "java.lang.Object"]
                        ["javax.lang.model.AnnotatedConstruct" "java.lang.Object"]
                        ["javax.lang.model.element.Element" "javax.lang.model.AnnotatedConstruct"]
                        ["javax.lang.model.element.ExecutableElement" "javax.lang.model.element.Element"]
                        ["javax.lang.model.element.TypeElement" "javax.lang.model.element.Element"]
                        ["javax.lang.model.element.VariableElement" "javax.lang.model.element.Element"]
                        ["javax.lang.model.element.ElementKind" "java.lang.Enum"]
                        ["javax.tools.ToolProvider" "java.lang.Object"]
                        ["jdk.javadoc.doclet.Doclet" "java.lang.Object"]
                        ["jdk.javadoc.doclet.DocletEnvironment" "java.lang.Object"]]]
  (defclass! name bases))

(defn- constants!
  "Static fields of a class, each with an object that prints as TEXT answers."
  [class names text]
  (defstatics! class
    (into {}
          (for [name names]
            [name (doto (spool.host/tagged-table (keyword class))
                    (spool.host/ref-put! :class class)
                    (spool.host/ref-put! :name (text name)))])))
  (__register-class-methods! (keyword class)
    {"toString" (fn [x] (spool.host/ref-get x :name))
     "name" (fn [x] (spool.host/ref-get x :name))}))

(constants! "javax.swing.text.html.HTML$Tag"
  ["A" "ADDRESS" "APPLET" "AREA" "B" "BASE" "BASEFONT" "BIG" "BLOCKQUOTE" "BODY" "BR" "CAPTION" "CENTER" "CITE"
   "CODE" "DD" "DFN" "DIR" "DIV" "DL" "DT" "EM" "FONT" "FORM" "FRAME" "FRAMESET" "H1" "H2" "H3" "H4" "H5" "H6"
   "HEAD" "HR" "HTML" "I" "IMG" "INPUT" "ISINDEX" "KBD" "LI" "LINK" "MAP" "MENU" "META" "NOFRAMES" "OBJECT" "OL"
   "OPTION" "P" "PARAM" "PRE" "S" "SAMP" "SCRIPT" "SELECT" "SMALL" "SPAN" "STRIKE" "STRONG" "STYLE" "SUB" "SUP"
   "TABLE" "TD" "TEXTAREA" "TH" "TITLE" "TR" "TT" "U" "UL" "VAR"]
  str/lower-case)
(constants! "javax.lang.model.element.ElementKind"
  ["PACKAGE" "ENUM" "CLASS" "ANNOTATION_TYPE" "INTERFACE" "ENUM_CONSTANT" "FIELD" "PARAMETER" "LOCAL_VARIABLE"
   "EXCEPTION_PARAMETER" "METHOD" "CONSTRUCTOR" "STATIC_INIT" "INSTANCE_INIT" "TYPE_PARAMETER" "OTHER"
   "RESOURCE_VARIABLE" "MODULE" "RECORD" "RECORD_COMPONENT" "BINDING_VARIABLE"]
  identity)

(defclass! "javax.swing.text.html.parser.ParserDelegator" ["javax.swing.text.html.HTMLEditorKit$Parser"]
  (fn [] (throw (UnsupportedOperationException. "ParserDelegator: this runtime has no parser for HTML"))))
(defstatics! "javax.tools.ToolProvider"
  {"getSystemDocumentationTool" (fn [] nil)
   "getSystemJavaCompiler" (fn [] nil)})
