;; code for loading data from jmdict dump

(in-package :ichiran/dict)

;;; Deferred DAO insertion
;;;
;; Postmodern's MAKE-DAO inserts immediately.  During a bulk load we instead
;; collect DAO instances and write them in dependency order with multi-row
;; INSERT statements.  Outside a DAO batch COLLECT-DAO deliberately falls back
;; to MAKE-DAO, so the maintenance functions which use these helpers retain
;; their original immediate semantics.

(defvar *dao-batch* nil)
(defparameter *dao-batch-row-limit* 5000)
(defparameter *dao-insert-chunk-size* 1000)
(defparameter *dao-id-batch-size* 1000)

(defparameter *dao-flush-order*
  '(entry kanji-text kana-text restricted-readings sense gloss sense-prop
    conjugation conj-prop conj-source-reading))

(defstruct (dao-batch (:constructor make-dao-batch ()))
  (rows (make-hash-table :test 'eq))
  (id-cache (make-hash-table :test 'equal))
  (next-seq nil)
  (collected-max-seq nil)
  (row-count 0))

(defmacro with-loader-connection (&body body)
  "Reuse the current loading connection, or open one for a standalone call."
  `(if postmodern:*database*
       (progn ,@body)
       (with-connection *connection* ,@body)))

(defmacro with-dao-batch (&body body)
  "Collect DAOs in BODY and flush them on normal exit.
Nested batches share the active batch and its connection."
  `(if *dao-batch*
       (progn ,@body)
       (let ((*dao-batch* (make-dao-batch)))
         (multiple-value-prog1
             (progn ,@body)
           (flush-daos)))))

(defun dao-plain-name (name)
  (string-downcase (substitute #\_ #\- (string name))))

(defun dao-sql-name (name)
  ;; Quoting every identifier also handles columns such as conjugation.from.
  (s-sql:to-sql-name (dao-plain-name name) :literal))

(defun dao-slot-name (slot)
  (closer-mop:slot-definition-name slot))

(defun dao-serial-type-p (type)
  (cond
    ((symbolp type)
     (member (string-downcase (symbol-name type))
             '("serial" "bigserial") :test #'equal))
    ((consp type) (some #'dao-serial-type-p type))
    (t nil)))

(defun dao-class-slots (class)
  (unless (postmodern:class-finalized-p class)
    (postmodern:finalize-inheritance class))
  (postmodern::dao-column-slots class))

(defun database-max-seq ()
  (let ((max-seq (query (:select (:max 'seq) :from 'entry) :single)))
    (if (or (null max-seq) (eql max-seq :null)) 0 max-seq)))

(defun note-entry-seq (seq)
  "Remember an entry sequence without querying the database again.
NEXT-SEQ returns the current high-water mark; collecting an entry advances it."
  (when *dao-batch*
    (let ((batch *dao-batch*))
      (if (dao-batch-next-seq batch)
          (setf (dao-batch-next-seq batch)
                (max (dao-batch-next-seq batch) (1+ seq)))
          (setf (dao-batch-collected-max-seq batch)
                (max (or (dao-batch-collected-max-seq batch) 0) seq))))))

(defun next-seq ()
  (if *dao-batch*
      (let ((batch *dao-batch*))
        (unless (dao-batch-next-seq batch)
          (setf (dao-batch-next-seq batch)
                (1+ (max (database-max-seq)
                         (or (dao-batch-collected-max-seq batch) 0)))))
        (dao-batch-next-seq batch))
      (1+ (database-max-seq))))

(defun allocate-dao-id (class slot)
  "Allocate serial IDs in batches, making parent IDs available immediately."
  (let* ((key (cons (class-name class) (dao-slot-name slot)))
         (cache (dao-batch-id-cache *dao-batch*)))
    (unless (gethash key cache)
      (setf (gethash key cache)
            (query "SELECT nextval(pg_get_serial_sequence($1, $2)::regclass) FROM generate_series(1, $3)"
                   (dao-plain-name (postmodern::dao-table-name class))
                   (dao-plain-name (postmodern::slot-sql-name slot))
                   *dao-id-batch-size* :column)))
    (pop (gethash key cache))))

;;; In-memory conjugation indexes
;;;
;; The conjugation generator performs several lookups for every generated
;; form.  Each bounded batch prefetches only the rows its matrices can inspect,
;; then updates the indexes whenever a DAO is collected.  Pending and flushed
;; rows therefore behave identically without retaining a load-wide cache.

(defvar *conjugation-context* nil)

(defstruct (conjugation-reading (:conc-name crd-)
            (:constructor make-conjugation-reading (seq text ord kanji-p conjugate-p)))
  seq text ord kanji-p conjugate-p)

(defstruct (conjugation-record (:conc-name crec-)
            (:constructor make-conjugation-record (id seq from via)))
  id seq from via)

(defstruct (conjugation-context (:conc-name cc-)
            (:constructor make-conjugation-context ()))
  (readings-by-seq (make-hash-table :test 'eql))
  (seqs-by-text (make-hash-table :test 'equal))
  (text-seq-keys (make-hash-table :test 'equal))
  (duplicate-readings (make-hash-table :test 'equal))
  (kanji-seqs (make-hash-table :test 'eql))
  (source-seqs (make-hash-table :test 'eql))
  (pos-by-seq (make-hash-table :test 'eql))
  (conjugations-by-key (make-hash-table :test 'equal))
  (props-by-conj-id (make-hash-table :test 'eql))
  (sources-by-conj-id (make-hash-table :test 'eql)))

(defun context-add-reading (context seq text ord kanji-p conjugate-p &optional (full-p t))
  (let ((text-key (cons kanji-p text))
        (seq-key (list kanji-p text seq))
        (duplicate-key (list seq kanji-p text)))
    (when (gethash seq-key (cc-text-seq-keys context))
      (setf (gethash duplicate-key (cc-duplicate-readings context)) t))
    (unless (gethash seq-key (cc-text-seq-keys context))
      (setf (gethash seq-key (cc-text-seq-keys context)) t)
      (push seq (gethash text-key (cc-seqs-by-text context))))
    (when kanji-p
      (setf (gethash seq (cc-kanji-seqs context)) t))
    (when full-p
      (push (make-conjugation-reading seq text ord kanji-p conjugate-p)
            (gethash seq (cc-readings-by-seq context))))))

(defun context-add-conjugation-record (context id seq from via)
  (push (make-conjugation-record id seq from (or via :null))
        (gethash (list from seq (or via :null)) (cc-conjugations-by-key context))))

(defun context-add-conjugation (context conj)
  (context-add-conjugation-record context (id conj) (seq conj) (seq-from conj)
                                  (seq-via conj)))

(defun context-add-prop (context conj-id-value conj-type pos neg fml)
  (let ((props (or (gethash conj-id-value (cc-props-by-conj-id context))
                   (setf (gethash conj-id-value (cc-props-by-conj-id context))
                         (make-hash-table :test 'equal)))))
    (setf (gethash (list conj-type pos neg fml) props) t)))

(defun context-add-source (context conj-id-value text source-text)
  (let ((sources (or (gethash conj-id-value (cc-sources-by-conj-id context))
                     (setf (gethash conj-id-value (cc-sources-by-conj-id context))
                           (make-hash-table :test 'equal)))))
    (setf (gethash (list text source-text) sources) t)))

(defun context-note-dao (context object)
  (typecase object
    (kanji-text
     (context-add-reading context (seq object) (text object) (ord object)
                          t (conjugate-p object)
                          (gethash (seq object) (cc-source-seqs context))))
    (kana-text
     (context-add-reading context (seq object) (text object) (ord object)
                          nil (conjugate-p object)
                          (gethash (seq object) (cc-source-seqs context))))
    (sense-prop
     (when (and (equal (tag object) "pos")
                (gethash (seq object) (cc-source-seqs context)))
       (push (text object) (gethash (seq object) (cc-pos-by-seq context)))))
    (conjugation (context-add-conjugation context object))
    (conj-prop
     (context-add-prop context (conj-id object) (conj-type object) (pos object)
                       (conj-neg object) (conj-fml object)))
    (conj-source-reading
     (context-add-source context (conj-id object) (text object) (source-text object)))))

(defun context-seq-candidates (context kanji-readings kana-readings)
  (let* ((requests
           (append (loop for text in kanji-readings collect (cons t text))
                   (loop for text in kana-readings collect (cons nil text))))
         (candidate-lists
           (mapcar (lambda (key) (gethash key (cc-seqs-by-text context))) requests)))
    (when (every #'identity candidate-lists)
      (let ((candidates (car (sort candidate-lists #'< :key #'length))))
        (sort
         (remove-duplicates
          (loop for seq in candidates
                when (and (every (lambda (key)
                                   (and (gethash (list (car key) (cdr key) seq)
                                                 (cc-text-seq-keys context))
                                        (not (gethash (list seq (car key) (cdr key))
                                                      (cc-duplicate-readings context)))))
                                 requests)
                          (or kanji-readings
                              (not (gethash seq (cc-kanji-seqs context)))))
                collect seq)
          :test #'=)
         #'<)))))

;; Source rows are accumulated with PUSH; reverse them to retain query order
;; for readings and parts of speech.
(defun context-entry-readings (context seq &key conjugate-only)
  (loop for reading in (reverse (gethash seq (cc-readings-by-seq context)))
        when (or (not conjugate-only) (crd-conjugate-p reading))
        collect (list (crd-text reading) (crd-ord reading)
                      (if (crd-kanji-p reading) 1 0))))

(defun context-original-readings (context seq)
  (remove-duplicates
   (mapcar #'crd-text (gethash seq (cc-readings-by-seq context)))
   :test 'equal))

(defun context-posi (context seq)
  (remove-duplicates (reverse (gethash seq (cc-pos-by-seq context))) :test 'equal))

(defun context-indexed-source-p (context seq)
  (gethash seq (cc-source-seqs context)))

(defun ensure-context-source (context seq)
  "Return true for entries indexed at context creation.
For a generated entry, flush pending rows so the database fallback can read it."
  (unless (context-indexed-source-p context seq)
    (when *dao-batch* (flush-daos)))
  (context-indexed-source-p context seq))

(defun collect-dao (type &rest args &key &allow-other-keys)
  "Make a DAO, deferring its insertion when a bulk batch is active."
  (if (not *dao-batch*)
      (let ((instance (apply #'make-dao type args)))
        (when *conjugation-context*
          (context-note-dao *conjugation-context* instance))
        instance)
      (let* ((class (if (symbolp type) (find-class type) type))
             (slots (dao-class-slots class))
             (instance (apply #'make-instance class args)))
        (dolist (slot slots)
          (let ((name (dao-slot-name slot)))
            (when (and (dao-serial-type-p (postmodern::column-type slot))
                       (not (slot-boundp instance name)))
              (setf (slot-value instance name)
                    (allocate-dao-id class slot)))))
        (when (eq (class-name class) 'entry)
          (note-entry-seq (slot-value instance 'seq)))
        (when *conjugation-context*
          (context-note-dao *conjugation-context* instance))
        (push instance (gethash (class-name class) (dao-batch-rows *dao-batch*)))
        (incf (dao-batch-row-count *dao-batch*))
        instance)))

(defun dao-object-columns (object)
  "Return (SQL identifier . value) pairs for bound DAO columns."
  (loop for slot in (dao-class-slots (class-of object))
        for name = (dao-slot-name slot)
        unless (postmodern::ghost slot)
        when (slot-boundp object name)
        collect (cons (dao-sql-name (postmodern::slot-sql-name slot))
                      (slot-value object name))))

(defun dao-flush-order (rows)
  (let ((remaining (loop for name being the hash-keys of rows collect name)))
    (append (remove-if-not (lambda (name) (member name remaining))
                           *dao-flush-order*)
            (sort (set-difference remaining *dao-flush-order*)
                  #'string< :key #'symbol-name))))

(defun split-list-into-chunks (list size)
  (let (chunks)
    (loop while list
          do (let (chunk)
               (dotimes (i size)
                 (declare (ignore i))
                 (when list (push (pop list) chunk)))
               (push (nreverse chunk) chunks)))
    (nreverse chunks)))

(defun insert-dao-rows (class-name columns rows)
  (let ((table (dao-sql-name
                (postmodern::dao-table-name (find-class class-name))))
        (columns (mapcar (lambda (column) `(:raw ,column)) columns)))
    (execute
     (s-sql:sql-compile
      `(:insert-rows-into (:raw ,table) :columns ,@columns :values ,rows)))))

(defun write-dao-class (class-name objects)
  (let ((groups (make-hash-table :test 'equal)))
    ;; Group rows by their bound columns.  This lets optional DAO slots keep
    ;; their database defaults without requiring one INSERT per row.
    (dolist (object (reverse objects))
      (let* ((columns (dao-object-columns object))
             (names (mapcar #'car columns)))
        (push (mapcar #'cdr columns) (gethash names groups))))
    (maphash
     (lambda (columns rows)
       (dolist (chunk (split-list-into-chunks (nreverse rows)
                                              *dao-insert-chunk-size*))
         (insert-dao-rows class-name columns chunk)))
     groups)))

(defun flush-daos ()
  "Insert all currently collected DAO instances in foreign-key order."
  (when (and *dao-batch* (plusp (dao-batch-row-count *dao-batch*)))
    (let ((rows (dao-batch-rows *dao-batch*)))
      (flet ((write-all ()
               (dolist (class-name (dao-flush-order rows))
                 (write-dao-class class-name (gethash class-name rows)))))
        ;; Do not start a nested transaction when a caller already has one.
        (if (zerop postmodern::*transaction-level*)
            (with-transaction () (write-all))
            (write-all)))
      (setf (dao-batch-rows *dao-batch*) (make-hash-table :test 'eq)
            (dao-batch-row-count *dao-batch*) 0))))

(defun maybe-flush-daos ()
  (when (and *dao-batch*
             (>= (dao-batch-row-count *dao-batch*) *dao-batch-row-limit*))
    (flush-daos)))

(defun pending-objects (class-name)
  (when *dao-batch*
    (gethash class-name (dao-batch-rows *dao-batch*))))

(defun reading-list-matches-p (actual expected)
  (and (every (lambda (text) (member text actual :test #'equal)) expected)
       (= (count-if (lambda (text) (member text expected :test #'equal)) actual)
           (length expected))))

(defun pending-seq-candidates (kanji-readings kana-readings)
  "Find sequences for readings which are still only in the DAO batch."
  (when *dao-batch*
    (let ((index (make-hash-table :test 'equal)))
      (dolist (object (append (pending-objects 'kanji-text)
                              (pending-objects 'kana-text)))
        (let* ((table (if (typep object 'kanji-text) 'kanji-text 'kana-text))
               (key (list table (seq object))))
          (push (text object) (gethash key index))))
      (loop for entry in (pending-objects 'entry)
            for seq = (seq entry)
            for kt = (gethash (list 'kanji-text seq) index)
            for rt = (gethash (list 'kana-text seq) index)
            when (and (reading-list-matches-p rt kana-readings)
                      (if kanji-readings
                          (reading-list-matches-p kt kanji-readings)
                          (not kt)))
            collect seq))))

(defun database-seq-candidates (kanji-readings kana-readings)
  (if kanji-readings
      (query
       (:intersect
        (:select 'seq :from 'kanji-text
                 :where (:and (:in 'text (:set kanji-readings)))
                 :group-by 'seq
                 :having (:= (:count 'id) (length kanji-readings)))
        (:select 'seq :from 'kana-text
                 :where (:and (:in 'text (:set kana-readings)))
                 :group-by 'seq
                 :having (:= (:count 'id) (length kana-readings))))
       :column)
      (query
       (:select 'r.seq
                :from (:as 'kana-text 'r)
                :left-join (:as 'kanji-text 'k) :on (:= 'r.seq 'k.seq)
                :where (:and (:is-null 'k.text)
                             (:in 'r.text (:set kana-readings)))
                :group-by 'r.seq
                :having (:= (:count 'r.id) (length kana-readings)))
       :column)))

(defun conjugation-seq-candidates (kanji-readings kana-readings)
  (if *conjugation-context*
      (context-seq-candidates *conjugation-context* kanji-readings kana-readings)
      (sort (remove-duplicates
             (append (database-seq-candidates kanji-readings kana-readings)
                     (pending-seq-candidates kanji-readings kana-readings))
             :test #'=)
            #'<)))

(defun same-via-p (a b)
  (eql (or a :null) (or b :null)))

(defun pending-conjugation (from seq via)
  (find-if (lambda (conj)
             (and (= from (seq-from conj))
                  (= seq (seq conj))
                  (same-via-p via (seq-via conj))))
           (pending-objects 'conjugation)))

(defun existing-conjugation (from seq via new-entry-p)
  (if *conjugation-context*
      (gethash (list from seq (or via :null))
               (cc-conjugations-by-key *conjugation-context*))
      (let ((pending (pending-conjugation from seq via)))
        (cond
          (pending (list pending))
          (new-entry-p nil)
          (via (select-dao 'conjugation (:and (:= 'from from) (:= 'seq seq) (:= 'via via))))
          (t (select-dao 'conjugation (:and (:= 'from from) (:= 'seq seq) (:is-null 'via))))))))

(defun conjugation-prop-exists-p (conj-id-value conj-type pos neg fml)
  (flet ((matches-p (prop)
           (and (= conj-id-value (conj-id prop))
                (= conj-type (conj-type prop))
                (equal pos (pos prop))
                (equal neg (conj-neg prop))
                (equal fml (conj-fml prop)))))
    (if *conjugation-context*
        (let ((props (gethash conj-id-value
                              (cc-props-by-conj-id *conjugation-context*))))
          (and props (gethash (list conj-type pos neg fml) props)))
        (or (select-dao 'conj-prop
                        (:and (:= 'conj-id conj-id-value)
                              (:= 'conj-type conj-type)
                              (:= 'pos pos)
                              (:=== 'neg neg)
                              (:=== 'fml fml)))
            (find-if #'matches-p (pending-objects 'conj-prop))))))

(defun conjugation-old-source-readings (conj-id-value old-conj-p)
  (when old-conj-p
    (if *conjugation-context*
        (let ((sources (gethash conj-id-value
                                (cc-sources-by-conj-id *conjugation-context*))))
          (when sources
            (loop for key being the hash-keys of sources collect key)))
        (append
         (query (:select 'text 'source-text :from 'conj-source-reading
                         :where (:= 'conj-id conj-id-value)))
         (loop for csr in (pending-objects 'conj-source-reading)
               when (= conj-id-value (conj-id csr))
               collect (list (text csr) (source-text csr)))))))

;; TODO: refactor into a separate package

(defun init-tables ()
  (with-loader-connection
    (let ((tables '(entry kanji-text kana-text sense gloss sense-prop conjugation conj-prop
                    conj-source-reading restricted-readings)))
      (loop for table in (reverse tables)
         do (drop-table table :if-exists t))
      (loop for table in tables
         do (create-table table)))))

;; Taken from webgunk so that ichiran doesn't depend on it
;; strip-whitespace option is removed as it doesn't look necessary in this case
(defun node-text (node &rest args &key test)
  (let (values result)
    (when (or (not test) (funcall test node))
      (dom:do-node-list (node (dom:child-nodes node))
        (let ((val (case (dom:node-type node)
                     (:element (apply #'node-text node args))
                     (:text (dom:node-value node)))))
          (push val values))))
    (setf result (apply #'concatenate 'string (nreverse values)))))

(defmacro do-node-list-ord ((ord-var node-var node-list) &body body)
  `(let ((,ord-var 0))
     (dom:do-node-list (,node-var ,node-list)
       ,@body
       (incf ,ord-var))))

(defun insert-readings (node-list tag table seq pri)
  (let (to-add primary-nokanji)
    (do-node-list-ord (ord node node-list)
      (let* ((reading-node (dom:item (dom:get-elements-by-tag-name node tag) 0))
             (reading-text (node-text reading-node))
             (common :null) (skip nil) (nokanji nil)
             (pri-tags nil))
        (dom:do-node-list (node (dom:get-elements-by-tag-name node "re_inf"))
          (when (equal (node-text node) "ok")
            (setf skip t)))
        (unless skip
          (when (< 0 (dom:length (dom:get-elements-by-tag-name node "re_nokanji")))
            (setf nokanji t))
          (dom:do-node-list (node (dom:get-elements-by-tag-name node "re_restr"))
            (let ((restr (node-text node)))
              (collect-dao 'restricted-readings :seq seq :reading reading-text :text restr)))
          (dom:do-node-list (node (dom:get-elements-by-tag-name node pri))
            (let ((pri-tag (node-text node)))
              (push pri-tag pri-tags)
              (if (eql common :null) (setf common 0))
              (when (alexandria:starts-with-subseq "nf" pri-tag)
                (setf common (parse-integer pri-tag :start 2)))))
          (push (list reading-text common nokanji (format nil "~{[~a]~}" (nreverse pri-tags)))
                to-add))))
    (setf to-add (nreverse to-add))
    (loop for (reading-text common nokanji pri-tags) in to-add
       for ord from 0
       when nokanji do (setf primary-nokanji t)
       do (collect-dao table :seq seq :text reading-text :ord ord :common common :nokanji nokanji
                       :common-tags pri-tags))
    (values (length to-add) primary-nokanji)))


(defun insert-sense-traits (sense-node tag sense-id seq)
  (do-node-list-ord (ord node (dom:get-elements-by-tag-name sense-node tag))
    (collect-dao 'sense-prop :sense-id sense-id :tag tag :text (node-text node) :ord ord :seq seq)))

(defun insert-senses (node-list seq)
  (do-node-list-ord (ord node node-list)
    (let ((sense-id (id (collect-dao 'sense :seq seq :ord ord))))
      (do-node-list-ord (ord node (dom:get-elements-by-tag-name node "gloss"))
        (collect-dao 'gloss :sense-id sense-id :text (node-text node) :ord ord))
      (loop for tag in '("pos" "misc" "dial" "field"
                         "s_inf" "stagk" "stagr")
           do (insert-sense-traits node tag sense-id seq)))))

(defun sense-exists-p (senses positions glosses)
  (loop
     with glosses-str = (join "; " glosses)
     for sense in senses
     for props = (getf sense :props)
     for gloss = (getf sense :gloss)
     for pos = (cdr (assoc "pos" props :test 'equal))
     for rpos = pos then (or pos rpos)
     thereis (and (equal rpos positions)
                  (equal glosses-str gloss))))

(defun add-new-sense (seq positions glosses)
  ;; Get-senses-raw reads the database, so make earlier pending rows visible.
  (when *dao-batch* (flush-daos))
  (let ((senses (get-senses-raw seq)))
    (when (sense-exists-p senses positions glosses)
      (return-from add-new-sense nil))
    (let* ((last-sense (car (last senses)))
           (ord (1+ (getf last-sense :ord)))
           (last-pos (loop for s in (reverse senses)
                        for props = (getf s :props)
                        for pos = (cdr (assoc "pos" props :test 'equal))
                        thereis pos))
           (sense-id (id (collect-dao 'sense :seq seq :ord ord))))
      (loop for gord from 0
         for gloss in glosses
         do (collect-dao 'gloss :sense-id sense-id :text gloss :ord gord))
      (unless (equal last-pos positions)
        (loop for sord from 0
           for pos in positions
           do (collect-dao 'sense-prop :sense-id sense-id :tag "pos" :text pos :ord sord :seq seq)))
      (values sense-id ord))))

(defun load-entry (content &key if-exists upstream seq conjugate-p)
  ;; These options perform reads or deletes, so make earlier pending rows
  ;; visible before using them.  The ordinary JMdict path needs no flush here.
  (when (or if-exists upstream conjugate-p (stringp seq))
    (flush-daos))
  (let* ((parsed (typecase content
                   (dom:node
                    (unless (typep content 'dom:document)
                      (setf content (rune-dom:create-document content)))
                    (prog1 content
                      (setf content (dom:map-document (cxml:make-string-sink) content))))
                   (t (cxml:parse content (cxml-dom:make-dom-builder)))))
         (seq (cond
                ((stringp seq)
                 ;; if reading exists use its seq, otherwise choose next available seq
                 (let ((word (find-word seq)))
                   (if word
                       (seq (car word))
                       (next-seq))))
                (seq seq)
                (t (let ((entseq-node (dom:item (dom:get-elements-by-tag-name parsed "ent_seq") 0)))
                     (parse-integer (node-text entseq-node)))))))
    (when upstream
      (let ((entry (get-dao 'entry (car upstream))))
        (when (and entry (equal (get-text entry) (cadr upstream)))
          (return-from load-entry))))
    (case if-exists
      (:skip (when (get-dao 'entry seq) (return-from load-entry)))
      (:overwrite (let ((entry (get-dao 'entry seq)))
                    (when entry (delete-dao entry)))))

    (let ((entry (collect-dao 'entry :seq seq :content content :root-p t)))
      (let* ((kanji-nodes (dom:get-elements-by-tag-name parsed "k_ele"))
             (kana-nodes (dom:get-elements-by-tag-name parsed "r_ele"))
             (sense-nodes (dom:get-elements-by-tag-name parsed "sense")))
        (multiple-value-bind (n-kanji primary-nokanji)
            (insert-readings kanji-nodes "keb" 'kanji-text seq "ke_pri")
          (setf (n-kanji entry) n-kanji
                (slot-value entry 'primary-nokanji) primary-nokanji))
        (multiple-value-bind (n-kana primary-nokanji)
            (insert-readings kana-nodes "reb" 'kana-text seq "re_pri")
          (setf (n-kana entry) n-kana
                (slot-value entry 'primary-nokanji) primary-nokanji))
        (insert-senses sense-nodes seq))
      ;; In the immediate path the entry was inserted before its statistics
      ;; were known.  Persist those statistics just as the old UPDATE did.
      (unless *dao-batch*
        (update-dao entry)))
    (when conjugate-p
      (flush-daos)
      (let ((posi (query (:select 'text :distinct :from 'sense-prop :where
                                  (:and
                                   (:= 'seq seq)
                                   (:= 'tag "pos")
                                   (:in 'text (:set *pos-with-conj-rules*))))
                         :column)))
        (when posi
          (conjugate-entry-outer seq :as-posi posi)
          (load-secondary-conjugations :from (list seq)))))
    (maybe-flush-daos)
    seq))

(defun fix-entities (source)
  "replaces entity definitions with abbreviations"
  (let ((entity-hash (cxml::dtd-gentities (cxml::dtd (slot-value source 'cxml::context)))))
    (maphash
     (lambda (name entdef)
       (unless (member name '("lt" "gt" "amp" "apos" "quot") :test 'equal)
         (setf (cxml::entdef-value (cdr entdef)) name)))
     entity-hash)))

(defun load-jmdict (&key (path *jmdict-path*) (load-extras t))
  (init-tables)
  (with-loader-connection
    (with-dao-batch ()
      (klacks:with-open-source (source (cxml:make-source path))
        (klacks:find-element source "JMdict")
        (fix-entities source)
        (loop for cnt from 1 ;; to 1000
           while (klacks:find-element source "entry")
           do (progn
                (let ((content (klacks:serialize-element source (cxml:make-string-sink))))
                  (load-entry content))
                (maybe-flush-daos))
           if (zerop (mod cnt 1000)) do (format t "~a entries loaded~%" cnt)
           finally (flush-daos)
                   (recalc-entry-stats-all)
                   (query "ANALYZE")
                   (format t "~a entries total~%" cnt))))
    (when load-extras (load-extras))))

(defun load-extras ()
  (format t "Loading conjugations...~%")
  (with-loader-connection
    (flush-daos)
    (load-conjugations)
    (format t "Loading secondary conjugations...~%")
    (load-secondary-conjugations))
  (format t "Loading custom data...~%")
  (ichiran/custom:load-custom-data nil t)
  (add-errata)
  (recalc-entry-stats-all)
  (query "ANALYZE"))

(defun drop-extras ()
  (query (:delete-from 'conj-prop))
  (query (:delete-from 'conj-source-reading))
  (query (:delete-from 'conjugation))
  (query (:delete-from 'entry :where (:not 'root-p)))
  )


;;; conjugations generator (warning: terrible code ahead)

(defmacro csv-hash (hash-name (filename &key skip-first ((:errata errata-fn)) relative) loader-opts &rest accessor-opts-list)
  (let ((base-name (string-trim "*" hash-name))
        (forms (list `(defparameter ,hash-name nil)))
        (loader-opts-length (length loader-opts)) ;;([loader-name] row-def row-key value-form)
        loader-name
        (row-count-var (gensym "ROW"))
        )
    (assert (member loader-opts-length '(3 4)))
    (setf loader-name
          (if (= loader-opts-length 4)
              (pop loader-opts)
              (intern (concatenate 'string (symbol-name :load-) base-name))))
    (destructuring-bind (row-def row-key-form value-form) loader-opts
      (push
       `(defun ,loader-name ()
          (setf ,hash-name (make-hash-table :test 'equal))
          (loop :for ,row-def :in (cl-csv:read-csv
                                   ,(if relative
                                      `(asdf:system-relative-pathname ,relative ,filename)
                                      `(merge-pathnames *jmdict-data* ,filename))
                                   :separator #\Tab :skip-first-p ,skip-first)
             :for ,row-count-var :from 0
             :do (setf (gethash ,row-key-form ,hash-name) ,value-form))
          ,(when errata-fn `(funcall ,errata-fn ,hash-name)))
       forms))
    (loop with accessor-name
       for accessor-opts in accessor-opts-list
       for accessor-opts-length = (length accessor-opts) ;; ([accessor-name] val-var val-var-form)
       for param = (gensym "KEY")
       do (assert (member accessor-opts-length '(2 3)))
         (setf accessor-name
               (if (= accessor-opts-length 3)
                   (pop accessor-opts)
                   (intern (concatenate 'string (symbol-name :get-) base-name))))
         (destructuring-bind (val-var val-var-form) accessor-opts
           (push
            `(defun ,accessor-name (,param)
               (unless ,hash-name (,loader-name))
               (let ((,val-var (gethash ,param ,hash-name)))
                 ,val-var-form))
            forms)))
    `(progn ,@(nreverse forms))))

(csv-hash *pos-index* ("kwpos.csv" :skip-first t)
          ((pos-id pos description) pos (cons (parse-integer pos-id) description))
          (val (car val)))

(csv-hash *pos-by-index* ("kwpos.csv" :skip-first t)
          ((pos-id pos description) (parse-integer pos-id) pos)
          (get-pos val val))

(csv-hash *conj-description* ("conj.csv" :skip-first t
                                         :errata 'errata-conj-description-hook)
          ((conj-id description) (parse-integer conj-id) description)
          (val val))

(defstruct (conjugation-rule
             (:conc-name cr-)
             (:constructor make-conjugation-rule (pos conj neg fml onum stem okuri euphr euphk)))
  pos conj neg fml onum stem okuri euphr euphk)


(csv-hash *conj-rules* ("conjo.csv" :skip-first t
                                    :errata 'errata-conj-rules-hook)
          ((pos-id conj-id neg fml onum stem okuri euphr euphk pos2)
           (parse-integer pos-id)
           (let ((pos (parse-integer pos-id)))
             (cons (make-conjugation-rule pos
                                          (parse-integer conj-id)
                                          (case (char neg 0) (#\t t) (#\f nil))
                                          (case (char fml 0) (#\t t) (#\f nil))
                                          (parse-integer onum)
                                          (parse-integer stem)
                                          okuri euphr euphk)
                   (gethash pos *conj-rules* nil))))
          (val (reverse val)))


(defun construct-conjugation (word rule)
  (let* ((iskana (test-word (subseq word (max 0 (- (length word) 2))) :kana))
         (euphr (cr-euphr rule))
         (euphk (cr-euphk rule))
         (stem (+ (cr-stem rule)
                  (if (or (and iskana (> (length euphr) 0))
                          (and (not iskana) (> (length euphk) 0)))
                      1 0))))
    (concatenate 'string (subseq word 0 (- (length word) stem))
                 (if iskana euphr euphk)
                 (cr-okuri rule))))

(defun conjugate-word (word pos)
  (let* ((pos-id (get-pos-index pos))
         (rules (get-conj-rules pos-id)))
    (loop for rule in rules
         collect (cons rule (construct-conjugation word rule)))))


(defparameter *do-not-conjugate* '("n" "vs" "adj-na"))

(defparameter *do-not-conjugate-seq* '(2765070 2835284))

(defparameter *pos-with-conj-rules*
 '("adj-i" "adj-ix" "cop-da" "v1" "v1-s" "v5aru"
   "v5b" "v5g" "v5k" "v5k-s" "v5m" "v5n" "v5r" "v5r-i" "v5s"
   "v5t" "v5u" "v5u-s" "vk" "vs-s" "vs-i"))

(defparameter *secondary-conjugation-types-from* `(5 6 7 8 ,+conj-causative-su+))

(defparameter *secondary-conjugation-types* '(2 3 4 9 10 11 12 13))

(defun conjugate-entry-inner (seq &key conj-types as-posi)
  (let* ((indexed-source-p (and *conjugation-context*
                                (ensure-context-source *conjugation-context* seq)))
         (posi (or as-posi
                   (if indexed-source-p
                       (context-posi *conjugation-context* seq)
                       (query (:select 'text :distinct :from 'sense-prop
                                       :where (:and (:= 'tag "pos") (:= 'seq seq))) :column))))
         ;; This query used to be repeated for every part of speech.
         (readings (if indexed-source-p
                       (context-entry-readings *conjugation-context* seq :conjugate-only t)
                       (query (:union (:select 'text 'ord 1 :from 'kanji-text
                                               :where (:and (:= 'seq seq) 'conjugate-p))
                                      (:select 'text 'ord 0 :from 'kana-text
                                               :where (:and (:= 'seq seq) 'conjugate-p))))))
         (conj-matrix (make-hash-table :test 'equal))) ;; (cons pos-id conj-id) -> 2x2 array
    (loop for pos in posi
       for pos-id = (get-pos-index pos)
       for rules = (get-conj-rules pos-id)
       if (and rules (not (member pos *do-not-conjugate* :test 'equal)))
         do (loop for (reading ord kanji-flag) in readings
                  do (loop for rule in rules
                           for conj-id = (cr-conj rule)
                        when (or (not conj-types)
                                 (member conj-id conj-types))
                        do (let ((key (list pos-id conj-id))
                                 (conj-text (construct-conjugation reading rule)))
                             (unless (gethash key conj-matrix)
                               (setf (gethash key conj-matrix)
                                     (make-array '(2 2) :initial-element nil)))
                             (push (list conj-text kanji-flag reading ord (cr-onum rule))
                                   (aref (gethash key conj-matrix)
                                      (if (cr-neg rule) 1 0)
                                      (if (cr-fml rule) 1 0))))))
       finally (return conj-matrix))))

(defparameter *conjugation-batch-size* 50)

(defun load-conjugation-source-context (context source-seqs)
  "Load the source readings and parts of speech for one bounded batch."
  (dolist (seq source-seqs)
    (setf (gethash seq (cc-source-seqs context)) t))
  (loop for (seq text) in
       (query (:select 'seq 'text :from 'sense-prop
                       :where (:and (:= 'tag "pos")
                                    (:in 'seq (:set source-seqs)))))
     do (push text (gethash seq (cc-pos-by-seq context))))
  (loop for (seq text ord conjugate-p) in
       (query (:select 'seq 'text 'ord 'conjugate-p :from 'kanji-text
                       :where (:in 'seq (:set source-seqs))))
     do (context-add-reading context seq text ord t conjugate-p t))
  (loop for (seq text ord conjugate-p) in
       (query (:select 'seq 'text 'ord 'conjugate-p :from 'kana-text
                       :where (:in 'seq (:set source-seqs))))
     do (context-add-reading context seq text ord nil conjugate-p t)))

(defun load-conjugation-candidate-context (context prepared source-seqs from-seqs)
  "Prefetch all rows that the prepared matrices can possibly inspect."
  (let ((kanji-texts (make-hash-table :test 'equal))
        (kana-texts (make-hash-table :test 'equal))
        (candidate-seqs (make-hash-table :test 'eql)))
    (dolist (item prepared)
      (destructuring-bind (seq* seq via conj-types as-posi matrix original-readings) item
        (declare (ignore seq* seq via conj-types as-posi original-readings))
        (loop for cell being the hash-values of matrix
           do (loop for i below 4
                 for readings = (row-major-aref cell i)
                 do (loop for (text kanji-flag) in readings
                       do (setf (gethash text (if (= kanji-flag 1) kanji-texts kana-texts)) t))))))
    ;; Source rows are already in CONTEXT.  Excluding their sequences avoids
    ;; counting the same row twice when it is also a candidate for another form.
    (dolist (spec (list (cons t kanji-texts) (cons nil kana-texts)))
      (let ((texts (loop for text being the hash-keys of (cdr spec) collect text)))
        (when texts
          (if (car spec)
              (loop for (seq text ord conjugate-p) in
                   (query (:select 'seq 'text 'ord 'conjugate-p :from 'kanji-text
                                   :where (:and (:in 'text (:set texts))
                                                (:not (:in 'seq (:set source-seqs))))))
                    do (setf (gethash seq candidate-seqs) t)
                       (context-add-reading context seq text ord t conjugate-p nil))
              (loop for (seq text ord conjugate-p) in
                   (query (:select 'seq 'text 'ord 'conjugate-p :from 'kana-text
                                   :where (:and (:in 'text (:set texts))
                                                (:not (:in 'seq (:set source-seqs))))))
                    do (setf (gethash seq candidate-seqs) t)
                       (context-add-reading context seq text ord nil conjugate-p nil))))))
    ;; A kana-only candidate must be rejected if it has any kanji reading,
    ;; even when that reading's text was not in the generated kanji set.
    (when (plusp (hash-table-count candidate-seqs))
      (let ((seqs (loop for seq being the hash-keys of candidate-seqs collect seq)))
        (loop for (seq) in
             (query (:select 'seq :distinct :from 'kanji-text
                             :where (:in 'seq (:set seqs))))
          do (setf (gethash seq (cc-kanji-seqs context)) t)))))
  (let (conj-ids)
    (loop for (id seq from-value via) in
         (query (:select 'id 'seq (:raw "\"from\"") 'via :from 'conjugation
                         :where (:in (:raw "\"from\"") (:set from-seqs))))
          do (push id conj-ids)
             (context-add-conjugation-record context id seq from-value via))
    (when conj-ids
      (loop for (conj-id conj-type pos neg fml) in
           (query (:select 'conj-id 'conj-type 'pos 'neg 'fml :from 'conj-prop
                           :where (:in 'conj-id (:set conj-ids))))
            do (context-add-prop context conj-id conj-type pos neg fml))
      (loop for (conj-id text source-text) in
           (query (:select 'conj-id 'text 'source-text :from 'conj-source-reading
                           :where (:in 'conj-id (:set conj-ids))))
            do (context-add-source context conj-id text source-text)))))

(defun conjugate-entry-outer-loop (seq* seq via conj-types conj-matrix original-readings)
  (declare (ignore seq conj-types))
  (let ((next-seq (next-seq)))
    (loop for (pos-id conj-id) being the hash-key of conj-matrix using (hash-value matrix)
       for ignore-neg = (not (or (aref matrix 1 0) (aref matrix 1 1)))
       for ignore-fml = (not (or (aref matrix 0 1) (aref matrix 1 1)))
       for pos = (get-pos pos-id)
         do (loop for ii from 0 below 4
               for neg = (>= ii 2)
               for fml = (oddp ii)
               for readings = (remove-if (lambda (item)
                                           (member (car item) original-readings :test 'equal))
                                         (row-major-aref matrix ii))
               when readings
               do (when (insert-conjugation readings :seq next-seq :via via
                                            :from seq* :pos pos
                                            :conj-type conj-id
                                            :neg (if ignore-neg :null neg)
                                            :fml (if ignore-fml :null fml))
                    (incf next-seq))
                  (maybe-flush-daos)))))

(defun conjugate-entries-batch (specs)
  "Run SPECS with a fresh, bounded conjugation index.
Each spec is (SEQ* VIA CONJ-TYPES AS-POSI)."
  ;; Make rows from earlier batches visible to the prefetch queries.
  (flush-daos)
  (let* ((*conjugation-context* (make-conjugation-context))
         (source-seqs (loop for (seq* via) in specs collect (or via seq*)))
         (from-seqs (loop for (seq* via) in specs collect seq*)))
    (load-conjugation-source-context *conjugation-context* source-seqs)
    (let ((prepared
            (loop for (seq* via conj-types as-posi) in specs
                  for seq = (or via seq*)
                  for matrix = (conjugate-entry-inner seq :conj-types conj-types :as-posi as-posi)
                  for original-readings = (context-original-readings *conjugation-context* seq)
                  collect (list seq* seq via conj-types as-posi matrix original-readings))))
      (load-conjugation-candidate-context *conjugation-context* prepared source-seqs from-seqs)
      (dolist (item prepared)
        (destructuring-bind (seq* seq via conj-types as-posi matrix original-readings) item
          (declare (ignore seq conj-types as-posi))
          (conjugate-entry-outer-loop seq* seq via conj-types matrix original-readings))))))

(defun conjugate-entries-bulk (specs &key (progress-every 0))
  (let ((count 0))
    (loop while specs
       do (let (chunk)
            (dotimes (i *conjugation-batch-size*)
              (declare (ignore i))
              (when specs (push (pop specs) chunk)))
            (setf chunk (nreverse chunk))
            (conjugate-entries-batch chunk)
            (incf count (length chunk))
            (when (and (plusp progress-every) (zerop (mod count progress-every)))
              (format t "~a entries processed~%" count))))))

(defun conjugate-entry-outer (seq* &key via conj-types as-posi)
  (if *dao-batch*
      (conjugate-entries-bulk (list (list seq* via conj-types as-posi)))
      (let* ((seq (or via seq*))
             (conj-matrix (conjugate-entry-inner seq :conj-types conj-types :as-posi as-posi))
             (original-readings (get-all-readings seq)))
        (conjugate-entry-outer-loop seq* seq via conj-types conj-matrix original-readings))))

(defun lex-compare (predicate)
  "Only can sort sequences of equal length"
  (lambda (seq1 seq2)
    (block nil
      (map nil
           (lambda (e1 e2)
             (cond ((funcall predicate e1 e2) (return t))
                   ((funcall predicate e2 e1) (return nil))))
           seq1 seq2))))

(defun insert-conjugation (readings &key seq from pos conj-type neg fml via)
  "Returns true if a new entry is created, nil otherwise."
  (let (source-readings kanji-readings kana-readings)
    (dolist (item (sort readings (lex-compare #'<) :key #'cdddr))
      (destructuring-bind (reading kanji-flag orig-reading &rest ignore) item
        (declare (ignore ignore))
        (push (list reading orig-reading) source-readings)
        (if (= kanji-flag 1)
            (push reading kanji-readings)
            (push reading kana-readings))))
    (setf source-readings (nreverse source-readings)
          kanji-readings (nreverse kanji-readings)
          kana-readings (nreverse kana-readings))
    (unless kana-readings
      (return-from insert-conjugation nil))
    (let* ((kanji-readings (remove-duplicates kanji-readings :test 'equal))
           (kana-readings (remove-duplicates kana-readings :test 'equal))
           (seq-candidates (conjugation-seq-candidates kanji-readings kana-readings)))
      (when (or (member from seq-candidates) (member via seq-candidates))
        (return-from insert-conjugation nil))
      (let ((new-entry-p (not seq-candidates)))
        (if seq-candidates
            (setf seq (car seq-candidates))
            (progn
              (collect-dao 'entry :seq seq :content "")
              (let ((conjugate-p (when (member conj-type *secondary-conjugation-types-from*) t)))
                (loop for kr in kanji-readings
                   for ord from 0
                   do (collect-dao 'kanji-text :seq seq :text kr :ord ord :common :null :conjugate-p conjugate-p))
                (loop for kr in kana-readings
                   for ord from 0
                   do (collect-dao 'kana-text :seq seq :text kr :ord ord :common :null :conjugate-p conjugate-p)))))

        (let* ((old-conj (existing-conjugation from seq via new-entry-p))
               (conj (or (car old-conj)
                         (collect-dao 'conjugation :seq seq :from from :via (or via :null))))
               (conj-id (if (typep conj 'conjugation) (id conj) (crec-id conj))))
          ;; A newly created conjugation cannot already have properties or
          ;; source readings.  For an existing one, include pending rows too.
          (unless (and (or old-conj (not *dao-batch*))
                       (conjugation-prop-exists-p conj-id conj-type pos neg fml))
            (collect-dao 'conj-prop :conj-id conj-id :conj-type conj-type :pos pos :neg neg :fml fml))

          (let* ((old-csr (conjugation-old-source-readings conj-id old-conj))
                 (source-readings
                   (remove-duplicates (set-difference source-readings old-csr :test 'equal)
                                      :test 'equal)))
            ;; OLD-CSR contains both database and pending rows, and
            ;; SOURCE-READINGS is deduplicated, so no per-row EXISTS query is
            ;; needed here.
            (dolist (pair source-readings)
              (destructuring-bind (text source-text) pair
                (collect-dao 'conj-source-reading :conj-id conj-id :text text :source-text source-text)))))
          (return-from insert-conjugation new-entry-p)))))

(defun load-conjugations ()
  (with-loader-connection
    (with-dao-batch ()
      (flush-daos)
      (let ((seqs (query (:select 'seq :distinct :from 'sense-prop
                                  :where (:and (:not (:in 'seq (:set *do-not-conjugate-seq*)))
                                               (:= 'tag "pos")
                                               (:in 'text (:set *pos-with-conj-rules*))))
                         :column)))
        (conjugate-entries-bulk
         (loop for seq in seqs collect (list seq nil nil nil))
         :progress-every 500)))))


(defun load-secondary-conjugations (&key from)
  (with-loader-connection
    (with-dao-batch ()
      (flush-daos)
      (let ((to-conj (query
                      (sql-compile
                       `(:select conj.from conj.seq conj-prop.conj-type
                         :distinct-on conj.from conj.seq
                         :from (:as conjugation conj)
                         :left-join conj-prop :on (:= conj.id conj-prop.conj-id)
                         :where (:and
                                 ,@(when from `((:in conj.from (:set ,@from))))
                                 (:in conj-prop.conj-type (:set ,@*secondary-conjugation-types-from*))
                                 (:not (:in conj-prop.pos (:set "vs-i" "vs-s")))
                                 (:is-null conj.via)
                                 (:or (:not neg) (:is-null neg))
                                 (:or (:not fml) (:is-null fml))))))
                     ))
        (conjugate-entries-bulk
         (loop for (seq-from seq conj-type) in to-conj
               collect (list seq-from seq *secondary-conjugation-types*
                             (list (if (= conj-type +conj-causative-su+) "v5s" "v1"))))
         :progress-every 1000)))))

;;; end conjugations


;;; precalculating kanji/kana links

(defgeneric set-reading (obj)
  (:documentation "find and set best associated reading (kana/kanji) for this object"))

(defmethod set-reading ((obj kanji-text))
  (let* ((seq (seq obj))
         (cur-best (best-kana obj))
         (restricted (query (:select 'reading 'text :from 'restricted-readings :where (:= 'seq seq)))))
    (loop for reading in (select-dao 'kana-text (:= 'seq seq) 'ord)
         for rtext = (text reading)
         for restr = (loop for (rt kt) in restricted when (equal rtext rt) collect kt)
         when (and (not (nokanji reading))
                   (or (not restr)
                       (member (text obj) restr :test 'equal)))
         do (unless (equal cur-best (text reading))
              (setf (best-kana obj) (text reading)) (update-dao obj))
            (return-from set-reading))
    (unless (equal cur-best :null)
      (setf (best-kana obj) :null) (update-dao obj))
    ))

(defmethod set-reading ((obj kana-text))
  (when (nokanji obj)
    (return-from set-reading))
  (let* ((seq (seq obj))
         (cur-best (best-kanji obj))
         (rtext (text obj))
         (restricted (query (:select 'text :from 'restricted-readings
                                     :where (:and (:= 'seq seq)
                                                  (:= 'reading rtext)))
                            :column))
         (kanji-list (if restricted
                         (select-dao 'kanji-text (:and (:= 'seq seq)
                                                       (:in 'text (:set restricted)))
                                     'ord)
                         (select-dao 'kanji-text (:= 'seq seq) 'ord))))
    (cond (kanji-list
           (let ((ktext (text (car kanji-list))))
             (unless (equal cur-best ktext)
               (setf (best-kanji obj) ktext)
               (update-dao obj))))
          (t
           (unless (equal cur-best :null)
             (setf (best-kanji obj) :null)
             (update-dao obj))))))

(defun load-best-readings (&key reset)
  (with-loader-connection
    ;; The queries below must see rows collected by an active batch.
    (flush-daos)
    (when reset
      (query (:update 'kanji-text :set 'best-kana :null))
      (query (:update 'kana-text :set 'best-kanji :null)))
    (loop for kanji in (query-dao 'kanji-text
                                  (:select 'kt.* :from (:as 'kanji-text 'kt) 'entry
                                           :where (:and (:= 'kt.seq 'entry.seq)
                                                        (:is-null 'kt.best-kana)
                                                        'root-p)))
       do (set-reading kanji))
    (loop for kana in (query-dao 'kana-text
                                 (:select 'kt.* :from (:as 'kana-text 'kt) 'entry
                                          :where (:and (:= 'kt.seq 'entry.seq)
                                                       (:is-null 'kt.best-kanji)
                                                       'root-p)))
       do (set-reading kana))))
