(in-package #:colony.prefab)

(defun make-actors (context prefab)
  (let ((actors (u:dict #'equalp))
        root)
    (u:do-hash (path node (parse-tree prefab))
      (with-slots (%name %id %display-id) node
        (let ((actor (c:make-actor context
                                   :prefab-node node
                                   :id %id
                                   :display-id (or %display-id %name))))
          (setf (u:href actors path) actor)
          (unless (parent node)
            (setf root actor)))))
    (values actors
            root)))

(defun make-actor-components (context actors)
  (let ((components (u:dict #'eq)))
    (u:do-hash-values (actor actors)
      (u:do-hash (type table (components-table (c::prefab-node actor)))
        (unless (u:href components actor)
          (setf (u:href components actor) (u:dict #'eq)))
        (u:do-hash (id data table)
          (unless (u:href components actor type)
            (setf (u:href components actor type) (u:dict #'equalp)))
          (let ((component (c:make-component context type)))
            (unless (u:href components actor type id)
              (setf (u:href components actor type id) (u:dict #'eq)))
            (setf (u:href components actor type id component) data)
            (c:attach-component actor component)))))
    (u:do-hash (actor actor-table components)
      (u:do-hash-values (id-table actor-table)
        (u:do-hash-values (component-table id-table)
          (u:do-hash (component data component-table)
            ;; Now, for each argument value itself, we adjust the exact lexical
            ;; scope it closed over with enough stuff for REF to work.
            (flet ((%init-injected-ref-environment (v)
                     (funcall (env-injection-control-func v)
                              :actors actors)
                     (funcall (env-injection-control-func v)
                              :components components)
                     (funcall (env-injection-control-func v)
                              :current-actor actor)
                     (funcall (env-injection-control-func v)
                              :current-component component)))
              (let ((args (loop :for (k v) :on (getf data :args) :by #'cddr
                                :append
                                (list k (progn
                                          ;; Set up the injected REF environment
                                          ;; specific to >THIS< argument value
                                          ;; which may have been replaced per
                                          ;; policy rules, etc, etc, etc
                                          (%init-injected-ref-environment v)
                                          (funcall (thunk v) context))))))
                (apply #'reinitialize-instance
                       component :actor actor args)))))))
    components))

;; TODO: This package is using the #:colony package in a bad
;; way--because the colony package is poorly organized and is being used
;; by both the engine and the appdev.
(defun invoke-component-resource-initialization (context components)
  (let* ((core (c::core context))
         (component-by-type (u:dict #'equal)))
    ;; First, collect the components by their type, ensuring that types
    ;; which are not in the dependency type graph are marked as the
    ;; unknown type.
    (u:do-hash-values (actor-table components)
      (u:do-hash-values (id-table actor-table)
        (u:do-hash-values (component-table id-table)
          (u:do-hash-keys (component component-table)
            (let* ((type
                     ;; First figure out the real type.
                     (c::qualify-component core (c::component-type component)))
                   (type
                     ;; Then, determine if it is in the type graph or should be
                     ;; considered the unknown type (wrt the type graph).
                     (c::canonicalize-component-type type core)))
              (push component (u:href component-by-type type)))))))

    ;; NOTE: This next form has been bastardized from Step 4,
    ;; :type-policy handling in the function EXECUTE-FLOW. TODO: This
    ;; operation should be abstracted better between the two places, but
    ;; the component-flow code and algorithm is temporary and will be
    ;; replaced fully at some future time.
    (let* ((component-dependency-graph
             (u:href (c::analyzed-graphs core) 'c::component-dependency))
           (annotation (c::annotation component-dependency-graph))
           (dependency-type-order
             (c::toposort component-dependency-graph)))

      ;; Next, invoke the USER protocol in a type ordered manner! This
      ;; allows the user to immediately perform initialization actions
      ;; (like loading resources and injecting them into the resource
      ;; cache) at MAKE-PREFAB-INSTANCE time--instead of the much later
      ;; C:ON-COMPONENT-INITIALIZE time when it is too late wrt the code
      ;; which called MAKE-PREFAB-INSTANCE.

      (dolist (dependency-type dependency-type-order)
        (cond
          ;; If it is a regular type, then act on all available
          ;; components for that type.
          ((c::is-syntax-form-p '(c::component-type) dependency-type)
           (dolist (component (u:href component-by-type
                                      (second dependency-type)))
             (c:on-component-resource-initialize component)))

          ;; If it is the unknown type, then run all components in
          ;; the unknown type set.
          ((c::is-syntax-form-p '(c::unknown-types) dependency-type)
           (dolist (component (u:href component-by-type
                                      (c::unknown-type-id annotation)))
             (c:on-component-resource-initialize component)))
          (t
           (error (u:cat "INVOKE-COMPONENT-RESOURCE-INITIALIZATION "
                         ":type-policy is broken."))))))))

(defun make-actor-relationships (context prefab actors parent)
  (let ((parent (or parent (c::scene-tree (c::core context))))
        (root (u:href actors (path (root prefab)))))
    (u:do-hash-values (actor actors)
      (let ((node (c::prefab-node actor)))
        (u:do-hash-values (child (children node))
          (comp:add-child
           (c:component-by-type actor 'comp:transform)
           (c:component-by-type (u:href actors (path child))
                                'comp:transform)))))
    (comp:add-child
     (c:component-by-type parent 'comp:transform)
     (c:component-by-type root 'comp:transform))))

(defun make-factory (prefab)
  (lambda (core &key parent)
    (u:mvlet* ((context (c:context core))
               (actors root (make-actors context prefab))
               (spec (list (name prefab) (library prefab))))
      (let ((components (make-actor-components context actors)))
        (make-actor-relationships context prefab actors parent)
        (u:do-hash-values (actor actors)
          (c:spawn-actor actor))
        (invoke-component-resource-initialization context components)
        (push root (u:href (c::prefab-entities core) spec))
        root))))

(defun load-prefab (core spec parent)
  (destructuring-bind (name library &key ttl) spec
    (let* ((prefab (find-prefab name library))
           (actor (funcall (func prefab) core :parent parent)))
      (c:destroy actor :ttl ttl)
      actor)))

(defun make-prefab-instance (core prefab-spec &key parent)
  (let (roots)
    (dolist (spec prefab-spec)
      (push (load-prefab core spec parent) roots))
    (nreverse roots)))
