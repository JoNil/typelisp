(module family_root.child_extern)

(import family_root)

(defstruct ChildHandle
  (:cleanup close-child)
  (fd i64 (:cleanup family_root/c-close)))