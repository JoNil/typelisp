(module family_root.child_enum_extern)

(import family_root)

(defenum ChildRes
  (:cleanup close-child-res)
  (Open i64 (:cleanup family_root/c-close))
  (Closed))