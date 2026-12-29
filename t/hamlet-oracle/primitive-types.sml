(* Elaborated before the Basis Library's sources (src/basis/) when HaMLet
 * checks them: the types that cl-sml's own type checker starts with and
 * HaMLet's does not.  An array type has to admit equality whatever its
 * elements do, which in HaMLet only `ref' does. *)
type 'a array = 'a ref vector ref;
