INTERFACE zif_abapgit_git_transport
  PUBLIC .
  "! Lists remote references. With Git protocol v2, iv_prefix and it_prefixes narrow ls-refs
  "! (defaulting to HEAD, refs/heads/ and refs/tags/ when both are initial). With v1 fallback,
  "! prefixes are ignored and all advertised references are returned.
  METHODS branches
    IMPORTING
      iv_url                TYPE string
      iv_prefix             TYPE string OPTIONAL
      it_prefixes           TYPE string_table OPTIONAL
    RETURNING
      VALUE(ri_branch_list) TYPE REF TO zif_abapgit_git_branch_list
    RAISING
      zcx_abapgit_exception .

ENDINTERFACE.
