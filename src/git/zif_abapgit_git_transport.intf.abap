INTERFACE zif_abapgit_git_transport
  PUBLIC .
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
