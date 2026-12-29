CLASS zcl_abapgit_gui_page_diff DEFINITION
  PUBLIC
  INHERITING FROM zcl_abapgit_gui_page_diff_base
  CREATE PRIVATE.

  PUBLIC SECTION.

    CLASS-METHODS create
      IMPORTING
        !iv_key        TYPE zif_abapgit_persistence=>ty_repo-key
        !is_file       TYPE zif_abapgit_git_definitions=>ty_file OPTIONAL
        !is_object     TYPE zif_abapgit_definitions=>ty_item OPTIONAL
        !it_files      TYPE zif_abapgit_definitions=>ty_stage_tt OPTIONAL
        !iv_changed_by TYPE syuname OPTIONAL
      RETURNING
        VALUE(ri_page) TYPE REF TO zif_abapgit_gui_renderable
      RAISING
        zcx_abapgit_exception.

  PROTECTED SECTION.
  PRIVATE SECTION.

    CLASS-METHODS is_commit_possible
      IMPORTING
        !iv_key       TYPE zif_abapgit_persistence=>ty_repo-key
      RETURNING
        VALUE(rv_yes) TYPE abap_bool
      RAISING
        zcx_abapgit_exception.

ENDCLASS.



CLASS zcl_abapgit_gui_page_diff IMPLEMENTATION.


  METHOD create.

    DATA lo_component TYPE REF TO zcl_abapgit_gui_page_diff.

    IF is_commit_possible( iv_key ) = abap_true.
      ri_page = zcl_abapgit_gui_page_patch=>create(
        iv_key        = iv_key
        is_file       = is_file
        is_object     = is_object
        it_files      = it_files
        iv_changed_by = iv_changed_by ).
      RETURN.
    ENDIF.

    CREATE OBJECT lo_component
      EXPORTING
        iv_key        = iv_key
        is_file       = is_file
        is_object     = is_object
        it_files      = it_files
        iv_changed_by = iv_changed_by.

    ri_page = zcl_abapgit_gui_page_hoc=>create(
      iv_page_title         = 'Diff'
      iv_page_layout        = get_page_layout( )
      ii_page_menu_provider = lo_component
      ii_child_component    = lo_component ).

  ENDMETHOD.


  METHOD is_commit_possible.

    DATA li_repo TYPE REF TO zif_abapgit_repo.
    DATA li_repo_online TYPE REF TO zif_abapgit_repo_online.

    li_repo = zcl_abapgit_repo_srv=>get_instance( )->get( iv_key ).
    IF li_repo->is_offline( ) = abap_true.
      RETURN.
    ENDIF.

    " A tag or a single commit has no branch to push to
    li_repo_online ?= li_repo.
    rv_yes = boolc( li_repo_online->get_selected_branch( ) CP zif_abapgit_git_definitions=>c_git_branch-heads
      AND li_repo_online->get_selected_commit( ) IS INITIAL ).

  ENDMETHOD.
ENDCLASS.
