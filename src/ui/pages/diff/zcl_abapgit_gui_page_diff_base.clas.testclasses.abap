CLASS ltcl_filter_changed_by DEFINITION DEFERRED.
CLASS ltcl_unified DEFINITION DEFERRED.
CLASS zcl_abapgit_gui_page_diff_base DEFINITION LOCAL FRIENDS ltcl_filter_changed_by ltcl_unified.

CLASS ltcl_filter_changed_by DEFINITION FOR TESTING RISK LEVEL HARMLESS
  DURATION SHORT FINAL.

  PRIVATE SECTION.
    CONSTANTS c_me TYPE syuname VALUE 'ME'.
    CONSTANTS c_other TYPE syuname VALUE 'OTHER'.

    DATA mt_diff_files TYPE zif_abapgit_gui_diff=>ty_file_diffs.

    METHODS add_diff
      IMPORTING
        iv_filename   TYPE string
        iv_lstate     TYPE zif_abapgit_git_definitions=>ty_item_state
        iv_rstate     TYPE zif_abapgit_git_definitions=>ty_item_state
        iv_changed_by TYPE syuname.
    METHODS filter
      RETURNING
        VALUE(rt_filenames) TYPE string_table.

    METHODS keeps_own_local_changes FOR TESTING.
    METHODS drops_changes_of_others FOR TESTING.
    METHODS drops_remote_only_changes FOR TESTING.

ENDCLASS.

CLASS ltcl_filter_changed_by IMPLEMENTATION.

  METHOD add_diff.

    DATA ls_diff LIKE LINE OF mt_diff_files.

    ls_diff-path       = '/src/'.
    ls_diff-filename   = iv_filename.
    ls_diff-lstate     = iv_lstate.
    ls_diff-rstate     = iv_rstate.
    ls_diff-changed_by = iv_changed_by.
    APPEND ls_diff TO mt_diff_files.

  ENDMETHOD.

  METHOD filter.

    FIELD-SYMBOLS <ls_diff> LIKE LINE OF mt_diff_files.

    zcl_abapgit_gui_page_diff_base=>filter_changed_by(
      EXPORTING
        iv_changed_by = c_me
      CHANGING
        ct_diff_files = mt_diff_files ).

    LOOP AT mt_diff_files ASSIGNING <ls_diff>.
      APPEND <ls_diff>-filename TO rt_filenames.
    ENDLOOP.

  ENDMETHOD.

  METHOD keeps_own_local_changes.

    DATA lt_filenames TYPE string_table.
    DATA lt_expected TYPE string_table.

    add_diff( iv_filename   = 'zcl_modified.clas.abap'
              iv_lstate     = zif_abapgit_definitions=>c_state-modified
              iv_rstate     = zif_abapgit_definitions=>c_state-unchanged
              iv_changed_by = c_me ).
    add_diff( iv_filename   = 'zcl_both.clas.abap'
              iv_lstate     = zif_abapgit_definitions=>c_state-modified
              iv_rstate     = zif_abapgit_definitions=>c_state-modified
              iv_changed_by = c_me ).
    add_diff( iv_filename   = 'zcl_deleted.clas.abap'
              iv_lstate     = zif_abapgit_definitions=>c_state-deleted
              iv_rstate     = zif_abapgit_definitions=>c_state-unchanged
              iv_changed_by = c_me ).

    lt_filenames = filter( ).

    APPEND 'zcl_modified.clas.abap' TO lt_expected.
    APPEND 'zcl_both.clas.abap' TO lt_expected.
    APPEND 'zcl_deleted.clas.abap' TO lt_expected.
    cl_abap_unit_assert=>assert_equals(
      exp = lt_expected
      act = lt_filenames ).

  ENDMETHOD.

  METHOD drops_changes_of_others.

    DATA lt_filenames TYPE string_table.

    add_diff( iv_filename   = 'zcl_theirs.clas.abap'
              iv_lstate     = zif_abapgit_definitions=>c_state-modified
              iv_rstate     = zif_abapgit_definitions=>c_state-unchanged
              iv_changed_by = c_other ).
    add_diff( iv_filename   = 'zcl_unknown.clas.abap'
              iv_lstate     = zif_abapgit_definitions=>c_state-deleted
              iv_rstate     = zif_abapgit_definitions=>c_state-unchanged
              iv_changed_by = zcl_abapgit_objects_super=>c_user_unknown ).

    lt_filenames = filter( ).

    cl_abap_unit_assert=>assert_initial( lt_filenames ).

  ENDMETHOD.

  METHOD drops_remote_only_changes.

    DATA lt_filenames TYPE string_table.

    " Last changed by me (e.g. by my pull), but the change is someone else's push
    add_diff( iv_filename   = 'zcl_pushed_by_other.clas.abap'
              iv_lstate     = zif_abapgit_definitions=>c_state-unchanged
              iv_rstate     = zif_abapgit_definitions=>c_state-modified
              iv_changed_by = c_me ).
    add_diff( iv_filename   = 'zcl_added_remotely.clas.abap'
              iv_lstate     = zif_abapgit_definitions=>c_state-unchanged
              iv_rstate     = zif_abapgit_definitions=>c_state-added
              iv_changed_by = c_me ).

    lt_filenames = filter( ).

    cl_abap_unit_assert=>assert_initial( lt_filenames ).

  ENDMETHOD.

ENDCLASS.

CLASS lcl_extra DEFINITION FINAL.
  PUBLIC SECTION.
    INTERFACES zif_abapgit_gui_diff_extra.
    DATA mt_rows TYPE string_table.
ENDCLASS.

CLASS lcl_extra IMPLEMENTATION.
  METHOD zif_abapgit_gui_diff_extra~insert_nav.
  ENDMETHOD.
  METHOD zif_abapgit_gui_diff_extra~render_beacon_begin_of_row.
  ENDMETHOD.
  METHOD zif_abapgit_gui_diff_extra~render_binary.
  ENDMETHOD.
  METHOD zif_abapgit_gui_diff_extra~render_diff_head_after_state.
  ENDMETHOD.
  METHOD zif_abapgit_gui_diff_extra~render_line_begin_of_row.
    DATA lv_row TYPE string.
    lv_row = |{ iv_file_id }/{ iv_index }{ is_diff_line-result }{ is_diff_line-new }|.
    APPEND lv_row TO mt_rows.
  ENDMETHOD.
  METHOD zif_abapgit_gui_diff_extra~render_table_head_begin_of_row.
  ENDMETHOD.
ENDCLASS.

CLASS ltcl_unified DEFINITION FOR TESTING RISK LEVEL HARMLESS
  DURATION SHORT FINAL.
  PRIVATE SECTION.
    METHODS one_checkbox_per_update FOR TESTING RAISING cx_static_check.
ENDCLASS.

CLASS ltcl_unified IMPLEMENTATION.

  METHOD one_checkbox_per_update.

    " An update is shown as an old and a new line, but it is one change
    DATA lo_diff TYPE REF TO zcl_abapgit_gui_page_diff_base.
    DATA lo_extra TYPE REF TO lcl_extra.
    DATA ls_file TYPE zif_abapgit_gui_diff=>ty_file_diff.
    DATA ls_line TYPE zif_abapgit_definitions=>ty_diff.
    DATA lt_expected TYPE string_table.

    CREATE OBJECT lo_diff.
    CREATE OBJECT lo_extra.
    lo_diff->mi_extra = lo_extra.
    ls_file-id = '7'.

    ls_line-result = zif_abapgit_definitions=>c_diff-update.
    ls_line-new = 'first'.
    lo_diff->render_line_unified( is_diff      = ls_file
                                  is_diff_line = ls_line
                                  iv_index     = 1 ).
    ls_line-new = 'second'.
    lo_diff->render_line_unified( is_diff      = ls_file
                                  is_diff_line = ls_line
                                  iv_index     = 2 ).
    cl_abap_unit_assert=>assert_initial( lo_extra->mt_rows ).

    ls_line-result = zif_abapgit_definitions=>c_diff-insert.
    ls_line-new = 'third'.
    lo_diff->render_line_unified( is_diff      = ls_file
                                  is_diff_line = ls_line
                                  iv_index     = 3 ).

    APPEND '7/0' TO lt_expected.
    APPEND '7/0' TO lt_expected.
    APPEND '7/1Ufirst' TO lt_expected.
    APPEND '7/2Usecond' TO lt_expected.
    APPEND '7/3Ithird' TO lt_expected.
    cl_abap_unit_assert=>assert_equals(
      act = lo_extra->mt_rows
      exp = lt_expected ).

  ENDMETHOD.

ENDCLASS.
