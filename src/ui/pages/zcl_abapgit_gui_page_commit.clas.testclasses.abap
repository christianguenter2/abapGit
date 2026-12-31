CLASS ltcl_remote_changes DEFINITION DEFERRED.
CLASS zcl_abapgit_gui_page_commit DEFINITION LOCAL FRIENDS ltcl_remote_changes.

CLASS lcl_settings DEFINITION FINAL.
  PUBLIC SECTION.
    INTERFACES zif_abapgit_persist_settings.
ENDCLASS.

CLASS lcl_settings IMPLEMENTATION.
  METHOD zif_abapgit_persist_settings~read.
    CREATE OBJECT ro_settings.
    ro_settings->set_defaults( ).
  ENDMETHOD.
  METHOD zif_abapgit_persist_settings~modify.
  ENDMETHOD.
ENDCLASS.

CLASS ltcl_remote_changes DEFINITION FINAL FOR TESTING
  DURATION SHORT
  RISK LEVEL HARMLESS.
  PRIVATE SECTION.
    DATA mi_previous_settings TYPE REF TO zif_abapgit_persist_settings.
    DATA mo_stage TYPE REF TO zcl_abapgit_stage.
    METHODS setup.
    METHODS teardown.
    METHODS says_what_happens FOR TESTING RAISING cx_static_check.
    METHODS no_warning FOR TESTING RAISING cx_static_check.
    METHODS switch_layout_keeps_input FOR TESTING RAISING cx_static_check.
    METHODS layout_switch FOR TESTING RAISING cx_static_check.
    METHODS add
      IMPORTING
        iv_filename TYPE string
        iv_rstate   TYPE zif_abapgit_git_definitions=>ty_item_state OPTIONAL
      RAISING
        cx_static_check.
    METHODS render
      RETURNING
        VALUE(rv_html) TYPE string
      RAISING
        cx_static_check.
    METHODS assert_contains
      IMPORTING
        iv_html TYPE string
        iv_text TYPE string.
ENDCLASS.

CLASS ltcl_remote_changes IMPLEMENTATION.

  METHOD setup.
    DATA lo_settings TYPE REF TO lcl_settings.
    mi_previous_settings = zcl_abapgit_persist_factory=>get_settings( ).
    CREATE OBJECT lo_settings.
    zcl_abapgit_persist_injector=>set_settings( lo_settings ).
    CREATE OBJECT mo_stage.
  ENDMETHOD.

  METHOD teardown.
    zcl_abapgit_persist_injector=>set_settings( mi_previous_settings ).
  ENDMETHOD.

  METHOD add.
    DATA ls_status TYPE zif_abapgit_definitions=>ty_result.
    ls_status-rstate = iv_rstate.
    mo_stage->add(
      iv_path     = '/src/'
      iv_filename = iv_filename
      is_status   = ls_status
      iv_data     = '00' ).
  ENDMETHOD.

  METHOD render.
    DATA lo_form TYPE REF TO zcl_abapgit_gui_page_commit.
    DATA li_repo TYPE REF TO zif_abapgit_repo_online.
    DATA li_html TYPE REF TO zif_abapgit_html.
    CREATE OBJECT lo_form
      EXPORTING
        ii_repo_online = li_repo
        io_stage       = mo_stage.
    li_html = lo_form->render_remote_changes( ).
    rv_html = li_html->render( ).
  ENDMETHOD.

  METHOD assert_contains.
    IF NOT iv_html CS iv_text.
      cl_abap_unit_assert=>fail( |"{ iv_text }" not found in { iv_html }| ).
    ENDIF.
  ENDMETHOD.

  METHOD says_what_happens.
    DATA ls_status TYPE zif_abapgit_definitions=>ty_result.
    DATA lv_html TYPE string.
    add( iv_filename = 'modified.abap'
         iv_rstate   = zif_abapgit_definitions=>c_state-modified ).
    add( iv_filename = 'gone.abap'
         iv_rstate   = zif_abapgit_definitions=>c_state-deleted ).
    add( 'local_only.abap' ).
    ls_status-rstate = zif_abapgit_definitions=>c_state-modified.
    mo_stage->rm(
      iv_path     = '/src/'
      iv_filename = 'removed.abap'
      is_status   = ls_status ).

    lv_html = render( ).
    assert_contains( iv_html = lv_html
                     iv_text = 'Overwrites changes made to /src/modified.abap in the remote' ).
    assert_contains( iv_html = lv_html
                     iv_text = 'Restores /src/gone.abap, which was deleted in the remote' ).
    assert_contains( iv_html = lv_html
                     iv_text = 'Deletes /src/removed.abap, which has also changed in the remote' ).
    IF lv_html CS 'local_only'.
      cl_abap_unit_assert=>fail( ).
    ENDIF.
  ENDMETHOD.

  METHOD no_warning.
    add( 'local_only.abap' ).
    cl_abap_unit_assert=>assert_initial( render( ) ).
  ENDMETHOD.

  METHOD layout_switch.
    DATA lo_form TYPE REF TO zcl_abapgit_gui_page_commit.
    DATA li_repo TYPE REF TO zif_abapgit_repo_online.
    DATA lv_html TYPE string.

    CREATE OBJECT lo_form
      EXPORTING
        ii_repo_online = li_repo
        io_stage       = mo_stage.

    " It is outside the form, but must send what is entered
    lv_html = lo_form->render_layout_switch( abap_false ).
    assert_contains( iv_html = lv_html
                     iv_text = `</i> Side by Side</a>` ).
    assert_contains( iv_html = lv_html
                     iv_text = `'switch_commit_layout', 'post', document.getElementById('commit-form')` ).
    assert_contains( iv_html = lo_form->render_layout_switch( abap_true )
                     iv_text = `</i> Over the Diff</a>` ).
  ENDMETHOD.

  METHOD switch_layout_keeps_input.
    DATA lo_form TYPE REF TO zcl_abapgit_gui_page_commit.
    DATA li_repo TYPE REF TO zif_abapgit_repo_online.
    DATA lt_postdata TYPE zif_abapgit_html_viewer=>ty_post_data.
    DATA lv_postdata LIKE LINE OF lt_postdata.
    DATA ls_handled TYPE zif_abapgit_gui_event_handler=>ty_handling_result.

    CREATE OBJECT lo_form
      EXPORTING
        ii_repo_online = li_repo
        io_stage       = mo_stage.
    lo_form->mo_validation_log->set(
      iv_key = 'committer_email'
      iv_val = 'Invalid email address' ).
    " Not validated: no committer, no comment. Errors of an earlier commit are outdated
    lv_postdata = 'body=My text'.
    APPEND lv_postdata TO lt_postdata.
    ls_handled = lo_form->zif_abapgit_gui_event_handler~on_event( zcl_abapgit_gui_event=>new(
      iv_action   = 'switch_commit_layout'
      it_postdata = lt_postdata ) ).

    cl_abap_unit_assert=>assert_equals(
      act = ls_handled-state
      exp = zcl_abapgit_gui=>c_event_state-re_render ).
    cl_abap_unit_assert=>assert_equals(
      act = lo_form->mo_form_data->get( 'body' )
      exp = 'My text' ).
    cl_abap_unit_assert=>assert_equals(
      act = lo_form->mo_validation_log->is_empty( )
      exp = abap_true ).
  ENDMETHOD.

ENDCLASS.
