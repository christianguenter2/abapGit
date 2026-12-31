CLASS ltcl_get_patch_data DEFINITION FINAL FOR TESTING
  DURATION SHORT
  RISK LEVEL HARMLESS.

  PRIVATE SECTION.
    METHODS:
      get_patch_data_add FOR TESTING RAISING cx_static_check,
      get_patch_data_remove FOR TESTING RAISING cx_static_check,
      invalid_patch_missing_file FOR TESTING RAISING cx_static_check,
      invalid_patch_missing_index FOR TESTING RAISING cx_static_check.

ENDCLASS.


CLASS ltcl_is_patch_line_possible DEFINITION FINAL FOR TESTING
  DURATION SHORT
  RISK LEVEL HARMLESS.

  PRIVATE SECTION.
    DATA:
      mv_is_patch_line_possible TYPE abap_bool,
      ms_diff_line              TYPE zif_abapgit_definitions=>ty_diff.

    METHODS:
      initial_diff_line FOR TESTING RAISING cx_static_check,
      for_update_patch_shd_be_possbl FOR TESTING RAISING cx_static_check,
      for_insert_patch_shd_be_possbl FOR TESTING RAISING cx_static_check,
      for_delete_patch_shd_be_possbl FOR TESTING RAISING cx_static_check,

      given_diff_line
        IMPORTING
          is_diff_line TYPE zif_abapgit_definitions=>ty_diff OPTIONAL,

      when_is_patch_line_possible,

      then_patch_shd_be_possible,
      then_patch_shd_not_be_possible.

ENDCLASS.

CLASS ltcl_selection DEFINITION DEFERRED.
CLASS zcl_abapgit_gui_page_patch DEFINITION LOCAL FRIENDS ltcl_is_patch_line_possible ltcl_selection.

CLASS ltcl_get_patch_data IMPLEMENTATION.

  METHOD get_patch_data_add.

    DATA: lv_file_name  TYPE string,
          lv_line_index TYPE string.

    zcl_abapgit_gui_page_patch=>get_patch_data(
      EXPORTING
        iv_patch      = |patch_line_zcl_test_git_add_p.clas.abap_0_19|
      IMPORTING
        ev_file_id    = lv_file_name
        ev_line_index = lv_line_index ).

    cl_abap_unit_assert=>assert_equals(
      exp = |zcl_test_git_add_p.clas.abap|
      act = lv_file_name ).

    cl_abap_unit_assert=>assert_equals(
      exp = |19|
      act = lv_line_index ).

  ENDMETHOD.

  METHOD get_patch_data_remove.

    DATA: lv_file_name  TYPE string,
          lv_line_index TYPE string.

    zcl_abapgit_gui_page_patch=>get_patch_data(
      EXPORTING
        iv_patch      = |patch_line_ztest_patch.prog.abap_0_39|
      IMPORTING
        ev_file_id    = lv_file_name
        ev_line_index = lv_line_index ).

    cl_abap_unit_assert=>assert_equals(
      exp = |ztest_patch.prog.abap|
      act = lv_file_name ).

    cl_abap_unit_assert=>assert_equals(
      exp = |39|
      act = lv_line_index ).

  ENDMETHOD.


  METHOD invalid_patch_missing_file.

    DATA: lv_file_name  TYPE string,
          lv_line_index TYPE string,
          lx_error      TYPE REF TO zcx_abapgit_exception.

    TRY.
        zcl_abapgit_gui_page_patch=>get_patch_data(
          EXPORTING
            iv_patch      = |patch_39|
          IMPORTING
            ev_file_id    = lv_file_name
            ev_line_index = lv_line_index ).

        cl_abap_unit_assert=>fail( ).

      CATCH zcx_abapgit_exception INTO lx_error.
        cl_abap_unit_assert=>assert_equals(
          exp = |Invalid patch|
          act = lx_error->get_text( ) ).
    ENDTRY.

  ENDMETHOD.

  METHOD invalid_patch_missing_index.

    DATA: lv_file_name  TYPE string,
          lv_line_index TYPE string,
          lx_error      TYPE REF TO zcx_abapgit_exception.

    TRY.
        zcl_abapgit_gui_page_patch=>get_patch_data(
          EXPORTING
            iv_patch      = |patch_ztest_patch.prog.abap|
          IMPORTING
            ev_file_id    = lv_file_name
            ev_line_index = lv_line_index ).

        cl_abap_unit_assert=>fail( ).

      CATCH zcx_abapgit_exception INTO lx_error.
        cl_abap_unit_assert=>assert_equals(
          exp = |Invalid patch|
          act = lx_error->get_text( ) ).
    ENDTRY.

  ENDMETHOD.

ENDCLASS.



CLASS ltcl_is_patch_line_possible IMPLEMENTATION.

  METHOD initial_diff_line.

    given_diff_line( ).
    when_is_patch_line_possible( ).
    then_patch_shd_not_be_possible( ).

  ENDMETHOD.


  METHOD for_update_patch_shd_be_possbl.

    DATA: ls_diff_line TYPE zif_abapgit_definitions=>ty_diff.

    ls_diff_line-result = zif_abapgit_definitions=>c_diff-update.

    given_diff_line( ls_diff_line ).
    when_is_patch_line_possible( ).
    then_patch_shd_be_possible( ).

  ENDMETHOD.


  METHOD for_insert_patch_shd_be_possbl.

    DATA: ls_diff_line TYPE zif_abapgit_definitions=>ty_diff.

    ls_diff_line-result = zif_abapgit_definitions=>c_diff-insert.

    given_diff_line( ls_diff_line ).
    when_is_patch_line_possible( ).
    then_patch_shd_be_possible( ).

  ENDMETHOD.


  METHOD for_delete_patch_shd_be_possbl.

    DATA: ls_diff_line TYPE zif_abapgit_definitions=>ty_diff.

    ls_diff_line-result = zif_abapgit_definitions=>c_diff-delete.

    given_diff_line( ls_diff_line ).
    when_is_patch_line_possible( ).
    then_patch_shd_be_possible( ).

  ENDMETHOD.


  METHOD when_is_patch_line_possible.

    mv_is_patch_line_possible = zcl_abapgit_gui_page_patch=>is_patch_line_possible( ms_diff_line ).

  ENDMETHOD.


  METHOD then_patch_shd_be_possible.

    cl_abap_unit_assert=>assert_not_initial(
      act = mv_is_patch_line_possible
      msg = |Patch should be possible| ).

  ENDMETHOD.


  METHOD then_patch_shd_not_be_possible.

    cl_abap_unit_assert=>assert_initial(
      act = mv_is_patch_line_possible
      msg = |Patch should not be possible| ).

  ENDMETHOD.


  METHOD given_diff_line.

    ms_diff_line = is_diff_line.

  ENDMETHOD.

ENDCLASS.


CLASS lcl_continue_repo DEFINITION FINAL INHERITING FROM zcl_abapgit_repo.
  PUBLIC SECTION.
    CONSTANTS c_old_head TYPE zif_abapgit_git_definitions=>ty_sha1
      VALUE '1111111111111111111111111111111111111111'.
    CONSTANTS c_new_head TYPE zif_abapgit_git_definitions=>ty_sha1
      VALUE '2222222222222222222222222222222222222222'.
    DATA mv_pushes TYPE i.
    DATA mv_branches_created TYPE i.
    DATA mv_head TYPE zif_abapgit_git_definitions=>ty_sha1 VALUE c_old_head.
    DATA mv_fail_push TYPE abap_bool.
    DATA mv_fail_after_push TYPE abap_bool.
    DATA mv_login_after_push TYPE abap_bool.
    DATA mv_head_of_new_branch TYPE zif_abapgit_git_definitions=>ty_sha1.
    INTERFACES zif_abapgit_repo_online.
    METHODS set_inspection
      IMPORTING
        iv_variant      TYPE sci_chkv
        iv_block_commit TYPE abap_bool DEFAULT abap_false.
    METHODS set_branch
      IMPORTING
        iv_name TYPE string.
    METHODS zif_abapgit_repo~get_files_local REDEFINITION.
    METHODS zif_abapgit_repo~get_files_local_filtered REDEFINITION.
    METHODS zif_abapgit_repo~get_files_remote REDEFINITION.
    METHODS zif_abapgit_repo~find_remote_dot_abapgit REDEFINITION.
ENDCLASS.

CLASS lcl_continue_transport DEFINITION FINAL.
  PUBLIC SECTION.
    INTERFACES zif_abapgit_git_transport.
    INTERFACES zif_abapgit_git_branch_list.
    DATA mv_head TYPE zif_abapgit_git_definitions=>ty_sha1 VALUE lcl_continue_repo=>c_old_head.
    DATA mv_unreadable TYPE abap_bool.
ENDCLASS.

CLASS lcl_continue_user DEFINITION FINAL.
  PUBLIC SECTION.
    INTERFACES zif_abapgit_persist_user.
    DATA ms_settings TYPE zif_abapgit_persist_user=>ty_s_user_settings.
    DATA mv_fail_save TYPE abap_bool.
ENDCLASS.

CLASS lcl_continue_settings DEFINITION FINAL.
  PUBLIC SECTION.
    INTERFACES zif_abapgit_persist_settings.
    DATA mo_settings TYPE REF TO zcl_abapgit_settings.
ENDCLASS.

CLASS lcl_continue_repo_srv DEFINITION FINAL.
  PUBLIC SECTION.
    INTERFACES zif_abapgit_repo_srv.
    DATA mi_repo TYPE REF TO zif_abapgit_repo.
ENDCLASS.

CLASS lcl_continue_patch DEFINITION FINAL INHERITING FROM zcl_abapgit_gui_page_patch.
  PUBLIC SECTION.
    DATA mv_refreshes TYPE i.
    DATA mv_fail_refresh TYPE abap_bool.
    METHODS get_diffs
      RETURNING
        VALUE(rt_diffs) TYPE zif_abapgit_gui_diff=>ty_file_diffs.
  PROTECTED SECTION.
    METHODS get_files_and_status REDEFINITION.
    METHODS refresh_full REDEFINITION.
ENDCLASS.

CLASS ltcl_continue_patching DEFINITION FINAL FOR TESTING
  DURATION SHORT
  RISK LEVEL HARMLESS.
  PRIVATE SECTION.
    DATA mi_previous_srv TYPE REF TO zif_abapgit_repo_srv.
    DATA mi_previous_user TYPE REF TO zif_abapgit_persist_user.
    DATA mi_previous_settings TYPE REF TO zif_abapgit_persist_settings.
    DATA mo_repo TYPE REF TO lcl_continue_repo.
    DATA mo_patch TYPE REF TO zcl_abapgit_gui_page_patch.
    DATA mo_fixture TYPE REF TO lcl_continue_patch.
    DATA mo_transport TYPE REF TO lcl_continue_transport.
    DATA mo_form TYPE REF TO zcl_abapgit_gui_page_commit.
    METHODS setup RAISING cx_static_check.
    METHODS teardown.
    METHODS successive_patches FOR TESTING RAISING cx_static_check.
    METHODS invalid_commit_keeps_patch FOR TESTING RAISING cx_static_check.
    METHODS reject_continue_without_patch FOR TESTING RAISING cx_static_check.
    METHODS commit_with_remaining_changes FOR TESTING RAISING cx_static_check.
    METHODS commit_without_remaining FOR TESTING RAISING cx_static_check.
    METHODS commit_refresh_failure FOR TESTING RAISING cx_static_check.
    METHODS commit_refresh_warning FOR TESTING RAISING cx_static_check.
    METHODS commit_returns_to_bookmark FOR TESTING RAISING cx_static_check.
    METHODS cancel_closes_form FOR TESTING RAISING cx_static_check.
    METHODS failed_push_keeps_form FOR TESTING RAISING cx_static_check.
    METHODS failure_after_push FOR TESTING RAISING cx_static_check.
    METHODS remote_changed_after_failure FOR TESTING RAISING cx_static_check.
    METHODS unclear_push_then_changed FOR TESTING RAISING cx_static_check.
    METHODS unclear_push_then_unchanged FOR TESTING RAISING cx_static_check.
    METHODS login_after_push FOR TESTING RAISING cx_static_check.
    METHODS refresh_fails_before_review FOR TESTING RAISING cx_static_check.
    METHODS new_branch_already_changed FOR TESTING RAISING cx_static_check.
    METHODS new_branch_changed_standalone FOR TESTING RAISING cx_static_check.
    METHODS new_branch_and_failed_push FOR TESTING RAISING cx_static_check.
    METHODS commit_patch
      IMPORTING iv_action         TYPE string DEFAULT 'commit_patch'
                iv_new_branch     TYPE string OPTIONAL
      RETURNING VALUE(rs_handled) TYPE zif_abapgit_gui_event_handler=>ty_handling_result
      RAISING   cx_static_check.
    METHODS commit_fails
      IMPORTING iv_new_branch  TYPE string OPTIONAL
      RETURNING VALUE(rv_text) TYPE string
      RAISING   cx_static_check.
ENDCLASS.


CLASS lcl_continue_repo_srv IMPLEMENTATION.
  METHOD zif_abapgit_repo_srv~get.
    ri_repo = mi_repo.
  ENDMETHOD.
  METHOD zif_abapgit_repo_srv~init.
  ENDMETHOD.
  METHOD zif_abapgit_repo_srv~delete.
  ENDMETHOD.
  METHOD zif_abapgit_repo_srv~is_repo_installed.
  ENDMETHOD.
  METHOD zif_abapgit_repo_srv~list.
  ENDMETHOD.
  METHOD zif_abapgit_repo_srv~list_favorites.
  ENDMETHOD.
  METHOD zif_abapgit_repo_srv~new_offline.
  ENDMETHOD.
  METHOD zif_abapgit_repo_srv~new_online.
  ENDMETHOD.
  METHOD zif_abapgit_repo_srv~purge.
  ENDMETHOD.
  METHOD zif_abapgit_repo_srv~validate_package.
  ENDMETHOD.
  METHOD zif_abapgit_repo_srv~validate_url.
  ENDMETHOD.
  METHOD zif_abapgit_repo_srv~get_repo_from_package.
  ENDMETHOD.
  METHOD zif_abapgit_repo_srv~get_repo_from_url.
  ENDMETHOD.
  METHOD zif_abapgit_repo_srv~get_label_list.
  ENDMETHOD.
  METHOD zif_abapgit_repo_srv~reload.
  ENDMETHOD.
ENDCLASS.

CLASS lcl_continue_repo IMPLEMENTATION.
  METHOD set_inspection.
    ms_data-local_settings-code_inspector_check_variant = iv_variant.
    ms_data-local_settings-block_commit = iv_block_commit.
  ENDMETHOD.
  METHOD set_branch.
    ms_data-branch_name = iv_name.
  ENDMETHOD.
  METHOD zif_abapgit_repo_online~get_url.
    rv_url = ms_data-url.
  ENDMETHOD.
  METHOD zif_abapgit_repo_online~get_selected_branch.
    rv_name = ms_data-branch_name.
  ENDMETHOD.
  METHOD zif_abapgit_repo_online~set_url.
  ENDMETHOD.
  METHOD zif_abapgit_repo_online~select_branch.
  ENDMETHOD.
  METHOD zif_abapgit_repo_online~get_selected_commit.
  ENDMETHOD.
  METHOD zif_abapgit_repo_online~get_current_remote.
    rv_sha1 = mv_head.
  ENDMETHOD.
  METHOD zif_abapgit_repo_online~select_commit.
  ENDMETHOD.
  METHOD zif_abapgit_repo_online~switch_origin.
  ENDMETHOD.
  METHOD zif_abapgit_repo_online~get_switched_origin.
  ENDMETHOD.
  METHOD zif_abapgit_repo_online~push.
    mv_pushes = mv_pushes + 1.
    IF mv_fail_push = abap_true.
      zcx_abapgit_exception=>raise( 'Test push failure' ).
    ENDIF.
    mv_head = c_new_head.
    IF mv_fail_after_push = abap_true.
      zcx_abapgit_exception=>raise( 'Test failure after push' ).
    ENDIF.
    IF mv_login_after_push = abap_true.
      RAISE EXCEPTION TYPE zcx_abapgit_auth_required.
    ENDIF.
  ENDMETHOD.
  METHOD zif_abapgit_repo_online~create_branch.
    mv_branches_created = mv_branches_created + 1.
    ms_data-branch_name = iv_name.
    IF mv_head_of_new_branch IS NOT INITIAL.
      mv_head = mv_head_of_new_branch.
    ENDIF.
  ENDMETHOD.
  METHOD zif_abapgit_repo_online~check_for_valid_branch.
  ENDMETHOD.
  METHOD zif_abapgit_repo_online~get_remote_settings.
  ENDMETHOD.
  METHOD zif_abapgit_repo~get_files_local.
    DATA ls_file LIKE LINE OF rt_files.
    ls_file-file-path = '/'.
    ls_file-file-filename = 'test.abap'.
    ls_file-file-data = zcl_abapgit_convert=>string_to_xstring_utf8(
      |unchanged\nfirst new\nsecond new\n| ).
    ls_file-file-sha1 = zcl_abapgit_hash=>sha1_blob( ls_file-file-data ).
    APPEND ls_file TO rt_files.
  ENDMETHOD.
  METHOD zif_abapgit_repo~get_files_local_filtered.
    " The patch page's constructor calls the inherited get_files_and_status, which asks for
    " the filtered files; the real method would serialize the repository package ($TMP)
    rt_files = zif_abapgit_repo~get_files_local( ).
  ENDMETHOD.
  METHOD zif_abapgit_repo~get_files_remote.
    DATA ls_file LIKE LINE OF rt_files.
    ls_file-path = '/'.
    ls_file-filename = 'test.abap'.
    ls_file-data = zcl_abapgit_convert=>string_to_xstring_utf8(
      |unchanged\nfirst old\nsecond old\n| ).
    ls_file-sha1 = zcl_abapgit_hash=>sha1_blob( ls_file-data ).
    INSERT ls_file INTO TABLE rt_files.
  ENDMETHOD.
  METHOD zif_abapgit_repo~find_remote_dot_abapgit.
  ENDMETHOD.
ENDCLASS.

CLASS lcl_continue_transport IMPLEMENTATION.
  METHOD zif_abapgit_git_transport~branches.
    IF mv_unreadable = abap_true.
      zcx_abapgit_exception=>raise( 'Test connection failure' ).
    ENDIF.
    ri_branch_list = me.
  ENDMETHOD.
  METHOD zif_abapgit_git_branch_list~find_by_name.
    rs_branch-name = iv_branch_name.
    rs_branch-sha1 = mv_head.
  ENDMETHOD.
  METHOD zif_abapgit_git_branch_list~get_head_symref.
  ENDMETHOD.
  METHOD zif_abapgit_git_branch_list~get_all.
  ENDMETHOD.
  METHOD zif_abapgit_git_branch_list~get_branches_only.
  ENDMETHOD.
  METHOD zif_abapgit_git_branch_list~get_tags_only.
  ENDMETHOD.
ENDCLASS.

CLASS lcl_continue_user IMPLEMENTATION.
  METHOD zif_abapgit_persist_user~get_changes_only.
  ENDMETHOD.
  METHOD zif_abapgit_persist_user~get_default_git_user_email.
  ENDMETHOD.
  METHOD zif_abapgit_persist_user~get_default_git_user_name.
  ENDMETHOD.
  METHOD zif_abapgit_persist_user~get_diff_unified.
  ENDMETHOD.
  METHOD zif_abapgit_persist_user~get_favorites.
  ENDMETHOD.
  METHOD zif_abapgit_persist_user~get_hide_files.
  ENDMETHOD.
  METHOD zif_abapgit_persist_user~get_show_folders.
  ENDMETHOD.
  METHOD zif_abapgit_persist_user~get_repo_git_user_email.
  ENDMETHOD.
  METHOD zif_abapgit_persist_user~get_repo_git_user_name.
  ENDMETHOD.
  METHOD zif_abapgit_persist_user~get_repo_last_change_seen.
  ENDMETHOD.
  METHOD zif_abapgit_persist_user~get_repo_login.
  ENDMETHOD.
  METHOD zif_abapgit_persist_user~get_repo_show.
  ENDMETHOD.
  METHOD zif_abapgit_persist_user~is_favorite_repo.
  ENDMETHOD.
  METHOD zif_abapgit_persist_user~set_default_git_user_email.
  ENDMETHOD.
  METHOD zif_abapgit_persist_user~set_default_git_user_name.
  ENDMETHOD.
  METHOD zif_abapgit_persist_user~set_repo_git_user_email.
  ENDMETHOD.
  METHOD zif_abapgit_persist_user~set_repo_git_user_name.
  ENDMETHOD.
  METHOD zif_abapgit_persist_user~set_repo_last_change_seen.
  ENDMETHOD.
  METHOD zif_abapgit_persist_user~set_repo_login.
  ENDMETHOD.
  METHOD zif_abapgit_persist_user~set_repo_show.
  ENDMETHOD.
  METHOD zif_abapgit_persist_user~toggle_changes_only.
  ENDMETHOD.
  METHOD zif_abapgit_persist_user~get_order_by.
  ENDMETHOD.
  METHOD zif_abapgit_persist_user~set_order_by.
  ENDMETHOD.
  METHOD zif_abapgit_persist_user~get_order_descending.
  ENDMETHOD.
  METHOD zif_abapgit_persist_user~set_order_descending.
  ENDMETHOD.
  METHOD zif_abapgit_persist_user~get_diff_first.
  ENDMETHOD.
  METHOD zif_abapgit_persist_user~set_diff_first.
  ENDMETHOD.
  METHOD zif_abapgit_persist_user~toggle_diff_unified.
  ENDMETHOD.
  METHOD zif_abapgit_persist_user~toggle_favorite.
  ENDMETHOD.
  METHOD zif_abapgit_persist_user~toggle_hide_files.
  ENDMETHOD.
  METHOD zif_abapgit_persist_user~toggle_show_folders.
  ENDMETHOD.
  METHOD zif_abapgit_persist_user~get_settings.
  ENDMETHOD.
  METHOD zif_abapgit_persist_user~set_settings.
    IF mv_fail_save = abap_true.
      zcx_abapgit_exception=>raise( 'Test save failure' ).
    ENDIF.
    ms_settings = is_user_settings.
  ENDMETHOD.
  METHOD zif_abapgit_persist_user~get_list_settings.
  ENDMETHOD.
  METHOD zif_abapgit_persist_user~set_list_settings.
  ENDMETHOD.
  METHOD zif_abapgit_persist_user~get_flow_settings.
  ENDMETHOD.
  METHOD zif_abapgit_persist_user~set_flow_settings.
  ENDMETHOD.
ENDCLASS.

CLASS lcl_continue_settings IMPLEMENTATION.
  METHOD zif_abapgit_persist_settings~read.
    IF mo_settings IS BOUND.
      ro_settings = mo_settings.
      RETURN.
    ENDIF.
    CREATE OBJECT ro_settings.
    ro_settings->set_defaults( ).
  ENDMETHOD.
  METHOD zif_abapgit_persist_settings~modify.
  ENDMETHOD.
ENDCLASS.

CLASS lcl_continue_patch IMPLEMENTATION.
  METHOD refresh_full.
    " Simulate a successful push changing the remote, without network access
    mv_refreshes = mv_refreshes + 1.
    IF mv_fail_refresh = abap_true.
      zcx_abapgit_exception=>raise( 'Test refresh failure' ).
    ENDIF.
  ENDMETHOD.

  METHOD get_diffs.
    rt_diffs = mt_diff_files.
  ENDMETHOD.

  METHOD get_files_and_status.
    DATA ls_local LIKE LINE OF et_local.
    DATA ls_remote LIKE LINE OF et_remote.
    DATA ls_status LIKE LINE OF et_status.
    DATA lv_remote TYPE string.
    DATA lv_local TYPE string.

    CLEAR: et_local, et_remote, et_status.
    lv_local = |unchanged\nfirst new\nsecond new\n|.
    CASE mv_refreshes.
      WHEN 0.
        lv_remote = |unchanged\nfirst old\nsecond old\n|.
      WHEN 1.
        lv_remote = |unchanged\nfirst new\nsecond old\n|.
      WHEN OTHERS.
        lv_remote = lv_local.
    ENDCASE.
    ls_local-file-path = '/'.
    ls_local-file-filename = 'test.abap'.
    ls_local-file-data = zcl_abapgit_convert=>string_to_xstring_utf8( lv_local ).
    APPEND ls_local TO et_local.
    ls_remote-path = '/'.
    ls_remote-filename = 'test.abap'.
    ls_remote-data = zcl_abapgit_convert=>string_to_xstring_utf8( lv_remote ).
    INSERT ls_remote INTO TABLE et_remote.
    ls_status-path = '/'.
    ls_status-filename = 'test.abap'.
    IF lv_local = lv_remote.
      ls_status-match = abap_true.
    ELSE.
      ls_status-lstate = zif_abapgit_definitions=>c_state-modified.
    ENDIF.
    APPEND ls_status TO et_status.
  ENDMETHOD.
ENDCLASS.

CLASS ltcl_continue_patching IMPLEMENTATION.
  METHOD setup.
    DATA lo_srv TYPE REF TO lcl_continue_repo_srv.
    DATA ls_repo TYPE zif_abapgit_persistence=>ty_repo.
    DATA ls_file TYPE zif_abapgit_git_definitions=>ty_file.
    DATA lo_user TYPE REF TO lcl_continue_user.
    DATA lo_settings TYPE REF TO lcl_continue_settings.
    DATA lo_stage TYPE REF TO zcl_abapgit_stage.

    mi_previous_srv = zcl_abapgit_repo_srv=>get_instance( ).
    mi_previous_user = zcl_abapgit_persist_factory=>get_user( ).
    mi_previous_settings = zcl_abapgit_persist_factory=>get_settings( ).
    CREATE OBJECT lo_settings.
    zcl_abapgit_persist_injector=>set_settings( lo_settings ).
    CREATE OBJECT lo_user.
    zcl_abapgit_persist_injector=>set_current_user( lo_user ).
    CREATE OBJECT lo_srv.
    ls_repo-key = '1'.
    ls_repo-url = 'https://github.com/abapGit/abapGit.git'.
    ls_repo-branch_name = 'refs/heads/main'.
    ls_repo-package = '$TMP'.
    ls_repo-dot_abapgit = zcl_abapgit_dot_abapgit=>build_default( )->get_data( ).
    ls_repo-dot_abapgit-folder_logic = zif_abapgit_dot_abapgit=>c_folder_logic-full.
    CREATE OBJECT lo_srv->mi_repo TYPE lcl_continue_repo
      EXPORTING
        is_data = ls_repo.
    mo_repo ?= lo_srv->mi_repo.
    zcl_abapgit_repo_srv=>inject_instance( lo_srv ).
    ls_file-path = '/'.
    ls_file-filename = 'test.abap'.
    CREATE OBJECT mo_fixture
      EXPORTING
        iv_key  = ls_repo-key
        is_file = ls_file.
    mo_patch = mo_fixture.

    CREATE OBJECT mo_transport.
    zcl_abapgit_git_injector=>set_git_transport( mo_transport ).
    CREATE OBJECT lo_stage.
    mo_form = zcl_abapgit_gui_page_commit=>create_embedded(
      ii_repo_online = mo_repo
      io_stage       = lo_stage
      io_patch       = mo_patch
      iv_head        = mo_repo->mv_head ).
  ENDMETHOD.

  METHOD teardown.
    zcl_abapgit_git_injector=>set_git_transport( ).
    zcl_abapgit_repo_srv=>inject_instance( mi_previous_srv ).
    zcl_abapgit_persist_injector=>set_current_user( mi_previous_user ).
    zcl_abapgit_persist_injector=>set_settings( mi_previous_settings ).
  ENDMETHOD.

  METHOD commit_patch.
    DATA lt_postdata TYPE zif_abapgit_html_viewer=>ty_post_data.
    DATA lv_postdata LIKE LINE OF lt_postdata.

    lv_postdata = |comment=Test&committer_name=Committer&committer_email=test@example.org&new_branch_name={ iv_new_branch }|.
    APPEND lv_postdata TO lt_postdata.
    rs_handled = mo_form->zif_abapgit_gui_event_handler~on_event(
      zcl_abapgit_gui_event=>new( iv_action = iv_action
        it_postdata = lt_postdata ) ).
  ENDMETHOD.

  METHOD commit_fails.
    DATA lx_error TYPE REF TO zcx_abapgit_exception.
    TRY.
        commit_patch( iv_new_branch = iv_new_branch ).
        cl_abap_unit_assert=>fail( ).
      CATCH zcx_abapgit_exception INTO lx_error.
        rv_text = lx_error->get_text( ).
    ENDTRY.
  ENDMETHOD.

  METHOD commit_returns_to_bookmark.
    DATA ls_handled TYPE zif_abapgit_gui_event_handler=>ty_handling_result.
    ls_handled = commit_patch( iv_action = 'commit' ).
    cl_abap_unit_assert=>assert_equals(
      act = ls_handled-state
      exp = zcl_abapgit_gui=>c_event_state-go_back_to_bookmark ).
    cl_abap_unit_assert=>assert_equals(
      act = mo_repo->mv_pushes
      exp = 1 ).
  ENDMETHOD.

  METHOD cancel_closes_form.
    DATA ls_handled TYPE zif_abapgit_gui_event_handler=>ty_handling_result.
    cl_abap_unit_assert=>assert_equals(
      act = mo_form->is_closed( )
      exp = abap_false ).
    ls_handled = mo_form->zif_abapgit_gui_event_handler~on_event(
      zcl_abapgit_gui_event=>new( iv_action = zif_abapgit_definitions=>c_action-go_back ) ).
    cl_abap_unit_assert=>assert_equals(
      act = ls_handled-state
      exp = zcl_abapgit_gui=>c_event_state-re_render ).
    cl_abap_unit_assert=>assert_equals(
      act = mo_form->is_closed( )
      exp = abap_true ).
    cl_abap_unit_assert=>assert_initial( mo_repo->mv_pushes ).
  ENDMETHOD.

  METHOD failed_push_keeps_form.
    mo_repo->mv_fail_push = abap_true.
    cl_abap_unit_assert=>assert_equals(
      act = commit_fails( )
      exp = 'Test push failure' ).
    cl_abap_unit_assert=>assert_equals(
      act = mo_form->is_closed( )
      exp = abap_false ).
    cl_abap_unit_assert=>assert_initial( mo_fixture->mv_refreshes ).
  ENDMETHOD.

  METHOD failure_after_push.
    " The remote has accepted the commit, it must not be possible to push it again
    DATA ls_handled TYPE zif_abapgit_gui_event_handler=>ty_handling_result.
    mo_repo->mv_fail_after_push = abap_true.
    ls_handled = commit_patch( ).
    cl_abap_unit_assert=>assert_equals(
      act = ls_handled-state
      exp = zcl_abapgit_gui=>c_event_state-re_render ).
    cl_abap_unit_assert=>assert_equals(
      act = mo_form->is_closed( )
      exp = abap_true ).
  ENDMETHOD.

  METHOD remote_changed_after_failure.
    DATA ls_handled TYPE zif_abapgit_gui_event_handler=>ty_handling_result.
    mo_repo->mv_fail_push = abap_true.
    mo_transport->mv_head = lcl_continue_repo=>c_new_head.
    ls_handled = commit_patch( ).
    cl_abap_unit_assert=>assert_equals(
      act = ls_handled-state
      exp = zcl_abapgit_gui=>c_event_state-re_render ).
    cl_abap_unit_assert=>assert_equals(
      act = mo_form->is_closed( )
      exp = abap_true ).
    cl_abap_unit_assert=>assert_equals(
      act = mo_fixture->mv_refreshes
      exp = 1 ).
  ENDMETHOD.

  METHOD unclear_push_then_changed.
    mo_repo->mv_fail_push = abap_true.
    mo_transport->mv_unreadable = abap_true.
    cl_abap_unit_assert=>assert_equals(
      act = commit_fails( )
      exp = 'Test push failure' ).

    mo_repo->mv_fail_push = abap_false.
    mo_transport->mv_unreadable = abap_false.
    mo_transport->mv_head = lcl_continue_repo=>c_new_head.
    commit_patch( ).
    cl_abap_unit_assert=>assert_equals(
      act = mo_repo->mv_pushes
      exp = 1 ).
    cl_abap_unit_assert=>assert_equals(
      act = mo_form->is_closed( )
      exp = abap_true ).
  ENDMETHOD.

  METHOD unclear_push_then_unchanged.
    mo_repo->mv_fail_push = abap_true.
    mo_transport->mv_unreadable = abap_true.
    commit_fails( ).

    " Still not readable: nothing is pushed
    cl_abap_unit_assert=>assert_equals(
      act = commit_fails( )
      exp = 'Test connection failure' ).
    cl_abap_unit_assert=>assert_equals(
      act = mo_repo->mv_pushes
      exp = 1 ).

    mo_repo->mv_fail_push = abap_false.
    mo_transport->mv_unreadable = abap_false.
    commit_patch( ).
    cl_abap_unit_assert=>assert_equals(
      act = mo_repo->mv_pushes
      exp = 2 ).
  ENDMETHOD.

  METHOD login_after_push.
    " The GUI would repeat the event after a login, and push again
    DATA ls_handled TYPE zif_abapgit_gui_event_handler=>ty_handling_result.
    mo_repo->mv_login_after_push = abap_true.
    ls_handled = commit_patch( iv_action = 'commit' ).
    cl_abap_unit_assert=>assert_equals(
      act = ls_handled-state
      exp = zcl_abapgit_gui=>c_event_state-go_back_to_bookmark ).
  ENDMETHOD.

  METHOD refresh_fails_before_review.
    " As long as the page does not show the new remote state, nothing is pushed
    mo_repo->mv_fail_push = abap_true.
    mo_transport->mv_head = lcl_continue_repo=>c_new_head.
    mo_fixture->mv_fail_refresh = abap_true.
    cl_abap_unit_assert=>assert_equals(
      act = commit_fails( )
      exp = 'Test refresh failure' ).
    cl_abap_unit_assert=>assert_equals(
      act = mo_form->is_closed( )
      exp = abap_false ).

    mo_repo->mv_fail_push = abap_false.
    mo_fixture->mv_fail_refresh = abap_false.
    commit_patch( ).
    cl_abap_unit_assert=>assert_equals(
      act = mo_repo->mv_pushes
      exp = 1 ).
    cl_abap_unit_assert=>assert_equals(
      act = mo_form->is_closed( )
      exp = abap_true ).
  ENDMETHOD.

  METHOD new_branch_already_changed.
    mo_repo->mv_head_of_new_branch = lcl_continue_repo=>c_new_head.
    commit_patch( iv_new_branch = 'feature' ).
    cl_abap_unit_assert=>assert_initial( mo_repo->mv_pushes ).
    cl_abap_unit_assert=>assert_equals(
      act = mo_form->is_closed( )
      exp = abap_true ).
  ENDMETHOD.

  METHOD new_branch_changed_standalone.
    " The commit page opened from Stage has no patch page
    DATA lo_page TYPE REF TO zcl_abapgit_gui_page_hoc.
    DATA lo_stage TYPE REF TO zcl_abapgit_stage.

    CREATE OBJECT lo_stage.
    lo_page ?= zcl_abapgit_gui_page_commit=>create(
      ii_repo_online = mo_repo
      io_stage       = lo_stage ).
    mo_form ?= lo_page->get_child( ).
    mo_repo->mv_head_of_new_branch = lcl_continue_repo=>c_new_head.
    TRY.
        commit_patch( iv_action     = 'commit'
                      iv_new_branch = 'feature' ).
        cl_abap_unit_assert=>fail( ).
      CATCH zcx_abapgit_exception ##NO_HANDLER.
    ENDTRY.
    cl_abap_unit_assert=>assert_equals(
      act = mo_repo->mv_branches_created
      exp = 1 ).
    cl_abap_unit_assert=>assert_initial( mo_repo->mv_pushes ).
  ENDMETHOD.

  METHOD new_branch_and_failed_push.
    mo_repo->mv_fail_push = abap_true.
    cl_abap_unit_assert=>assert_equals(
      act = commit_fails( 'feature' )
      exp = 'Test push failure (branch feature was created and is now selected)' ).

    " The same request again does not create it twice
    mo_repo->mv_fail_push = abap_false.
    commit_patch( iv_new_branch = 'feature' ).
    cl_abap_unit_assert=>assert_equals(
      act = mo_repo->mv_branches_created
      exp = 1 ).
    cl_abap_unit_assert=>assert_equals(
      act = mo_repo->mv_pushes
      exp = 2 ).
  ENDMETHOD.

  METHOD commit_with_remaining_changes.
    DATA ls_handled TYPE zif_abapgit_gui_event_handler=>ty_handling_result.
    ls_handled = commit_patch( ).
    cl_abap_unit_assert=>assert_equals(
      act = ls_handled-state
      exp = zcl_abapgit_gui=>c_event_state-re_render ).
    cl_abap_unit_assert=>assert_equals(
      act = mo_form->is_closed( )
      exp = abap_true ).
    cl_abap_unit_assert=>assert_equals(
      act = mo_repo->mv_pushes
      exp = 1 ).
    cl_abap_unit_assert=>assert_equals(
      act = mo_fixture->mv_refreshes
      exp = 1 ).
  ENDMETHOD.

  METHOD commit_without_remaining.
    DATA ls_handled TYPE zif_abapgit_gui_event_handler=>ty_handling_result.
    mo_fixture->mv_refreshes = 1.
    ls_handled = commit_patch( ).
    cl_abap_unit_assert=>assert_equals(
      act = ls_handled-state
      exp = zcl_abapgit_gui=>c_event_state-go_back_to_bookmark ).
    cl_abap_unit_assert=>assert_equals(
      act = mo_repo->mv_pushes
      exp = 1 ).
    cl_abap_unit_assert=>assert_initial( mo_fixture->get_diffs( ) ).
  ENDMETHOD.

  METHOD commit_refresh_failure.
    DATA ls_handled TYPE zif_abapgit_gui_event_handler=>ty_handling_result.
    mo_fixture->mv_fail_refresh = abap_true.
    ls_handled = commit_patch( ).
    cl_abap_unit_assert=>assert_equals(
      act = ls_handled-state
      exp = zcl_abapgit_gui=>c_event_state-go_back_to_bookmark ).
    cl_abap_unit_assert=>assert_equals(
      act = mo_repo->mv_pushes
      exp = 1 ).
    cl_abap_unit_assert=>assert_equals(
      act = mo_fixture->mv_refreshes
      exp = 1 ).
  ENDMETHOD.

  METHOD commit_refresh_warning.
    DATA ls_handled TYPE zif_abapgit_gui_event_handler=>ty_handling_result.
    DATA lv_message TYPE string.
    DATA lv_act TYPE abap_bool.
    mo_fixture->mv_fail_refresh = abap_true.
    ls_handled = commit_patch( ).
    " MESSAGE with a free text fills these fields on SAP, but not in open-abap
    CONCATENATE sy-msgv1 sy-msgv2 sy-msgv3 sy-msgv4 INTO lv_message.
    lv_act = boolc( lv_message CS 'Commit was successful, but reading the remaining changes failed' ).
    cl_abap_unit_assert=>assert_equals(
      act = lv_act
      exp = abap_true ).
  ENDMETHOD.

  METHOD successive_patches.
    DATA lt_files TYPE zif_abapgit_gui_diff=>ty_file_diffs.
    DATA ls_file LIKE LINE OF lt_files.
    DATA lt_diff TYPE zif_abapgit_definitions=>ty_diffs_tt.
    DATA ls_line LIKE LINE OF lt_diff.
    DATA ls_commit TYPE zif_abapgit_services_git=>ty_commit_fields.
    DATA lv_updates TYPE i.

    lt_files = mo_fixture->get_diffs( ).
    READ TABLE lt_files INTO ls_file INDEX 1.
    cl_abap_unit_assert=>assert_subrc( ).
    ls_file-o_diff->set_patch_new(
      iv_line_new   = 2
      iv_patch_flag = abap_true ).
    ls_commit-committer_name = 'Committer'.
    ls_commit-committer_email = 'committer@example.org'.
    ls_commit-author_name = 'Author'.
    ls_commit-author_email = 'author@example.org'.
    ls_commit-comment = 'First patch'.
    ls_commit-body = 'First description'.

    cl_abap_unit_assert=>assert_equals(
      act = mo_patch->continue_patching( ls_commit )
      exp = abap_true ).
    lt_files = mo_fixture->get_diffs( ).
    READ TABLE lt_files INTO ls_file INDEX 1.
    cl_abap_unit_assert=>assert_subrc( ).
    lt_diff = ls_file-o_diff->get( ).
    LOOP AT lt_diff INTO ls_line.
      cl_abap_unit_assert=>assert_initial( ls_line-patch_flag ).
      IF ls_line-result = zif_abapgit_definitions=>c_diff-update.
        lv_updates = lv_updates + 1.
        cl_abap_unit_assert=>assert_equals(
          act = ls_line-old
          exp = 'second old' ).
        cl_abap_unit_assert=>assert_equals(
          act = ls_line-new
          exp = 'second new' ).
      ENDIF.
    ENDLOOP.
    cl_abap_unit_assert=>assert_equals(
      act = lv_updates
      exp = 1 ).

    " Completing the single-file scope must return to the repository
    cl_abap_unit_assert=>assert_equals(
      act = mo_patch->continue_patching( ls_commit )
      exp = abap_false ).
    lt_files = mo_fixture->get_diffs( ).
    cl_abap_unit_assert=>assert_initial( lt_files ).
    cl_abap_unit_assert=>assert_equals(
      act = mo_fixture->mv_refreshes
      exp = 2 ).
  ENDMETHOD.

  METHOD invalid_commit_keeps_patch.
    DATA ls_handled TYPE zif_abapgit_gui_event_handler=>ty_handling_result.

    " Missing required fields: no push or patch reset may happen
    ls_handled = mo_form->zif_abapgit_gui_event_handler~on_event(
      zcl_abapgit_gui_event=>new( iv_action = 'commit_patch' ) ).
    cl_abap_unit_assert=>assert_equals(
      act = ls_handled-state
      exp = zcl_abapgit_gui=>c_event_state-re_render ).
    cl_abap_unit_assert=>assert_initial( mo_fixture->mv_refreshes ).
    cl_abap_unit_assert=>assert_equals(
      act = mo_form->is_closed( )
      exp = abap_false ).
  ENDMETHOD.

  METHOD reject_continue_without_patch.
    DATA lo_commit TYPE REF TO zcl_abapgit_gui_page_commit.
    DATA lo_page TYPE REF TO zcl_abapgit_gui_page_hoc.
    DATA li_repo TYPE REF TO zif_abapgit_repo_online.
    DATA lo_stage TYPE REF TO zcl_abapgit_stage.
    DATA lx_error TYPE REF TO zcx_abapgit_exception.

    li_repo ?= zcl_abapgit_repo_srv=>get_instance( )->get( '1' ).
    CREATE OBJECT lo_stage.
    lo_page ?= zcl_abapgit_gui_page_commit=>create(
      ii_repo_online = li_repo
      io_stage       = lo_stage
      iv_sci_result  = zif_abapgit_definitions=>c_sci_result-no_run ).
    lo_commit ?= lo_page->get_child( ).
    TRY.
        lo_commit->zif_abapgit_gui_event_handler~on_event(
          zcl_abapgit_gui_event=>new( iv_action = 'commit_patch' ) ).
        cl_abap_unit_assert=>fail( 'A normal commit must not accept the patch continuation action' ).
      CATCH zcx_abapgit_exception INTO lx_error.
        cl_abap_unit_assert=>assert_equals(
          act = lx_error->get_text( )
          exp = 'Commit and Continue is only available on the Diff page' ).
    ENDTRY.
  ENDMETHOD.
ENDCLASS.


CLASS lcl_selection_patch DEFINITION FINAL INHERITING FROM zcl_abapgit_gui_page_patch.
  PUBLIC SECTION.
    DATA mv_fail_read TYPE abap_bool.
    METHODS set_file
      IMPORTING
        iv_filename TYPE string
        iv_local    TYPE xstring OPTIONAL
        iv_remote   TYPE xstring OPTIONAL
        iv_lstate   TYPE zif_abapgit_git_definitions=>ty_item_state OPTIONAL
        iv_rstate   TYPE zif_abapgit_git_definitions=>ty_item_state OPTIONAL.
    METHODS load
      RAISING
        zcx_abapgit_exception.
    METHODS get_line_id
      IMPORTING
        iv_filename  TYPE string
        iv_line      TYPE string
      RETURNING
        VALUE(rv_id) TYPE string.
    METHODS get_file
      IMPORTING
        iv_filename    TYPE string
      RETURNING
        VALUE(rs_file) TYPE zif_abapgit_gui_diff=>ty_file_diff.
  PROTECTED SECTION.
    METHODS get_files_and_status REDEFINITION.
    METHODS refresh_full REDEFINITION.
    METHODS refresh_local REDEFINITION.
  PRIVATE SECTION.
    DATA mt_local TYPE zif_abapgit_definitions=>ty_files_item_tt.
    DATA mt_remote TYPE zif_abapgit_git_definitions=>ty_files_tt.
    DATA mt_status TYPE zif_abapgit_definitions=>ty_results_tt.
ENDCLASS.

CLASS lcl_selection_patch IMPLEMENTATION.

  METHOD set_file.

    DATA ls_local LIKE LINE OF mt_local.
    DATA ls_remote LIKE LINE OF mt_remote.
    DATA ls_status LIKE LINE OF mt_status.

    DELETE mt_local WHERE file-filename = iv_filename.
    DELETE mt_remote WHERE filename = iv_filename.
    DELETE mt_status WHERE filename = iv_filename.

    IF iv_local IS SUPPLIED.
      ls_local-file-path = '/'.
      ls_local-file-filename = iv_filename.
      ls_local-file-data = iv_local.
      APPEND ls_local TO mt_local.
    ENDIF.

    IF iv_remote IS SUPPLIED.
      ls_remote-path = '/'.
      ls_remote-filename = iv_filename.
      ls_remote-data = iv_remote.
      INSERT ls_remote INTO TABLE mt_remote.
    ENDIF.

    ls_status-path = '/'.
    ls_status-filename = iv_filename.
    ls_status-lstate = iv_lstate.
    ls_status-rstate = iv_rstate.
    APPEND ls_status TO mt_status.

  ENDMETHOD.

  METHOD load.
    calculate_diff( ).
  ENDMETHOD.

  METHOD get_file.
    READ TABLE mt_diff_files INTO rs_file WITH KEY filename = iv_filename.
    cl_abap_unit_assert=>assert_subrc( ).
  ENDMETHOD.

  METHOD get_line_id.

    DATA ls_file TYPE zif_abapgit_gui_diff=>ty_file_diff.
    DATA lt_diff TYPE zif_abapgit_definitions=>ty_diffs_tt.
    DATA ls_diff LIKE LINE OF lt_diff.

    ls_file = get_file( iv_filename ).
    lt_diff = ls_file-o_diff->get( ).
    LOOP AT lt_diff INTO ls_diff WHERE new = iv_line OR old = iv_line.
      rv_id = |patch_line_{ ls_file-id }_1_{ sy-tabix }|.
      RETURN.
    ENDLOOP.
    cl_abap_unit_assert=>fail( |Line { iv_line } not found| ).

  ENDMETHOD.

  METHOD get_files_and_status.
    IF mv_fail_read = abap_true.
      zcx_abapgit_exception=>raise( 'Test read failure' ).
    ENDIF.
    et_local = mt_local.
    et_remote = mt_remote.
    et_status = mt_status.
  ENDMETHOD.

  METHOD refresh_full.
    RETURN.
  ENDMETHOD.

  METHOD refresh_local.
    RETURN.
  ENDMETHOD.

ENDCLASS.

CLASS lcl_inspector DEFINITION FINAL.
  PUBLIC SECTION.
    INTERFACES zif_abapgit_code_inspector.
    DATA mv_runs TYPE i.
    DATA mv_fail TYPE abap_bool.
    DATA mv_kind TYPE zif_abapgit_code_inspector=>ty_result-kind.
ENDCLASS.

CLASS lcl_inspector IMPLEMENTATION.
  METHOD zif_abapgit_code_inspector~run.
    DATA ls_result LIKE LINE OF rt_list.
    mv_runs = mv_runs + 1.
    IF mv_fail = abap_true.
      zcx_abapgit_exception=>raise( 'Test inspection failure' ).
    ENDIF.
    IF mv_kind IS NOT INITIAL.
      ls_result-kind = mv_kind.
      APPEND ls_result TO rt_list.
    ENDIF.
  ENDMETHOD.
  METHOD zif_abapgit_code_inspector~get_summary.
  ENDMETHOD.
  METHOD zif_abapgit_code_inspector~is_successful.
  ENDMETHOD.
  METHOD zif_abapgit_code_inspector~validate_check_variant.
  ENDMETHOD.
  METHOD zif_abapgit_code_inspector~list_global_variants.
  ENDMETHOD.
ENDCLASS.

CLASS ltcl_selection DEFINITION FINAL FOR TESTING
  DURATION SHORT
  RISK LEVEL HARMLESS.
  PRIVATE SECTION.
    DATA mi_previous_srv TYPE REF TO zif_abapgit_repo_srv.
    DATA mi_previous_user TYPE REF TO zif_abapgit_persist_user.
    DATA mi_previous_settings TYPE REF TO zif_abapgit_persist_settings.
    DATA mo_fixture TYPE REF TO lcl_selection_patch.
    DATA mo_patch TYPE REF TO zcl_abapgit_gui_page_patch.
    DATA mo_repo TYPE REF TO lcl_continue_repo.
    DATA mo_inspector TYPE REF TO lcl_inspector.
    DATA mo_settings TYPE REF TO lcl_continue_settings.
    DATA mo_user TYPE REF TO lcl_continue_user.
    METHODS setup RAISING cx_static_check.
    METHODS teardown.
    METHODS form_layout_from_settings FOR TESTING RAISING cx_static_check.
    METHODS switch_form_layout FOR TESTING RAISING cx_static_check.
    METHODS switch_form_layout_not_saved FOR TESTING RAISING cx_static_check.
    METHODS inspection_passed FOR TESTING RAISING cx_static_check.
    METHODS inspection_with_findings FOR TESTING RAISING cx_static_check.
    METHODS inspection_blocks_commit FOR TESTING RAISING cx_static_check.
    METHODS inspection_fails FOR TESTING RAISING cx_static_check.
    METHODS inspection_after_refresh FOR TESTING RAISING cx_static_check.
    METHODS inspection_other_variant FOR TESTING RAISING cx_static_check.
    METHODS inspection_rerun_after_change FOR TESTING RAISING cx_static_check.
    METHODS inspection_rerun_fails FOR TESTING RAISING cx_static_check.
    METHODS no_inspection_without_ticks FOR TESTING RAISING cx_static_check.
    METHODS commit_only_on_branch FOR TESTING RAISING cx_static_check.
    METHODS binary_file FOR TESTING RAISING cx_static_check.
    METHODS binary_file_deleted FOR TESTING RAISING cx_static_check.
    METHODS binary_file_kept_or_dropped FOR TESTING RAISING cx_static_check.
    METHODS whole_file_is_refused FOR TESTING RAISING cx_static_check.
    METHODS changed_in_remote_too FOR TESTING RAISING cx_static_check.
    METHODS only_latest_ticks_are_staged FOR TESTING RAISING cx_static_check.
    METHODS nothing_ticked FOR TESTING RAISING cx_static_check.
    METHODS all_ticked_stages_local_file FOR TESTING RAISING cx_static_check.
    METHODS part_ticked_keeps_other_lines FOR TESTING RAISING cx_static_check.
    METHODS deleted_file FOR TESTING RAISING cx_static_check.
    METHODS added_file FOR TESTING RAISING cx_static_check.
    METHODS similar_filenames FOR TESTING RAISING cx_static_check.
    METHODS remote_only_is_refused FOR TESTING RAISING cx_static_check.
    METHODS remote_only_has_no_checkbox FOR TESTING RAISING cx_static_check.
    METHODS empty_file FOR TESTING RAISING cx_static_check.
    METHODS view_option_keeps_ticks FOR TESTING RAISING cx_static_check.
    METHODS ignore_option_is_review_only FOR TESTING RAISING cx_static_check.
    METHODS refresh_drops_changed_line FOR TESTING RAISING cx_static_check.
    METHODS failed_refresh_keeps_ticks FOR TESTING RAISING cx_static_check.
    METHODS failed_diff_keeps_ticks FOR TESTING RAISING cx_static_check.
    METHODS failed_toggle_is_review_only FOR TESTING RAISING cx_static_check.
    METHODS becomes_binary FOR TESTING RAISING cx_static_check.
    METHODS becomes_deleted FOR TESTING RAISING cx_static_check.
    METHODS becomes_remote_only FOR TESTING RAISING cx_static_check.
    METHODS utf8
      IMPORTING
        iv_text        TYPE string
      RETURNING
        VALUE(rv_data) TYPE xstring
      RAISING
        zcx_abapgit_exception.
    METHODS send
      IMPORTING
        iv_action         TYPE string
        iv_selected       TYPE string OPTIONAL
      RETURNING
        VALUE(rs_handled) TYPE zif_abapgit_gui_event_handler=>ty_handling_result
      RAISING
        zcx_abapgit_exception.
    METHODS select_and_commit
      RETURNING
        VALUE(rs_handled) TYPE zif_abapgit_gui_event_handler=>ty_handling_result
      RAISING
        zcx_abapgit_exception.
    METHODS press
      IMPORTING
        ii_page           TYPE REF TO zif_abapgit_gui_renderable
        iv_action         TYPE string
      RETURNING
        VALUE(rs_handled) TYPE zif_abapgit_gui_event_handler=>ty_handling_result
      RAISING
        zcx_abapgit_exception.
    METHODS get_page_class
      IMPORTING
        ii_page        TYPE REF TO zif_abapgit_gui_renderable
      RETURNING
        VALUE(rv_name) TYPE string.
    METHODS get_stage
      RETURNING
        VALUE(rt_stage) TYPE zif_abapgit_definitions=>ty_stage_tt
      RAISING
        zcx_abapgit_exception.
    METHODS has_file_checkbox
      IMPORTING
        iv_filename   TYPE string
      RETURNING
        VALUE(rv_yes) TYPE abap_bool.
    METHODS assert_nothing_selected.
ENDCLASS.

CLASS ltcl_selection IMPLEMENTATION.

  METHOD setup.

    DATA lo_srv TYPE REF TO lcl_continue_repo_srv.
    DATA ls_repo TYPE zif_abapgit_persistence=>ty_repo.
    DATA ls_file TYPE zif_abapgit_git_definitions=>ty_file.

    mi_previous_srv = zcl_abapgit_repo_srv=>get_instance( ).
    mi_previous_user = zcl_abapgit_persist_factory=>get_user( ).
    mi_previous_settings = zcl_abapgit_persist_factory=>get_settings( ).
    CREATE OBJECT mo_settings.
    zcl_abapgit_persist_injector=>set_settings( mo_settings ).
    CREATE OBJECT mo_user.
    zcl_abapgit_persist_injector=>set_current_user( mo_user ).
    CREATE OBJECT lo_srv.
    ls_repo-key = '1'.
    ls_repo-url = 'https://github.com/abapGit/abapGit.git'.
    ls_repo-branch_name = 'refs/heads/main'.
    ls_repo-package = '$TMP'.
    ls_repo-dot_abapgit = zcl_abapgit_dot_abapgit=>build_default( )->get_data( ).
    ls_repo-dot_abapgit-folder_logic = zif_abapgit_dot_abapgit=>c_folder_logic-full.
    CREATE OBJECT lo_srv->mi_repo TYPE lcl_continue_repo
      EXPORTING
        is_data = ls_repo.
    mo_repo ?= lo_srv->mi_repo.
    zcl_abapgit_repo_srv=>inject_instance( lo_srv ).
    CREATE OBJECT mo_inspector.
    zcl_abapgit_code_inspector=>set_code_inspector(
      iv_package        = ls_repo-package
      ii_code_inspector = mo_inspector ).

    " In SAP, the constructor uses the files of lcl_continue_repo, load( ) replaces them
    ls_file-path = '/'.
    ls_file-filename = 'test.abap'.
    CREATE OBJECT mo_fixture TYPE lcl_selection_patch
      EXPORTING
        iv_key  = ls_repo-key
        is_file = ls_file.
    mo_patch = mo_fixture.

    mo_fixture->set_file(
      iv_filename = 'a.abap'
      iv_local    = utf8( |one new\nsame\ntwo new| )
      iv_remote   = utf8( |one old\nsame\ntwo old\n| )
      iv_lstate   = zif_abapgit_definitions=>c_state-modified ).
    mo_fixture->set_file(
      iv_filename = 'b.abap'
      iv_local    = utf8( |b new\n| )
      iv_remote   = utf8( |b old\n| )
      iv_lstate   = zif_abapgit_definitions=>c_state-modified ).
    mo_fixture->load( ).

  ENDMETHOD.

  METHOD teardown.
    DATA li_inspector TYPE REF TO zif_abapgit_code_inspector.
    zcl_abapgit_code_inspector=>set_code_inspector(
      iv_package        = '$TMP'
      ii_code_inspector = li_inspector ).
    zcl_abapgit_repo_srv=>inject_instance( mi_previous_srv ).
    zcl_abapgit_persist_injector=>set_current_user( mi_previous_user ).
    zcl_abapgit_persist_injector=>set_settings( mi_previous_settings ).
  ENDMETHOD.

  METHOD utf8.
    rv_data = zcl_abapgit_convert=>string_to_xstring_utf8( iv_text ).
  ENDMETHOD.

  METHOD send.

    DATA lt_postdata TYPE zif_abapgit_html_viewer=>ty_post_data.
    DATA lv_postdata LIKE LINE OF lt_postdata.

    lv_postdata = |selected={ iv_selected }|.
    APPEND lv_postdata TO lt_postdata.
    rs_handled = mo_patch->zif_abapgit_gui_event_handler~on_event( zcl_abapgit_gui_event=>new(
      iv_action   = iv_action
      it_postdata = lt_postdata ) ).

  ENDMETHOD.

  METHOD select_and_commit.

    rs_handled = send( iv_action   = 'patch_commit'
                       iv_selected = mo_fixture->get_line_id( iv_filename = 'b.abap'
                                                              iv_line     = 'b new' ) ).

  ENDMETHOD.

  METHOD press.

    DATA lo_page TYPE REF TO zcl_abapgit_gui_page_hoc.
    DATA li_handler TYPE REF TO zif_abapgit_gui_event_handler.

    lo_page ?= ii_page.
    li_handler ?= lo_page->get_child( ).
    rs_handled = li_handler->on_event( zcl_abapgit_gui_event=>new( iv_action = iv_action ) ).

  ENDMETHOD.

  METHOD get_page_class.

    DATA lo_page TYPE REF TO zcl_abapgit_gui_page_hoc.

    lo_page ?= ii_page.
    rv_name = cl_abap_classdescr=>describe_by_object_ref( lo_page->get_child( ) )->get_relative_name( ).

  ENDMETHOD.

  METHOD form_layout_from_settings.

    DATA lo_settings TYPE REF TO zcl_abapgit_settings.

    CREATE OBJECT lo_settings.
    " Users who have not saved the setting yet
    cl_abap_unit_assert=>assert_equals(
      act = lo_settings->get_commit_form( )
      exp = zcl_abapgit_settings=>c_commit_form-overlay ).
    cl_abap_unit_assert=>assert_equals(
      act = mo_patch->is_form_side_by_side( )
      exp = abap_false ).

    lo_settings->set_commit_form( zcl_abapgit_settings=>c_commit_form-side_by_side ).
    mo_settings->mo_settings = lo_settings.
    cl_abap_unit_assert=>assert_equals(
      act = mo_patch->is_form_side_by_side( )
      exp = abap_true ).

  ENDMETHOD.

  METHOD switch_form_layout.

    DATA li_form TYPE REF TO zif_abapgit_gui_event_handler.
    DATA ls_handled TYPE zif_abapgit_gui_event_handler=>ty_handling_result.
    DATA lo_form TYPE REF TO zcl_abapgit_gui_page_commit.

    CREATE OBJECT mo_settings->mo_settings.
    mo_settings->mo_settings->set_defaults( ).
    select_and_commit( ).
    lo_form = mo_patch->mo_commit_form.
    li_form = lo_form.
    ls_handled = li_form->on_event( zcl_abapgit_gui_event=>new( iv_action = 'switch_commit_layout' ) ).

    cl_abap_unit_assert=>assert_equals(
      act = ls_handled-state
      exp = zcl_abapgit_gui=>c_event_state-re_render ).
    cl_abap_unit_assert=>assert_equals(
      act = lo_form->is_closed( )
      exp = abap_false ).
    cl_abap_unit_assert=>assert_equals(
      act = mo_patch->is_form_side_by_side( )
      exp = abap_true ).
    " Saved for the next time, the other personal settings are kept
    cl_abap_unit_assert=>assert_equals(
      act = mo_user->ms_settings-commit_form
      exp = zcl_abapgit_settings=>c_commit_form-side_by_side ).
    cl_abap_unit_assert=>assert_equals(
      act = mo_user->ms_settings-max_lines
      exp = 500 ).

    li_form->on_event( zcl_abapgit_gui_event=>new( iv_action = 'switch_commit_layout' ) ).
    cl_abap_unit_assert=>assert_equals(
      act = mo_patch->is_form_side_by_side( )
      exp = abap_false ).
    cl_abap_unit_assert=>assert_equals(
      act = mo_user->ms_settings-commit_form
      exp = zcl_abapgit_settings=>c_commit_form-overlay ).

  ENDMETHOD.

  METHOD switch_form_layout_not_saved.

    CREATE OBJECT mo_settings->mo_settings.
    mo_settings->mo_settings->set_defaults( ).
    mo_user->mv_fail_save = abap_true.
    TRY.
        mo_patch->switch_form_layout( ).
        cl_abap_unit_assert=>fail( ).
      CATCH zcx_abapgit_exception ##NO_HANDLER.
    ENDTRY.
    " Shown as before, like after a restart
    cl_abap_unit_assert=>assert_equals(
      act = mo_patch->is_form_side_by_side( )
      exp = abap_false ).

  ENDMETHOD.

  METHOD inspection_passed.

    DATA ls_handled TYPE zif_abapgit_gui_event_handler=>ty_handling_result.

    mo_repo->set_inspection( 'VARIANT' ).
    ls_handled = select_and_commit( ).
    cl_abap_unit_assert=>assert_equals(
      act = ls_handled-state
      exp = zcl_abapgit_gui=>c_event_state-re_render ).
    cl_abap_unit_assert=>assert_bound( mo_patch->mo_commit_form ).

    " Cancelled and pressed again, the result is still valid
    select_and_commit( ).
    cl_abap_unit_assert=>assert_equals(
      act = mo_inspector->mv_runs
      exp = 1 ).

  ENDMETHOD.

  METHOD inspection_with_findings.

    DATA ls_handled TYPE zif_abapgit_gui_event_handler=>ty_handling_result.
    DATA li_findings TYPE REF TO zif_abapgit_gui_renderable.

    mo_repo->set_inspection( 'VARIANT' ).
    mo_inspector->mv_kind = 'W'.
    ls_handled = select_and_commit( ).
    li_findings = ls_handled-page.
    cl_abap_unit_assert=>assert_equals(
      act = ls_handled-state
      exp = zcl_abapgit_gui=>c_event_state-new_page ).
    cl_abap_unit_assert=>assert_not_bound( mo_patch->mo_commit_form ).

    " Back and pressed again: the same findings
    ls_handled = select_and_commit( ).
    cl_abap_unit_assert=>assert_equals(
      act = ls_handled-page
      exp = li_findings ).

    ls_handled = press( ii_page   = li_findings
                        iv_action = 'commit' ).
    cl_abap_unit_assert=>assert_equals(
      act = ls_handled-state
      exp = zcl_abapgit_gui=>c_event_state-go_back ).
    cl_abap_unit_assert=>assert_bound( mo_patch->mo_commit_form ).
    cl_abap_unit_assert=>assert_equals(
      act = lines( get_stage( ) )
      exp = 1 ).

    " The user has accepted the findings
    ls_handled = select_and_commit( ).
    cl_abap_unit_assert=>assert_not_bound( ls_handled-page ).
    cl_abap_unit_assert=>assert_equals(
      act = mo_inspector->mv_runs
      exp = 1 ).

  ENDMETHOD.

  METHOD inspection_blocks_commit.

    DATA ls_handled TYPE zif_abapgit_gui_event_handler=>ty_handling_result.

    mo_repo->set_inspection( iv_variant      = 'VARIANT'
                             iv_block_commit = abap_true ).
    mo_inspector->mv_kind = 'E'.
    ls_handled = select_and_commit( ).
    ls_handled = press( ii_page   = ls_handled-page
                        iv_action = 'commit' ).
    cl_abap_unit_assert=>assert_equals(
      act = ls_handled-state
      exp = zcl_abapgit_gui=>c_event_state-no_more_act ).
    cl_abap_unit_assert=>assert_not_bound( mo_patch->mo_commit_form ).

  ENDMETHOD.

  METHOD inspection_fails.

    DATA lx_error TYPE REF TO zcx_abapgit_exception.

    mo_repo->set_inspection( 'VARIANT' ).
    mo_inspector->mv_fail = abap_true.
    DO 2 TIMES.
      TRY.
          select_and_commit( ).
          cl_abap_unit_assert=>fail( ).
        CATCH zcx_abapgit_exception INTO lx_error.
          cl_abap_unit_assert=>assert_equals(
            act = lx_error->get_text( )
            exp = 'Test inspection failure' ).
      ENDTRY.
    ENDDO.
    cl_abap_unit_assert=>assert_not_bound( mo_patch->mo_commit_form ).
    cl_abap_unit_assert=>assert_equals(
      act = mo_inspector->mv_runs
      exp = 2 ).

  ENDMETHOD.

  METHOD inspection_after_refresh.

    mo_repo->set_inspection( 'VARIANT' ).
    select_and_commit( ).
    send( 'refresh_local' ).
    select_and_commit( ).
    cl_abap_unit_assert=>assert_equals(
      act = mo_inspector->mv_runs
      exp = 2 ).

  ENDMETHOD.

  METHOD inspection_other_variant.

    mo_repo->set_inspection( 'VARIANT' ).
    select_and_commit( ).
    mo_repo->set_inspection( 'OTHER' ).
    select_and_commit( ).
    cl_abap_unit_assert=>assert_equals(
      act = mo_inspector->mv_runs
      exp = 2 ).

  ENDMETHOD.

  METHOD inspection_rerun_after_change.

    " The user corrects the finding in another session, then inspects again
    DATA ls_handled TYPE zif_abapgit_gui_event_handler=>ty_handling_result.

    mo_repo->set_inspection( 'VARIANT' ).
    mo_inspector->mv_kind = 'E'.
    ls_handled = select_and_commit( ).
    mo_inspector->mv_kind = ''.
    mo_fixture->set_file(
      iv_filename = 'b.abap'
      iv_local    = utf8( |b corrected\n| )
      iv_remote   = utf8( |b old\n| )
      iv_lstate   = zif_abapgit_definitions=>c_state-modified ).
    press( ii_page   = ls_handled-page
           iv_action = 'rerun' ).

    assert_nothing_selected( ).

  ENDMETHOD.

  METHOD inspection_rerun_fails.

    DATA ls_handled TYPE zif_abapgit_gui_event_handler=>ty_handling_result.
    DATA li_findings TYPE REF TO zif_abapgit_gui_renderable.

    mo_repo->set_inspection( 'VARIANT' ).
    mo_inspector->mv_kind = 'W'.
    ls_handled = select_and_commit( ).
    li_findings = ls_handled-page.
    mo_inspector->mv_fail = abap_true.
    TRY.
        press( ii_page   = li_findings
               iv_action = 'rerun' ).
        cl_abap_unit_assert=>fail( ).
      CATCH zcx_abapgit_exception ##NO_HANDLER.
    ENDTRY.

    " The earlier warnings do not count any more
    ls_handled = press( ii_page   = li_findings
                        iv_action = 'commit' ).
    cl_abap_unit_assert=>assert_equals(
      act = ls_handled-state
      exp = zcl_abapgit_gui=>c_event_state-no_more_act ).
    cl_abap_unit_assert=>assert_not_bound( mo_patch->mo_commit_form ).

  ENDMETHOD.

  METHOD no_inspection_without_ticks.

    mo_repo->set_inspection( 'VARIANT' ).
    TRY.
        send( 'patch_commit' ).
        cl_abap_unit_assert=>fail( ).
      CATCH zcx_abapgit_exception ##NO_HANDLER.
    ENDTRY.
    cl_abap_unit_assert=>assert_initial( mo_inspector->mv_runs ).

  ENDMETHOD.

  METHOD commit_only_on_branch.

    cl_abap_unit_assert=>assert_equals(
      act = get_page_class( zcl_abapgit_gui_page_diff=>create( '1' ) )
      exp = 'ZCL_ABAPGIT_GUI_PAGE_PATCH' ).

    mo_repo->set_branch( 'refs/tags/v1.0.0' ).
    cl_abap_unit_assert=>assert_equals(
      act = get_page_class( zcl_abapgit_gui_page_diff=>create( '1' ) )
      exp = 'ZCL_ABAPGIT_GUI_PAGE_DIFF' ).

  ENDMETHOD.

  METHOD binary_file.

    DATA lt_stage TYPE zif_abapgit_definitions=>ty_stage_tt.
    DATA ls_stage LIKE LINE OF lt_stage.
    DATA ls_file TYPE zif_abapgit_gui_diff=>ty_file_diff.

    mo_fixture->set_file(
      iv_filename = 'b.bin'
      iv_local    = '0001020304'
      iv_remote   = '0001020305'
      iv_lstate   = zif_abapgit_definitions=>c_state-modified ).
    mo_fixture->load( ).
    ls_file = mo_fixture->get_file( 'b.bin' ).
    send( iv_action   = 'patch_commit'
          iv_selected = |patch_whole_{ ls_file-id }| ).

    lt_stage = get_stage( ).
    cl_abap_unit_assert=>assert_equals(
      act = lines( lt_stage )
      exp = 1 ).
    READ TABLE lt_stage INTO ls_stage INDEX 1.
    cl_abap_unit_assert=>assert_equals(
      act = ls_stage-method
      exp = zif_abapgit_definitions=>c_method-add ).
    cl_abap_unit_assert=>assert_equals(
      act = ls_stage-file-data
      exp = ls_file-local_data ).

    " Not ticked any more
    TRY.
        send( 'patch_commit' ).
        cl_abap_unit_assert=>fail( ).
      CATCH zcx_abapgit_exception ##NO_HANDLER.
    ENDTRY.

  ENDMETHOD.

  METHOD binary_file_deleted.

    DATA lt_stage TYPE zif_abapgit_definitions=>ty_stage_tt.
    DATA ls_stage LIKE LINE OF lt_stage.
    DATA ls_file TYPE zif_abapgit_gui_diff=>ty_file_diff.

    mo_fixture->set_file(
      iv_filename = 'b.bin'
      iv_remote   = '0001020305'
      iv_lstate   = zif_abapgit_definitions=>c_state-deleted ).
    mo_fixture->load( ).
    ls_file = mo_fixture->get_file( 'b.bin' ).
    send( iv_action   = 'patch_commit'
          iv_selected = |patch_whole_{ ls_file-id }| ).

    lt_stage = get_stage( ).
    READ TABLE lt_stage INTO ls_stage INDEX 1.
    cl_abap_unit_assert=>assert_subrc( ).
    cl_abap_unit_assert=>assert_equals(
      act = ls_stage-method
      exp = zif_abapgit_definitions=>c_method-rm ).

  ENDMETHOD.

  METHOD binary_file_kept_or_dropped.

    DATA ls_file TYPE zif_abapgit_gui_diff=>ty_file_diff.
    DATA lv_selected TYPE string.

    mo_fixture->set_file(
      iv_filename = 'b.bin'
      iv_local    = '0001020304'
      iv_remote   = '0001020305'
      iv_lstate   = zif_abapgit_definitions=>c_state-modified ).
    mo_fixture->load( ).
    ls_file = mo_fixture->get_file( 'b.bin' ).
    lv_selected = |patch_whole_{ ls_file-id }|.
    send( iv_action   = 'toggle_hidden_chars'
          iv_selected = lv_selected ).
    cl_abap_unit_assert=>assert_equals(
      act = lines( get_stage( ) )
      exp = 1 ).

    " Without checkboxes in between
    send( iv_action   = 'toggle_ignore_case'
          iv_selected = lv_selected ).
    send( 'toggle_ignore_case' ).
    cl_abap_unit_assert=>assert_equals(
      act = lines( get_stage( ) )
      exp = 1 ).

    mo_fixture->set_file(
      iv_filename = 'b.bin'
      iv_local    = '0001020306'
      iv_remote   = '0001020305'
      iv_lstate   = zif_abapgit_definitions=>c_state-modified ).
    send( iv_action   = 'refresh_local'
          iv_selected = lv_selected ).
    assert_nothing_selected( ).

  ENDMETHOD.

  METHOD whole_file_is_refused.

    DATA ls_file TYPE zif_abapgit_gui_diff=>ty_file_diff.
    DATA lt_filenames TYPE string_table.
    DATA lv_filename LIKE LINE OF lt_filenames.

    " Changed only in the remote, or with lines to select
    mo_fixture->set_file(
      iv_filename = 'b.bin'
      iv_local    = '0001020304'
      iv_remote   = '0001020305'
      iv_rstate   = zif_abapgit_definitions=>c_state-modified ).
    mo_fixture->load( ).
    APPEND 'b.bin' TO lt_filenames.
    APPEND 'b.abap' TO lt_filenames.

    LOOP AT lt_filenames INTO lv_filename.
      ls_file = mo_fixture->get_file( lv_filename ).
      TRY.
          send( iv_action   = 'patch_commit'
                iv_selected = |patch_whole_{ ls_file-id }| ).
          cl_abap_unit_assert=>fail( lv_filename ).
        CATCH zcx_abapgit_exception ##NO_HANDLER.
      ENDTRY.
    ENDLOOP.

  ENDMETHOD.

  METHOD changed_in_remote_too.

    " The commit form warns based on this state
    DATA lt_stage TYPE zif_abapgit_definitions=>ty_stage_tt.
    DATA ls_stage LIKE LINE OF lt_stage.

    mo_fixture->set_file(
      iv_filename = 'b.abap'
      iv_local    = utf8( |b new\n| )
      iv_remote   = utf8( |b other\n| )
      iv_lstate   = zif_abapgit_definitions=>c_state-modified
      iv_rstate   = zif_abapgit_definitions=>c_state-modified ).
    mo_fixture->load( ).
    select_and_commit( ).

    lt_stage = get_stage( ).
    READ TABLE lt_stage INTO ls_stage INDEX 1.
    cl_abap_unit_assert=>assert_subrc( ).
    cl_abap_unit_assert=>assert_equals(
      act = ls_stage-status-rstate
      exp = zif_abapgit_definitions=>c_state-modified ).

  ENDMETHOD.

  METHOD get_stage.

    DATA lo_stage TYPE REF TO zcl_abapgit_stage.

    lo_stage = mo_patch->build_stage( ).
    rt_stage = lo_stage->get_all( ).

  ENDMETHOD.

  METHOD has_file_checkbox.

    DATA li_html TYPE REF TO zif_abapgit_html.
    DATA lv_html TYPE string.

    CREATE OBJECT li_html TYPE zcl_abapgit_html.
    mo_patch->render_patch_head(
      ii_html = li_html
      is_diff = mo_fixture->get_file( iv_filename ) ).
    lv_html = li_html->render( ).
    rv_yes = boolc( lv_html CS '<input' ).

  ENDMETHOD.

  METHOD assert_nothing_selected.

    DATA lx_error TYPE REF TO zcx_abapgit_exception.

    TRY.
        mo_patch->build_stage( ).
        cl_abap_unit_assert=>fail( ).
      CATCH zcx_abapgit_exception INTO lx_error.
        cl_abap_unit_assert=>assert_equals(
          act = lx_error->get_text( )
          exp = 'Nothing selected' ).
    ENDTRY.

  ENDMETHOD.

  METHOD only_latest_ticks_are_staged.

    DATA lt_stage TYPE zif_abapgit_definitions=>ty_stage_tt.
    DATA ls_stage LIKE LINE OF lt_stage.

    send( iv_action   = 'patch_commit'
          iv_selected = mo_fixture->get_line_id( iv_filename = 'a.abap'
                                                 iv_line     = 'one new' ) ).
    " Back from the commit page: a deselected, b selected
    send( iv_action   = 'patch_commit'
          iv_selected = mo_fixture->get_line_id( iv_filename = 'b.abap'
                                                 iv_line     = 'b new' ) ).

    lt_stage = get_stage( ).
    cl_abap_unit_assert=>assert_equals(
      act = lines( lt_stage )
      exp = 1 ).
    READ TABLE lt_stage INTO ls_stage INDEX 1.
    cl_abap_unit_assert=>assert_equals(
      act = ls_stage-file-filename
      exp = 'b.abap' ).

  ENDMETHOD.

  METHOD nothing_ticked.

    DATA lx_error TYPE REF TO zcx_abapgit_exception.

    TRY.
        send( 'patch_commit' ).
        cl_abap_unit_assert=>fail( ).
      CATCH zcx_abapgit_exception INTO lx_error.
        cl_abap_unit_assert=>assert_equals(
          act = lx_error->get_text( )
          exp = 'Nothing selected' ).
    ENDTRY.

  ENDMETHOD.

  METHOD all_ticked_stages_local_file.

    DATA lt_stage TYPE zif_abapgit_definitions=>ty_stage_tt.
    DATA ls_stage LIKE LINE OF lt_stage.
    DATA lv_one TYPE string.
    DATA lv_two TYPE string.

    lv_one = mo_fixture->get_line_id( iv_filename = 'a.abap'
                                      iv_line     = 'one new' ).
    lv_two = mo_fixture->get_line_id( iv_filename = 'a.abap'
                                      iv_line     = |two old| ).
    send( iv_action   = 'patch_commit'
          iv_selected = |{ lv_one },{ lv_two }| ).

    lt_stage = get_stage( ).
    READ TABLE lt_stage INTO ls_stage INDEX 1.
    cl_abap_unit_assert=>assert_subrc( ).
    cl_abap_unit_assert=>assert_equals(
      act = ls_stage-file-data
      exp = utf8( |one new\nsame\ntwo new| ) ).

  ENDMETHOD.

  METHOD part_ticked_keeps_other_lines.

    DATA lt_stage TYPE zif_abapgit_definitions=>ty_stage_tt.
    DATA ls_stage LIKE LINE OF lt_stage.

    send( iv_action   = 'patch_commit'
          iv_selected = mo_fixture->get_line_id( iv_filename = 'a.abap'
                                                 iv_line     = 'one new' ) ).

    lt_stage = get_stage( ).
    READ TABLE lt_stage INTO ls_stage INDEX 1.
    cl_abap_unit_assert=>assert_subrc( ).
    cl_abap_unit_assert=>assert_equals(
      act = ls_stage-file-data
      exp = utf8( |one new\nsame\ntwo old\n| ) ).

  ENDMETHOD.

  METHOD deleted_file.

    DATA lt_stage TYPE zif_abapgit_definitions=>ty_stage_tt.
    DATA ls_stage LIKE LINE OF lt_stage.

    mo_fixture->set_file(
      iv_filename = 'b.abap'
      iv_remote   = utf8( |b old\n| )
      iv_lstate   = zif_abapgit_definitions=>c_state-deleted ).
    mo_fixture->load( ).
    send( iv_action   = 'patch_commit'
          iv_selected = mo_fixture->get_line_id( iv_filename = 'b.abap'
                                                 iv_line     = 'b old' ) ).

    lt_stage = get_stage( ).
    READ TABLE lt_stage INTO ls_stage INDEX 1.
    cl_abap_unit_assert=>assert_subrc( ).
    cl_abap_unit_assert=>assert_equals(
      act = ls_stage-method
      exp = zif_abapgit_definitions=>c_method-rm ).

  ENDMETHOD.

  METHOD added_file.

    DATA lt_stage TYPE zif_abapgit_definitions=>ty_stage_tt.
    DATA ls_stage LIKE LINE OF lt_stage.

    mo_fixture->set_file(
      iv_filename = 'b.abap'
      iv_local    = utf8( |b new| )
      iv_lstate   = zif_abapgit_definitions=>c_state-added ).
    mo_fixture->load( ).
    send( iv_action   = 'patch_commit'
          iv_selected = mo_fixture->get_line_id( iv_filename = 'b.abap'
                                                 iv_line     = 'b new' ) ).

    lt_stage = get_stage( ).
    READ TABLE lt_stage INTO ls_stage INDEX 1.
    cl_abap_unit_assert=>assert_subrc( ).
    cl_abap_unit_assert=>assert_equals(
      act = ls_stage-status-lstate
      exp = zif_abapgit_definitions=>c_state-added ).
    cl_abap_unit_assert=>assert_equals(
      act = ls_stage-file-data
      exp = utf8( |b new| ) ).

  ENDMETHOD.

  METHOD similar_filenames.

    DATA lt_stage TYPE zif_abapgit_definitions=>ty_stage_tt.
    DATA ls_stage LIKE LINE OF lt_stage.

    mo_fixture->set_file(
      iv_filename = 'x.y.abap'
      iv_local    = utf8( |x new\n| )
      iv_remote   = utf8( |x old\n| )
      iv_lstate   = zif_abapgit_definitions=>c_state-modified ).
    mo_fixture->set_file(
      iv_filename = 'x_y.abap'
      iv_local    = utf8( |x new\n| )
      iv_remote   = utf8( |x old\n| )
      iv_lstate   = zif_abapgit_definitions=>c_state-modified ).
    mo_fixture->load( ).
    send( iv_action   = 'patch_commit'
          iv_selected = mo_fixture->get_line_id( iv_filename = 'x_y.abap'
                                                 iv_line     = 'x new' ) ).

    lt_stage = get_stage( ).
    cl_abap_unit_assert=>assert_equals(
      act = lines( lt_stage )
      exp = 1 ).
    READ TABLE lt_stage INTO ls_stage INDEX 1.
    cl_abap_unit_assert=>assert_equals(
      act = ls_stage-file-filename
      exp = 'x_y.abap' ).

  ENDMETHOD.

  METHOD remote_only_is_refused.

    DATA lx_error TYPE REF TO zcx_abapgit_exception.

    mo_fixture->set_file(
      iv_filename = 'b.abap'
      iv_local    = utf8( |b old\n| )
      iv_remote   = utf8( |b new\n| )
      iv_rstate   = zif_abapgit_definitions=>c_state-modified ).
    mo_fixture->load( ).

    TRY.
        send( iv_action   = 'patch_commit'
              iv_selected = mo_fixture->get_line_id( iv_filename = 'b.abap'
                                                     iv_line     = 'b new' ) ).
        cl_abap_unit_assert=>fail( ).
      CATCH zcx_abapgit_exception INTO lx_error.
        cl_abap_unit_assert=>assert_equals(
          act = lx_error->get_text( )
          exp = 'Changes in b.abap cannot be selected' ).
    ENDTRY.

  ENDMETHOD.

  METHOD remote_only_has_no_checkbox.

    mo_fixture->set_file(
      iv_filename = 'b.abap'
      iv_local    = utf8( |b old\n| )
      iv_remote   = utf8( |b new\n| )
      iv_rstate   = zif_abapgit_definitions=>c_state-modified ).
    mo_fixture->load( ).

    cl_abap_unit_assert=>assert_equals(
      act = has_file_checkbox( 'a.abap' )
      exp = abap_true ).
    cl_abap_unit_assert=>assert_equals(
      act = has_file_checkbox( 'b.abap' )
      exp = abap_false ).

  ENDMETHOD.

  METHOD empty_file.

    DATA lt_stage TYPE zif_abapgit_definitions=>ty_stage_tt.
    DATA ls_stage LIKE LINE OF lt_stage.
    DATA ls_file TYPE zif_abapgit_gui_diff=>ty_file_diff.

    mo_fixture->set_file(
      iv_filename = 'b.abap'
      iv_local    = utf8( `` )
      iv_lstate   = zif_abapgit_definitions=>c_state-added ).
    mo_fixture->load( ).

    cl_abap_unit_assert=>assert_equals(
      act = has_file_checkbox( 'b.abap' )
      exp = abap_true ).

    ls_file = mo_fixture->get_file( 'b.abap' ).
    send( iv_action   = 'patch_commit'
          iv_selected = |patch_whole_{ ls_file-id }| ).
    lt_stage = get_stage( ).
    READ TABLE lt_stage INTO ls_stage INDEX 1.
    cl_abap_unit_assert=>assert_subrc( ).
    cl_abap_unit_assert=>assert_equals(
      act = ls_stage-method
      exp = zif_abapgit_definitions=>c_method-add ).
    cl_abap_unit_assert=>assert_initial( ls_stage-file-data ).

  ENDMETHOD.

  METHOD view_option_keeps_ticks.

    " Ticked right before the view option, not sent earlier
    send( iv_action   = 'toggle_hidden_chars'
          iv_selected = mo_fixture->get_line_id( iv_filename = 'b.abap'
                                                 iv_line     = 'b new' ) ).

    cl_abap_unit_assert=>assert_equals(
      act = lines( get_stage( ) )
      exp = 1 ).

  ENDMETHOD.

  METHOD ignore_option_is_review_only.

    DATA lx_error TYPE REF TO zcx_abapgit_exception.

    send( iv_action   = 'toggle_ignore_case'
          iv_selected = mo_fixture->get_line_id( iv_filename = 'b.abap'
                                                 iv_line     = 'b new' ) ).

    cl_abap_unit_assert=>assert_equals(
      act = has_file_checkbox( 'b.abap' )
      exp = abap_false ).
    TRY.
        send( 'patch_commit' ).
        cl_abap_unit_assert=>fail( ).
      CATCH zcx_abapgit_exception INTO lx_error.
        cl_abap_unit_assert=>assert_equals(
          act = lx_error->get_text( )
          exp = 'Switch off the "Ignore" options in the View menu to commit changes' ).
    ENDTRY.

    " A second option and a refresh do not lose the selection either
    send( 'toggle_ignore_comments' ).
    send( 'refresh_local' ).
    send( 'toggle_ignore_comments' ).
    send( 'toggle_ignore_case' ).

    cl_abap_unit_assert=>assert_equals(
      act = lines( get_stage( ) )
      exp = 1 ).

  ENDMETHOD.

  METHOD refresh_drops_changed_line.

    DATA lv_selected TYPE string.

    lv_selected = mo_fixture->get_line_id( iv_filename = 'b.abap'
                                           iv_line     = 'b new' ).
    mo_fixture->set_file(
      iv_filename = 'b.abap'
      iv_local    = utf8( |b newer\n| )
      iv_remote   = utf8( |b old\n| )
      iv_lstate   = zif_abapgit_definitions=>c_state-modified ).
    send( iv_action   = 'refresh_local'
          iv_selected = lv_selected ).

    assert_nothing_selected( ).

  ENDMETHOD.

  METHOD becomes_deleted.

    " The user selected to empty the file, not to delete it. The lines are the same
    DATA lv_selected TYPE string.

    mo_fixture->set_file(
      iv_filename = 'b.abap'
      iv_local    = utf8( `` )
      iv_remote   = utf8( |b old\n| )
      iv_lstate   = zif_abapgit_definitions=>c_state-modified ).
    mo_fixture->load( ).
    lv_selected = mo_fixture->get_line_id( iv_filename = 'b.abap'
                                           iv_line     = 'b old' ).
    mo_fixture->set_file(
      iv_filename = 'b.abap'
      iv_remote   = utf8( |b old\n| )
      iv_lstate   = zif_abapgit_definitions=>c_state-deleted ).
    send( iv_action   = 'refresh_local'
          iv_selected = lv_selected ).

    assert_nothing_selected( ).

  ENDMETHOD.

  METHOD failed_refresh_keeps_ticks.

    mo_fixture->mv_fail_read = abap_true.
    TRY.
        send( iv_action   = 'refresh_all'
              iv_selected = mo_fixture->get_line_id( iv_filename = 'b.abap'
                                                     iv_line     = 'b new' ) ).
        cl_abap_unit_assert=>fail( ).
      CATCH zcx_abapgit_exception ##NO_HANDLER.
    ENDTRY.

    cl_abap_unit_assert=>assert_equals(
      act = lines( get_stage( ) )
      exp = 1 ).

  ENDMETHOD.

  METHOD failed_diff_keeps_ticks.

    " Fails while the diffs are built, after the files were read
    DATA lv_selected TYPE string.

    mo_fixture->set_file(
      iv_filename = 'z.abap'
      iv_local    = utf8( |z new\n| )
      iv_lstate   = zif_abapgit_definitions=>c_state-added ).
    mo_fixture->load( ).
    lv_selected = mo_fixture->get_line_id( iv_filename = 'b.abap'
                                           iv_line     = 'b new' ).
    mo_fixture->set_file(
      iv_filename = 'z.abap'
      iv_lstate   = zif_abapgit_definitions=>c_state-modified ).
    TRY.
        send( iv_action   = 'refresh_all'
              iv_selected = lv_selected ).
        cl_abap_unit_assert=>fail( ).
      CATCH zcx_abapgit_exception ##NO_HANDLER.
    ENDTRY.

    cl_abap_unit_assert=>assert_equals(
      act = lines( get_stage( ) )
      exp = 1 ).

  ENDMETHOD.

  METHOD failed_toggle_is_review_only.

    " The page still shows the diff without the ignored changes
    send( 'toggle_ignore_comments' ).
    mo_fixture->mv_fail_read = abap_true.
    TRY.
        send( 'toggle_ignore_comments' ).
        cl_abap_unit_assert=>fail( ).
      CATCH zcx_abapgit_exception ##NO_HANDLER.
    ENDTRY.

    cl_abap_unit_assert=>assert_equals(
      act = has_file_checkbox( 'b.abap' )
      exp = abap_false ).

  ENDMETHOD.

  METHOD becomes_binary.

    DATA lv_selected TYPE string.

    mo_fixture->set_file(
      iv_filename = 'b.bin'
      iv_local    = utf8( |b new\n| )
      iv_remote   = utf8( |b old\n| )
      iv_lstate   = zif_abapgit_definitions=>c_state-modified ).
    mo_fixture->load( ).
    lv_selected = mo_fixture->get_line_id( iv_filename = 'b.bin'
                                           iv_line     = 'b new' ).
    mo_fixture->set_file(
      iv_filename = 'b.bin'
      iv_local    = '0001020304'
      iv_remote   = '0001020305'
      iv_lstate   = zif_abapgit_definitions=>c_state-modified ).
    send( iv_action   = 'refresh_local'
          iv_selected = lv_selected ).

    assert_nothing_selected( ).

  ENDMETHOD.

  METHOD becomes_remote_only.

    DATA lv_selected TYPE string.

    lv_selected = mo_fixture->get_line_id( iv_filename = 'b.abap'
                                           iv_line     = 'b new' ).
    mo_fixture->set_file(
      iv_filename = 'b.abap'
      iv_local    = utf8( |b old\n| )
      iv_remote   = utf8( |b new\n| )
      iv_rstate   = zif_abapgit_definitions=>c_state-modified ).
    send( iv_action   = 'refresh_local'
          iv_selected = lv_selected ).

    assert_nothing_selected( ).

  ENDMETHOD.

ENDCLASS.
