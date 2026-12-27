CLASS ltd_checksums DEFINITION FINAL FOR TESTING.
  PUBLIC SECTION.
    INTERFACES zif_abapgit_repo_checksums.
ENDCLASS.

CLASS ltd_checksums IMPLEMENTATION.
  METHOD zif_abapgit_repo_checksums~get.
  ENDMETHOD.
  METHOD zif_abapgit_repo_checksums~get_checksums_per_file.
  ENDMETHOD.
  METHOD zif_abapgit_repo_checksums~rebuild.
  ENDMETHOD.
  METHOD zif_abapgit_repo_checksums~update.
  ENDMETHOD.
ENDCLASS.

CLASS ltd_repo DEFINITION FINAL FOR TESTING.

  PUBLIC SECTION.
    INTERFACES zif_abapgit_repo.

    DATA mo_dot TYPE REF TO zcl_abapgit_dot_abapgit.
    DATA mo_remote_dot TYPE REF TO zcl_abapgit_dot_abapgit.
    DATA mt_local TYPE zif_abapgit_definitions=>ty_files_item_tt.
    DATA mt_remote TYPE zif_abapgit_git_definitions=>ty_files_tt.
    DATA mv_remote_reads TYPE i.

ENDCLASS.

CLASS ltd_repo IMPLEMENTATION.

  METHOD zif_abapgit_repo~get_package.
    rv_package = '$ABAPGIT_TEST'.
  ENDMETHOD.
  METHOD zif_abapgit_repo~get_dot_abapgit.
    ro_dot_abapgit = mo_dot.
  ENDMETHOD.
  METHOD zif_abapgit_repo~find_remote_dot_abapgit.
    mo_dot = mo_remote_dot.
    ro_dot = mo_dot.
  ENDMETHOD.
  METHOD zif_abapgit_repo~checksums.
    CREATE OBJECT ri_checksums TYPE ltd_checksums.
  ENDMETHOD.
  METHOD zif_abapgit_repo~get_files_local.
    rt_files = mt_local.
  ENDMETHOD.
  METHOD zif_abapgit_repo~get_files_remote.
    DATA ls_file LIKE LINE OF mt_remote.

    mv_remote_reads = mv_remote_reads + 1.
    LOOP AT mt_remote INTO ls_file.
      IF iv_ignore_files = abap_false
          OR mo_dot->is_ignored( iv_path     = ls_file-path
                                 iv_filename = ls_file-filename ) = abap_false.
        APPEND ls_file TO rt_files.
      ENDIF.
    ENDLOOP.
  ENDMETHOD.
  METHOD zif_abapgit_repo~get_key.
  ENDMETHOD.
  METHOD zif_abapgit_repo~get_name.
  ENDMETHOD.
  METHOD zif_abapgit_repo~is_offline.
  ENDMETHOD.
  METHOD zif_abapgit_repo~get_local_settings.
  ENDMETHOD.
  METHOD zif_abapgit_repo~get_tadir_objects.
  ENDMETHOD.
  METHOD zif_abapgit_repo~get_files_local_filtered.
  ENDMETHOD.
  METHOD zif_abapgit_repo~refresh.
  ENDMETHOD.
  METHOD zif_abapgit_repo~set_dot_abapgit.
  ENDMETHOD.
  METHOD zif_abapgit_repo~deserialize.
  ENDMETHOD.
  METHOD zif_abapgit_repo~deserialize_checks.
  ENDMETHOD.
  METHOD zif_abapgit_repo~has_remote_source.
  ENDMETHOD.
  METHOD zif_abapgit_repo~get_log.
  ENDMETHOD.
  METHOD zif_abapgit_repo~create_new_log.
  ENDMETHOD.
  METHOD zif_abapgit_repo~get_dot_apack.
  ENDMETHOD.
  METHOD zif_abapgit_repo~delete_checks.
  ENDMETHOD.
  METHOD zif_abapgit_repo~set_files_remote.
  ENDMETHOD.
  METHOD zif_abapgit_repo~set_local_settings.
  ENDMETHOD.
  METHOD zif_abapgit_repo~switch_repo_type.
  ENDMETHOD.
  METHOD zif_abapgit_repo~refresh_local_object.
  ENDMETHOD.
  METHOD zif_abapgit_repo~refresh_local_objects.
  ENDMETHOD.
  METHOD zif_abapgit_repo~get_data_config.
  ENDMETHOD.
  METHOD zif_abapgit_repo~bind_listener.
  ENDMETHOD.

ENDCLASS.

CLASS ltcl_stage_logic DEFINITION DEFERRED.
CLASS zcl_abapgit_stage_logic DEFINITION LOCAL FRIENDS ltcl_stage_logic.

CLASS ltcl_stage_logic DEFINITION FINAL FOR TESTING
  DURATION SHORT
  RISK LEVEL HARMLESS.

  PRIVATE SECTION.
    CONSTANTS c_file TYPE string VALUE 'readme.txt'.

    DATA mo_repo TYPE REF TO ltd_repo.
    DATA mo_cut TYPE REF TO zcl_abapgit_stage_logic.

    METHODS setup.
    METHODS add_local
      IMPORTING
        iv_filename TYPE string
        iv_path     TYPE string DEFAULT '/src/'
        iv_sha1     TYPE string DEFAULT 'local'.
    METHODS add_remote
      IMPORTING
        iv_filename TYPE string
        iv_path     TYPE string DEFAULT '/src/'
        iv_sha1     TYPE string DEFAULT 'remote'.
    METHODS get_stage
      RETURNING
        VALUE(rs_files) TYPE zif_abapgit_definitions=>ty_stage_files
      RAISING
        zcx_abapgit_exception.
    METHODS new_dot_no_longer_ignores FOR TESTING RAISING zcx_abapgit_exception.
    METHODS new_dot_ignores FOR TESTING RAISING zcx_abapgit_exception.
    METHODS remote_is_read_once FOR TESTING RAISING zcx_abapgit_exception.
    METHODS remove_identical FOR TESTING.

ENDCLASS.

CLASS ltcl_stage_logic IMPLEMENTATION.

  METHOD setup.
    CREATE OBJECT mo_cut.
    CREATE OBJECT mo_repo.
    mo_repo->mo_dot = zcl_abapgit_dot_abapgit=>build_default( ).
    mo_repo->mo_remote_dot = zcl_abapgit_dot_abapgit=>build_default( ).
  ENDMETHOD.

  METHOD add_local.
    DATA ls_file LIKE LINE OF mo_repo->mt_local.
    ls_file-file-path = iv_path.
    ls_file-file-filename = iv_filename.
    ls_file-file-sha1 = iv_sha1.
    APPEND ls_file TO mo_repo->mt_local.
  ENDMETHOD.

  METHOD add_remote.
    DATA ls_file LIKE LINE OF mo_repo->mt_remote.
    ls_file-path = iv_path.
    ls_file-filename = iv_filename.
    ls_file-sha1 = iv_sha1.
    APPEND ls_file TO mo_repo->mt_remote.
  ENDMETHOD.

  METHOD get_stage.
    rs_files = mo_cut->zif_abapgit_stage_logic~get( mo_repo ).
  ENDMETHOD.

  METHOD new_dot_no_longer_ignores.
    " Only few local files, so the remote .abapgit.xml replaces the local one while staging
    DATA ls_files TYPE zif_abapgit_definitions=>ty_stage_files.

    add_remote( c_file ).
    mo_repo->mo_dot->add_ignore( iv_path     = '/src/'
                                 iv_filename = c_file ).
    ls_files = get_stage( ).

    cl_abap_unit_assert=>assert_equals( act = lines( ls_files-remote )
                                        exp = 1 ).
    cl_abap_unit_assert=>assert_equals( act = lines( ls_files-status )
                                        exp = 1 ).
    cl_abap_unit_assert=>assert_equals( act = mo_repo->mv_remote_reads
                                        exp = 1 ).
  ENDMETHOD.

  METHOD new_dot_ignores.
    DATA ls_files TYPE zif_abapgit_definitions=>ty_stage_files.

    add_remote( c_file ).
    mo_repo->mo_remote_dot->add_ignore( iv_path     = '/src/'
                                        iv_filename = c_file ).
    ls_files = get_stage( ).

    cl_abap_unit_assert=>assert_initial( ls_files-remote ).
    cl_abap_unit_assert=>assert_initial( ls_files-status ).
    cl_abap_unit_assert=>assert_equals( act = mo_repo->mv_remote_reads
                                        exp = 1 ).
  ENDMETHOD.

  METHOD remote_is_read_once.
    add_local( 'one.txt' ).
    add_local( 'two.txt' ).
    add_local( 'three.txt' ).
    get_stage( ).
    cl_abap_unit_assert=>assert_equals( act = mo_repo->mv_remote_reads
                                        exp = 1 ).
  ENDMETHOD.

  METHOD remove_identical.
    DATA ls_files TYPE zif_abapgit_definitions=>ty_stage_files.
    DATA ls_local LIKE LINE OF ls_files-local.
    DATA ls_remote LIKE LINE OF ls_files-remote.

    add_local( iv_filename = 'same.txt'
               iv_sha1     = 'same' ).
    add_local( 'changed.txt' ).
    add_local( 'new.txt' ).
    add_local( iv_filename = 'moved.txt'
               iv_path     = '/src/sub/'
               iv_sha1     = 'same' ).
    add_remote( iv_filename = 'same.txt'
                iv_sha1     = 'same' ).
    add_remote( 'changed.txt' ).
    add_remote( 'deleted.txt' ).
    add_remote( iv_filename = 'moved.txt'
                iv_path     = '/src/'
                iv_sha1     = 'same' ).
    ls_files-local = mo_repo->mt_local.
    ls_files-remote = mo_repo->mt_remote.

    zcl_abapgit_stage_logic=>remove_identical( CHANGING cs_files = ls_files ).

    cl_abap_unit_assert=>assert_equals( act = lines( ls_files-local )
                                        exp = 3 ).
    READ TABLE ls_files-local INTO ls_local INDEX 1.
    cl_abap_unit_assert=>assert_equals( act = ls_local-file-filename
                                        exp = 'changed.txt' ).
    READ TABLE ls_files-local INTO ls_local INDEX 2.
    cl_abap_unit_assert=>assert_equals( act = ls_local-file-filename
                                        exp = 'new.txt' ).
    READ TABLE ls_files-local INTO ls_local INDEX 3.
    cl_abap_unit_assert=>assert_equals( act = ls_local-file-filename
                                        exp = 'moved.txt' ).
    cl_abap_unit_assert=>assert_equals( act = lines( ls_files-remote )
                                        exp = 2 ).
    READ TABLE ls_files-remote INTO ls_remote INDEX 1.
    cl_abap_unit_assert=>assert_equals( act = ls_remote-filename
                                        exp = 'deleted.txt' ).
    READ TABLE ls_files-remote INTO ls_remote INDEX 2.
    cl_abap_unit_assert=>assert_equals( act = ls_remote-filename
                                        exp = 'moved.txt' ).
  ENDMETHOD.

ENDCLASS.
