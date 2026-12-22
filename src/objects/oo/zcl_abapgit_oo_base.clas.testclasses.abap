CLASS ltcl_preload DEFINITION DEFERRED.
CLASS ltcl_cs DEFINITION DEFERRED.
CLASS zcl_abapgit_oo_base DEFINITION LOCAL FRIENDS ltcl_preload ltcl_cs.

CLASS ltcl_preload DEFINITION FINAL FOR TESTING
  DURATION SHORT
  RISK LEVEL HARMLESS.

  PRIVATE SECTION.
    METHODS teardown.
    METHODS docu_excludes_main_language FOR TESTING.
    METHODS textpool_keeps_main_language FOR TESTING.
ENDCLASS.


CLASS ltcl_preload IMPLEMENTATION.

  METHOD teardown.
    zcl_abapgit_oo_base=>clear_preload( ).
  ENDMETHOD.

  METHOD docu_excludes_main_language.
    DATA ls_key LIKE LINE OF zcl_abapgit_oo_base=>gs_batch-docu_keys.
    DATA ls_row LIKE LINE OF zcl_abapgit_oo_base=>gs_batch-dokhl.
    DATA lt_expected TYPE zif_abapgit_lang_definitions=>ty_langus.

    ls_key-id = 'IF'.
    ls_key-object = 'ZIF_TEST'.
    INSERT ls_key INTO TABLE zcl_abapgit_oo_base=>gs_batch-docu_keys.
    MOVE-CORRESPONDING ls_key TO ls_row.
    ls_row-langu = 'E'.
    INSERT ls_row INTO TABLE zcl_abapgit_oo_base=>gs_batch-dokhl.
    ls_row-langu = 'D'.
    INSERT ls_row INTO TABLE zcl_abapgit_oo_base=>gs_batch-dokhl.

    APPEND 'D' TO lt_expected.
    cl_abap_unit_assert=>assert_equals(
      act = zcl_abapgit_oo_base=>get_docu_languages( iv_id         = 'IF'
                                                    iv_clsname    = 'ZIF_TEST'
                                                    iv_main_langu = 'E' )
      exp = lt_expected ).
  ENDMETHOD.

  METHOD textpool_keeps_main_language.
    DATA ls_row LIKE LINE OF zcl_abapgit_oo_base=>gs_batch-d010tinf.
    DATA lt_filter TYPE zif_abapgit_environment=>ty_system_language_filter.
    DATA ls_filter LIKE LINE OF lt_filter.
    DATA lt_expected TYPE zif_abapgit_lang_definitions=>ty_langus.

    ls_row-prog = 'ZTEST'.
    INSERT ls_row-prog INTO TABLE zcl_abapgit_oo_base=>gs_batch-classpools.
    ls_row-language = 'E'.
    INSERT ls_row INTO TABLE zcl_abapgit_oo_base=>gs_batch-d010tinf.
    ls_row-language = 'F'.
    INSERT ls_row INTO TABLE zcl_abapgit_oo_base=>gs_batch-d010tinf.
    ls_row-language = 'D'.
    INSERT ls_row INTO TABLE zcl_abapgit_oo_base=>gs_batch-d010tinf.

    ls_filter-sign = 'I'.
    ls_filter-option = 'EQ'.
    ls_filter-low = 'D'.
    APPEND ls_filter TO lt_filter.

    APPEND 'D' TO lt_expected.
    APPEND 'E' TO lt_expected.
    cl_abap_unit_assert=>assert_equals(
      act = zcl_abapgit_oo_base=>get_textpool_languages( iv_prog         = 'ZTEST'
                                                        iv_main_langu   = 'E'
                                                        it_langu_filter = lt_filter )
      exp = lt_expected ).
  ENDMETHOD.

ENDCLASS.


CLASS ltcl_cs DEFINITION FINAL FOR TESTING DURATION SHORT RISK LEVEL HARMLESS.
  PRIVATE SECTION.
    CONSTANTS c_cs TYPE progname VALUE 'ZCL_TEST======================CS'.
    DATA mt_includes TYPE zcl_abapgit_oo_base=>ty_includes.
    METHODS setup.
    METHODS add_include IMPORTING iv_suffix TYPE string
                                  iv_date   TYPE d DEFAULT '20260101'
                                  iv_time   TYPE t DEFAULT '120000'.
    METHODS remove_include IMPORTING iv_suffix TYPE string.
    METHODS is_current IMPORTING iv_methods        TYPE i DEFAULT 1
                       RETURNING VALUE(rv_current) TYPE abap_bool.
    METHODS equal_timestamps FOR TESTING.
    METHODS no_methods FOR TESTING.
    METHODS newer_method FOR TESTING.
    METHODS newer_section FOR TESTING.
    METHODS extra_method FOR TESTING.
    METHODS missing_method FOR TESTING.
    METHODS missing_section FOR TESTING.
    METHODS missing_cs FOR TESTING.
    METHODS unknown_date FOR TESTING.
    METHODS other_class_ignored FOR TESTING.
    METHODS clear_preload FOR TESTING.
ENDCLASS.

CLASS ltcl_cs IMPLEMENTATION.
  METHOD setup.
    add_include( 'CS' ).
    add_include( 'CU' ).
    add_include( 'CI' ).
    add_include( 'CO' ).
  ENDMETHOD.

  METHOD add_include.
    DATA ls_include LIKE LINE OF mt_includes.
    CONCATENATE c_cs(30) iv_suffix INTO ls_include-progname.
    ls_include-udat = iv_date.
    ls_include-utime = iv_time.
    INSERT ls_include INTO TABLE mt_includes.
  ENDMETHOD.

  METHOD remove_include.
    DATA lv_progname TYPE progname.
    CONCATENATE c_cs(30) iv_suffix INTO lv_progname.
    DELETE TABLE mt_includes WITH TABLE KEY progname = lv_progname.
  ENDMETHOD.

  METHOD is_current.
    rv_current = zcl_abapgit_oo_base=>is_cs_current(
      iv_cs_name  = c_cs
      iv_methods  = iv_methods
      it_includes = mt_includes ).
  ENDMETHOD.

  METHOD equal_timestamps.
    add_include( 'CM00A' ).
    add_include( iv_suffix = 'CCAU'
                 iv_date   = '20260102' ).
    cl_abap_unit_assert=>assert_equals( act = is_current( )
                                       exp = abap_true ).
  ENDMETHOD.

  METHOD no_methods.
    cl_abap_unit_assert=>assert_equals( act = is_current( 0 )
                                       exp = abap_true ).
  ENDMETHOD.

  METHOD newer_method.
    add_include( iv_suffix = 'CM001'
                 iv_time   = '120001' ).
    cl_abap_unit_assert=>assert_equals( act = is_current( )
                                       exp = abap_false ).
  ENDMETHOD.

  METHOD newer_section.
    remove_include( 'CU' ).
    add_include( iv_suffix = 'CU'
                 iv_date   = '20260102' ).
    cl_abap_unit_assert=>assert_equals( act = is_current( 0 )
                                       exp = abap_false ).
  ENDMETHOD.

  METHOD extra_method.
    add_include( 'CM001' ).
    add_include( 'CM002' ).
    cl_abap_unit_assert=>assert_equals( act = is_current( )
                                       exp = abap_false ).
  ENDMETHOD.

  METHOD missing_method.
    cl_abap_unit_assert=>assert_equals( act = is_current( )
                                       exp = abap_false ).
  ENDMETHOD.

  METHOD missing_section.
    remove_include( 'CI' ).
    cl_abap_unit_assert=>assert_equals( act = is_current( 0 )
                                       exp = abap_false ).
  ENDMETHOD.

  METHOD missing_cs.
    remove_include( 'CS' ).
    cl_abap_unit_assert=>assert_equals( act = is_current( 0 )
                                       exp = abap_false ).
  ENDMETHOD.

  METHOD unknown_date.
    add_include( iv_suffix = 'CM001'
                 iv_date   = '00000000' ).
    cl_abap_unit_assert=>assert_equals( act = is_current( )
                                       exp = abap_false ).
  ENDMETHOD.

  METHOD other_class_ignored.
    DATA ls_include LIKE LINE OF mt_includes.
    ls_include-progname = 'ZCL_TEST2=====================CM001'.
    ls_include-udat = '20260102'.
    INSERT ls_include INTO TABLE mt_includes.
    cl_abap_unit_assert=>assert_equals( act = is_current( 0 )
                                       exp = abap_true ).
  ENDMETHOD.

  METHOD clear_preload.
    DATA lv_clsname TYPE seoclsname VALUE 'ZCL_TEST'.
    INSERT lv_clsname INTO TABLE zcl_abapgit_oo_base=>gs_batch-current_cs.
    cl_abap_unit_assert=>assert_equals( act = zcl_abapgit_oo_base=>is_cs_preloaded( lv_clsname )
                                       exp = abap_true ).
    zcl_abapgit_oo_base=>clear_preload( ).
    cl_abap_unit_assert=>assert_equals( act = zcl_abapgit_oo_base=>is_cs_preloaded( lv_clsname )
                                       exp = abap_false ).
  ENDMETHOD.
ENDCLASS.
