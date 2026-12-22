CLASS ltcl_preload DEFINITION DEFERRED.
CLASS zcl_abapgit_oo_base DEFINITION LOCAL FRIENDS ltcl_preload.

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
