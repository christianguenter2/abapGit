CLASS ltcl_sotr_handler DEFINITION DEFERRED.
CLASS zcl_abapgit_sotr_handler DEFINITION LOCAL FRIENDS ltcl_sotr_handler.

CLASS ltcl_sotr_handler DEFINITION FOR TESTING
  DURATION SHORT
  RISK LEVEL HARMLESS.
  PRIVATE SECTION.
    METHODS teardown.
    METHODS is_wd_component_existing
      IMPORTING iv_component_name                  TYPE sobj_name
      RETURNING VALUE(rv_is_wd_component_existing) TYPE abap_bool.
    METHODS sotr_wda_0001 FOR TESTING.
    METHODS sotr_wda_0003_not_exist FOR TESTING.
    METHODS sotr_wda_0004 FOR TESTING.
    METHODS sotr_cx_0002 FOR TESTING.
    METHODS preload_hit_and_empty FOR TESTING.
    METHODS preload_clear_and_wildcard FOR TESTING.
ENDCLASS.

CLASS ltcl_sotr_handler IMPLEMENTATION.
  METHOD teardown.
    zcl_abapgit_sotr_handler=>clear_preload( ).
  ENDMETHOD.
  METHOD is_wd_component_existing.
    DATA ls_repository TYPE wdy_rr_cluster.
    DATA lv_component_name TYPE string.

    lv_component_name = iv_component_name.
    TRY.
        "need to regenerate for unit test to work
        CALL FUNCTION 'WDR_REPOSITORY_INFO'
          EXPORTING
            component_name = lv_component_name
            extended_read  = abap_true
          IMPORTING
            repository     = ls_repository.
        IF ls_repository IS NOT INITIAL.
          rv_is_wd_component_existing = abap_true.
        ENDIF.
      CATCH cx_wdr_rr_exception.
        "ignore and return false
    ENDTRY.
  ENDMETHOD.
  METHOD sotr_wda_0001.
    CONSTANTS lc_wd_component_name TYPE sobj_name VALUE 'SALV_WD_TEST_TABLE_SIMPLE'.
    DATA lt_sotr TYPE zcl_abapgit_sotr_handler=>ty_sotr_tt.
    IF is_wd_component_existing( lc_wd_component_name ) = abap_true.
      TRY.
          zcl_abapgit_sotr_handler=>read_sotr(
            EXPORTING
              iv_pgmid    = 'LIMU'
              iv_object   = 'WDYV'
              iv_obj_name = lc_wd_component_name
              io_i18n_params = zcl_abapgit_i18n_params=>new( )
            IMPORTING
              et_sotr     = lt_sotr ).
          cl_abap_unit_assert=>assert_not_initial( lt_sotr ).
        CATCH zcx_abapgit_exception.
          cl_abap_unit_assert=>fail( quit = if_aunit_constants=>method ).
      ENDTRY.
    ENDIF.
  ENDMETHOD.
  METHOD sotr_wda_0003_not_exist.
    CONSTANTS lc_wd_not_exist_component_name TYPE sobj_name VALUE '_NOT_EXISTING'.
    DATA lt_sotr TYPE zcl_abapgit_sotr_handler=>ty_sotr_tt.
    IF is_wd_component_existing( lc_wd_not_exist_component_name ) <> abap_true.
      TRY.
          zcl_abapgit_sotr_handler=>read_sotr(
            EXPORTING
              iv_pgmid    = 'LIMU'
              iv_object   = 'WDYV'
              iv_obj_name = lc_wd_not_exist_component_name
              io_i18n_params = zcl_abapgit_i18n_params=>new( )
            IMPORTING
              et_sotr     = lt_sotr ).
          cl_abap_unit_assert=>assert_initial( lt_sotr ).
        CATCH zcx_abapgit_exception.
          cl_abap_unit_assert=>fail( quit = if_aunit_constants=>method ).
      ENDTRY.
    ENDIF.
  ENDMETHOD.
  METHOD sotr_wda_0004.
    CONSTANTS lc_wd_component_name TYPE sobj_name VALUE 'SALV_WD_TEST_TABLE_SELECT'.
    DATA lt_sotr TYPE zcl_abapgit_sotr_handler=>ty_sotr_tt.
    IF is_wd_component_existing( lc_wd_component_name ) = abap_true.
      TRY.
          zcl_abapgit_sotr_handler=>read_sotr(
            EXPORTING
              iv_pgmid    = 'LIMU'
              iv_object   = 'WDYV'
              iv_obj_name = lc_wd_component_name
              io_i18n_params = zcl_abapgit_i18n_params=>new( )
            IMPORTING
              et_sotr     = lt_sotr ).
          IF lines( lt_sotr ) < 50.
            cl_abap_unit_assert=>fail( quit = if_aunit_constants=>method ).
          ENDIF.
        CATCH zcx_abapgit_exception.
          cl_abap_unit_assert=>fail( quit = if_aunit_constants=>method ).
      ENDTRY.
    ENDIF.
  ENDMETHOD.
  METHOD sotr_cx_0002.
    DATA lt_sotr TYPE zcl_abapgit_sotr_handler=>ty_sotr_tt.
    TRY.
        zcl_abapgit_sotr_handler=>read_sotr(
          EXPORTING
            iv_pgmid    = 'LIMU'
            iv_object   = 'CPUB'
            iv_obj_name = 'CX_ABAP_INVALID_NAME'
            io_i18n_params = zcl_abapgit_i18n_params=>new( )
          IMPORTING
            et_sotr     = lt_sotr ).
        cl_abap_unit_assert=>assert_not_initial( lt_sotr ).
      CATCH zcx_abapgit_exception.
        cl_abap_unit_assert=>fail( quit = if_aunit_constants=>method ).
    ENDTRY.
  ENDMETHOD.
  METHOD preload_hit_and_empty.
    DATA: lt_tadir TYPE zif_abapgit_definitions=>ty_tadir_tt,
          ls_tadir LIKE LINE OF lt_tadir,
          lt_use   TYPE zcl_abapgit_sotr_handler=>ty_sotr_use_tt.

    ls_tadir-pgmid    = 'R3TR'.
    ls_tadir-object   = 'CLAS'.
    ls_tadir-obj_name = 'CX_ABAP_INVALID_NAME'.
    APPEND ls_tadir TO lt_tadir.

    ls_tadir-obj_name = 'Z_DOES_NOT_EXIST_SOTR'.
    APPEND ls_tadir TO lt_tadir.

    zcl_abapgit_sotr_handler=>preload( lt_tadir ).

    cl_abap_unit_assert=>assert_equals(
      act = zcl_abapgit_sotr_handler=>gv_preloaded
      exp = abap_true ).

    cl_abap_unit_assert=>assert_equals(
      act = lines( zcl_abapgit_sotr_handler=>gt_preloaded_keys )
      exp = 2 ).

    lt_use = zcl_abapgit_sotr_handler=>get_sotr_usage(
      iv_pgmid    = 'LIMU'
      iv_object   = 'CPUB'
      iv_obj_name = 'Z_DOES_NOT_EXIST_SOTR' ).
    cl_abap_unit_assert=>assert_initial( lt_use ).
  ENDMETHOD.
  METHOD preload_clear_and_wildcard.
    DATA: lt_tadir TYPE zif_abapgit_definitions=>ty_tadir_tt,
          ls_tadir LIKE LINE OF lt_tadir.

    ls_tadir-pgmid    = 'R3TR'.
    ls_tadir-object   = 'WDYN'.
    ls_tadir-obj_name = 'Z_WDYN_TEST'.
    APPEND ls_tadir TO lt_tadir.

    zcl_abapgit_sotr_handler=>preload( lt_tadir ).
    cl_abap_unit_assert=>assert_initial( zcl_abapgit_sotr_handler=>gt_preloaded_keys ).

    ls_tadir-object   = 'ENHO'.
    ls_tadir-obj_name = 'Z_ENHO_TEST'.
    APPEND ls_tadir TO lt_tadir.

    zcl_abapgit_sotr_handler=>preload( lt_tadir ).
    cl_abap_unit_assert=>assert_equals(
      act = lines( zcl_abapgit_sotr_handler=>gt_preloaded_keys )
      exp = 1 ).

    zcl_abapgit_sotr_handler=>clear_preload( ).
    cl_abap_unit_assert=>assert_equals(
      act = zcl_abapgit_sotr_handler=>gv_preloaded
      exp = abap_false ).
    cl_abap_unit_assert=>assert_initial( zcl_abapgit_sotr_handler=>gt_preloaded_keys ).
  ENDMETHOD.
ENDCLASS.
