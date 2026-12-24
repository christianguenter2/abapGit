CLASS ltcl_oo_serialize DEFINITION DEFERRED.
CLASS ltcl_current_cs DEFINITION DEFERRED.
CLASS zcl_abapgit_oo_serializer DEFINITION LOCAL FRIENDS ltcl_oo_serialize ltcl_current_cs.

CLASS ltcl_oo_serialize DEFINITION FINAL FOR TESTING
  DURATION SHORT
  RISK LEVEL HARMLESS.

  PRIVATE SECTION.
    METHODS:
      setup,
      empty_include FOR TESTING RAISING cx_static_check,
      one_line_include FOR TESTING RAISING cx_static_check,
      one_line_include_2 FOR TESTING RAISING cx_static_check,
      one_line_include_3 FOR TESTING RAISING cx_static_check,
      two_line_include FOR TESTING RAISING cx_static_check,
      two_line_include_2 FOR TESTING RAISING cx_static_check,
      two_line_include_3 FOR TESTING RAISING cx_static_check,
      more_than_two_lines FOR TESTING RAISING cx_static_check,

      _given_source_is
        IMPORTING
          iv_source TYPE LINE OF zif_abapgit_definitions=>ty_string_tt,
      _given_empty_test_include,
      _when_skip_is_calculated,
      _then_should_be_skipped,
      _then_should_not_be_skipped.

    DATA: mo_oo_serializer  TYPE REF TO zcl_abapgit_oo_serializer,
          mt_source         TYPE zif_abapgit_definitions=>ty_string_tt,
          mv_skip_testclass TYPE abap_bool.

ENDCLASS.


CLASS ltcl_oo_serialize IMPLEMENTATION.

  METHOD setup.

    CREATE OBJECT mo_oo_serializer.

  ENDMETHOD.

  METHOD empty_include.

    _given_empty_test_include( ).

    _when_skip_is_calculated( ).

    _then_should_be_skipped( ).

  ENDMETHOD.

  METHOD one_line_include.

    _given_source_is( `*"* use this source file for your ABAP unit test classes` ).

    _when_skip_is_calculated( ).

    _then_should_be_skipped( ).

  ENDMETHOD.

  METHOD one_line_include_2.

    _given_source_is( `*` ).

    _when_skip_is_calculated( ).

    _then_should_be_skipped( ).

  ENDMETHOD.

  METHOD one_line_include_3.

    _given_source_is( `write: 'This is ABAP'.` ).

    _when_skip_is_calculated( ).

    _then_should_not_be_skipped( ).

  ENDMETHOD.

  METHOD two_line_include.

    _given_source_is( `*"* use this source file for your ABAP unit test classes` ).
    _given_source_is( `` ).

    _when_skip_is_calculated( ).

    _then_should_be_skipped( ).

  ENDMETHOD.

  METHOD two_line_include_2.

    _given_source_is( `*"* use this source file for your ABAP unit test classes` ).
    _given_source_is( `write: 'This is ABAP'.` ).

    _when_skip_is_calculated( ).

    _then_should_not_be_skipped( ).

  ENDMETHOD.

  METHOD two_line_include_3.

    _given_source_is( ` ` ).
    _given_source_is( `*"* use this source file for your ABAP unit test classes` ).

    _when_skip_is_calculated( ).

    _then_should_not_be_skipped( ).

  ENDMETHOD.

  METHOD more_than_two_lines.

    _given_source_is( `*"* use this source file for your ABAP unit test classes` ).
    _given_source_is( `CLASS ltcl_test DEFINITION FINAL FOR TESTING` ).
    _given_source_is( `  DURATION SHORT` ).
    _given_source_is( `  RISK LEVEL HARMLESS.` ).
    _given_source_is( ` ` ).
    _given_source_is( `  PRIVATE SECTION.` ).
    _given_source_is( `    METHODS:` ).
    _given_source_is( `      first_test FOR TESTING RAISING cx_static_check.` ).
    _given_source_is( `ENDCLASS.` ).
    _given_source_is( ` ` ).
    _given_source_is( `CLASS ltcl_test IMPLEMENTATION.` ).
    _given_source_is( ` ` ).
    _given_source_is( `  METHOD first_test.` ).
    _given_source_is( `    cl_abap_unit_assert=>fail( 'This is a real test' ).` ).
    _given_source_is( `  ENDMETHOD.` ).
    _given_source_is( ` ` ).
    _given_source_is( `ENDCLASS.` ).

    _when_skip_is_calculated( ).

    _then_should_not_be_skipped( ).

  ENDMETHOD.

  METHOD _given_source_is.

    INSERT iv_source INTO TABLE mt_source.

  ENDMETHOD.

  METHOD _given_empty_test_include.

  ENDMETHOD.

  METHOD _when_skip_is_calculated.

    mv_skip_testclass = mo_oo_serializer->calculate_skip_testclass( mt_source ).

  ENDMETHOD.

  METHOD _then_should_be_skipped.

    cl_abap_unit_assert=>assert_equals(
      act = mv_skip_testclass
      exp = abap_true
      msg = |Testclass should be skipped| ).

  ENDMETHOD.


  METHOD _then_should_not_be_skipped.

    cl_abap_unit_assert=>assert_equals(
      act = mv_skip_testclass
      exp = abap_false
      msg = |Testclass should not be skipped| ).

  ENDMETHOD.

ENDCLASS.


CLASS ltcl_current_cs DEFINITION FINAL FOR TESTING
  DURATION SHORT
  RISK LEVEL HARMLESS.

  PRIVATE SECTION.
    CONSTANTS c_prefix TYPE string VALUE 'ZCL_TEST======================'.

    DATA mt_includes TYPE zcl_abapgit_oo_serializer=>ty_includes.

    METHODS setup.
    METHODS add_include
      IMPORTING
        iv_name TYPE string
        iv_date TYPE d DEFAULT '20260101'
        iv_time TYPE t DEFAULT '120000'.
    METHODS assert_current
      IMPORTING
        iv_exp TYPE abap_bool.

    METHODS same_time_is_current FOR TESTING.
    METHODS newer_method FOR TESTING.
    METHODS newer_section FOR TESTING.
    METHODS newer_attributes_include FOR TESTING.
    METHODS newer_local_include_ignored FOR TESTING.
    METHODS newer_other_class_ignored FOR TESTING.
    METHODS missing_cs FOR TESTING.
ENDCLASS.


CLASS ltcl_current_cs IMPLEMENTATION.

  METHOD setup.
    add_include( c_prefix && 'CS' ).
    add_include( c_prefix && 'CU' ).
    add_include( c_prefix && 'CM001' ).
  ENDMETHOD.

  METHOD add_include.
    DATA ls_include LIKE LINE OF mt_includes.

    ls_include-progname = iv_name.
    ls_include-udat     = iv_date.
    ls_include-utime    = iv_time.
    INSERT ls_include INTO TABLE mt_includes.
  ENDMETHOD.

  METHOD assert_current.
    DATA lv_cs TYPE progname.

    lv_cs = c_prefix && 'CS'.
    cl_abap_unit_assert=>assert_equals(
      act = zcl_abapgit_oo_serializer=>is_newest( iv_cs       = lv_cs
                                                  it_includes = mt_includes )
      exp = iv_exp ).
  ENDMETHOD.

  METHOD same_time_is_current.
    assert_current( abap_true ).
  ENDMETHOD.

  METHOD newer_method.
    add_include( iv_name = c_prefix && 'CM002'
                 iv_time = '120001' ).
    assert_current( abap_false ).
  ENDMETHOD.

  METHOD newer_section.
    add_include( iv_name = c_prefix && 'CI'
                 iv_date = '20260102'
                 iv_time = '000000' ).
    assert_current( abap_false ).
  ENDMETHOD.

  METHOD newer_attributes_include.
    add_include( iv_name = c_prefix && 'CA'
                 iv_time = '120001' ).
    assert_current( abap_false ).
  ENDMETHOD.

  METHOD newer_local_include_ignored.
    add_include( iv_name = c_prefix && 'CCAU'
                 iv_date = '20260102' ).
    assert_current( abap_true ).
  ENDMETHOD.

  METHOD newer_other_class_ignored.
    add_include( iv_name = 'ZCL_TEST2=====================CM001'
                 iv_date = '20260102' ).
    assert_current( abap_true ).
  ENDMETHOD.

  METHOD missing_cs.
    DELETE mt_includes WHERE progname CP '*CS'.
    assert_current( abap_false ).
  ENDMETHOD.

ENDCLASS.
