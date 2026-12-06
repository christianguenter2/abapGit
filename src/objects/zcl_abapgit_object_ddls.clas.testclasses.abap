CLASS ltcl_exists DEFINITION FINAL FOR TESTING
  DURATION SHORT
  RISK LEVEL HARMLESS.

  PRIVATE SECTION.
    METHODS:
      exists_not_found FOR TESTING RAISING zcx_abapgit_exception,
      exists_initial_name FOR TESTING RAISING zcx_abapgit_exception,
      exists_active FOR TESTING RAISING zcx_abapgit_exception,
      exists_lowercase FOR TESTING RAISING zcx_abapgit_exception,
      create_cut
        IMPORTING
          iv_name       TYPE tadir-obj_name
        RETURNING
          VALUE(ri_cut) TYPE REF TO zif_abapgit_object,
      find_any_active_ddls
        RETURNING
          VALUE(rv_ddlname) TYPE tadir-obj_name.

ENDCLASS.

CLASS ltcl_exists IMPLEMENTATION.

  METHOD create_cut.

    DATA ls_item TYPE zif_abapgit_definitions=>ty_item.

    ls_item-obj_type = 'DDLS'.
    ls_item-obj_name = iv_name.

    TRY.
        CREATE OBJECT ri_cut TYPE zcl_abapgit_object_ddls
          EXPORTING
            is_item     = ls_item
            iv_language = sy-langu.
      CATCH zcx_abapgit_type_not_supported.
        CLEAR ri_cut.
    ENDTRY.

  ENDMETHOD.

  METHOD find_any_active_ddls.

    DATA lt_ddlnames TYPE STANDARD TABLE OF tadir-obj_name WITH DEFAULT KEY.

    TRY.
        SELECT ddlname FROM ('DDDDLSRC') INTO TABLE lt_ddlnames UP TO 1 ROWS
          WHERE as4local = 'A'
          ORDER BY PRIMARY KEY.
        READ TABLE lt_ddlnames INTO rv_ddlname INDEX 1.
      CATCH cx_sy_dynamic_osql_semantics.
        CLEAR rv_ddlname.
    ENDTRY.

  ENDMETHOD.

  METHOD exists_not_found.

    DATA li_cut TYPE REF TO zif_abapgit_object.

    li_cut = create_cut( 'ZABAPGIT_NOT_EXISTING_DDLS' ).
    IF li_cut IS INITIAL.
      RETURN.
    ENDIF.

    cl_abap_unit_assert=>assert_equals(
      act = li_cut->exists( )
      exp = abap_false ).

  ENDMETHOD.

  METHOD exists_initial_name.

    DATA li_cut TYPE REF TO zif_abapgit_object.

    li_cut = create_cut( '' ).
    IF li_cut IS INITIAL.
      RETURN.
    ENDIF.

    cl_abap_unit_assert=>assert_equals(
      act = li_cut->exists( )
      exp = abap_false ).

  ENDMETHOD.

  METHOD exists_active.

    DATA: li_cut     TYPE REF TO zif_abapgit_object,
          lv_ddlname TYPE tadir-obj_name.

    lv_ddlname = find_any_active_ddls( ).
    IF lv_ddlname IS INITIAL.
      RETURN.
    ENDIF.

    li_cut = create_cut( lv_ddlname ).
    IF li_cut IS INITIAL.
      RETURN.
    ENDIF.

    cl_abap_unit_assert=>assert_equals(
      act = li_cut->exists( )
      exp = abap_true ).

  ENDMETHOD.

  METHOD exists_lowercase.

    DATA: li_cut     TYPE REF TO zif_abapgit_object,
          lv_ddlname TYPE tadir-obj_name.

    lv_ddlname = find_any_active_ddls( ).
    IF lv_ddlname IS INITIAL.
      RETURN.
    ENDIF.

    lv_ddlname = to_lower( lv_ddlname ).

    li_cut = create_cut( lv_ddlname ).
    IF li_cut IS INITIAL.
      RETURN.
    ENDIF.

    cl_abap_unit_assert=>assert_equals(
      act = li_cut->exists( )
      exp = abap_true ).

  ENDMETHOD.

ENDCLASS.
