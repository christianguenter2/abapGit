CLASS ltcl_settings DEFINITION
  FOR TESTING
  RISK LEVEL CRITICAL
  DURATION SHORT FINAL.

  PRIVATE SECTION.
    CONSTANTS c_abap_user TYPE sy-uname VALUE 'ABAPGIT_TEST'.

    DATA mi_previous_user TYPE REF TO zif_abapgit_persist_user.
    DATA mi_previous_settings TYPE REF TO zif_abapgit_persist_settings.

    METHODS setup.
    METHODS teardown RAISING zcx_abapgit_exception.
    METHODS personal_without_global FOR TESTING RAISING zcx_abapgit_exception.
    METHODS incomplete_without_global FOR TESTING RAISING zcx_abapgit_exception.
    METHODS is_global_saved
      RETURNING
        VALUE(rv_yes) TYPE abap_bool
      RAISING
        zcx_abapgit_exception.

ENDCLASS.

CLASS ltcl_settings IMPLEMENTATION.

  METHOD setup.
    DATA li_initial TYPE REF TO zif_abapgit_persist_settings.

    mi_previous_user = zcl_abapgit_persist_factory=>get_user( ).
    mi_previous_settings = zcl_abapgit_persist_factory=>get_settings( ).
    zcl_abapgit_persist_injector=>set_current_user( zcl_abapgit_persist_factory=>get_user( c_abap_user ) ).
    zcl_abapgit_persist_injector=>set_settings( li_initial ). " Nothing buffered
  ENDMETHOD.

  METHOD teardown.
    zcl_abapgit_persist_injector=>set_current_user( mi_previous_user ).
    zcl_abapgit_persist_injector=>set_settings( mi_previous_settings ).
    zcl_abapgit_persistence_db=>get_instance( )->delete(
      iv_type  = zcl_abapgit_persistence_db=>c_type_user
      iv_value = c_abap_user ).
    COMMIT WORK.
  ENDMETHOD.

  METHOD is_global_saved.

    TRY.
        zcl_abapgit_persistence_db=>get_instance( )->read(
          iv_type  = zcl_abapgit_persistence_db=>c_type_settings
          iv_value = '' ).
        rv_yes = abap_true.
      CATCH zcx_abapgit_not_found.
        rv_yes = abap_false.
    ENDTRY.

  ENDMETHOD.

  METHOD personal_without_global.

    DATA lo_settings TYPE REF TO zcl_abapgit_settings.

    IF is_global_saved( ) = abap_true.
      RETURN. " Can't test
    ENDIF.

    " Like the layout switch on the Diff page
    CREATE OBJECT lo_settings.
    lo_settings->set_defaults( ).
    lo_settings->set_commit_form( zcl_abapgit_settings=>c_commit_form-side_by_side ).
    zcl_abapgit_persist_factory=>get_user( )->set_settings( lo_settings->get_user_settings( ) ).

    lo_settings = zcl_abapgit_persist_factory=>get_settings( )->read( ).
    cl_abap_unit_assert=>assert_equals(
      act = lo_settings->get_commit_form( )
      exp = zcl_abapgit_settings=>c_commit_form-side_by_side ).
    cl_abap_unit_assert=>assert_equals(
      act = lo_settings->get_max_lines( )
      exp = 500 ).
    cl_abap_unit_assert=>assert_equals(
      act = lo_settings->get_commitmsg_comment_length( )
      exp = zcl_abapgit_settings=>c_commitmsg_comment_length_dft ).

  ENDMETHOD.

  METHOD incomplete_without_global.

    DATA lo_settings TYPE REF TO zcl_abapgit_settings.

    IF is_global_saved( ) = abap_true.
      RETURN. " Can't test
    ENDIF.

    " Saves only this field, the defaults must stay
    zcl_abapgit_persist_factory=>get_user( )->set_default_git_user_name( 'Test User' ).

    lo_settings = zcl_abapgit_persist_factory=>get_settings( )->read( ).
    cl_abap_unit_assert=>assert_equals(
      act = lo_settings->get_max_lines( )
      exp = 500 ).

  ENDMETHOD.

ENDCLASS.
