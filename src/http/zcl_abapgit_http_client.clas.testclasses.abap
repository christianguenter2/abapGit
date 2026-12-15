CLASS ltcl_http_client DEFINITION DEFERRED.
CLASS zcl_abapgit_http_client DEFINITION LOCAL FRIENDS ltcl_http_client.

CLASS ltcl_http_client DEFINITION FOR TESTING RISK LEVEL HARMLESS DURATION SHORT FINAL.

  PRIVATE SECTION.
    METHODS:
      close_is_idempotent FOR TESTING,
      take_over_transfers_state FOR TESTING.

ENDCLASS.

CLASS ltcl_http_client IMPLEMENTATION.

  METHOD close_is_idempotent.

    DATA li_http   TYPE REF TO if_http_client.
    DATA lo_client TYPE REF TO zcl_abapgit_http_client.

    CREATE OBJECT lo_client
      EXPORTING
        ii_client = li_http.

    cl_abap_unit_assert=>assert_equals(
      act = lo_client->mv_closed
      exp = abap_false ).

    lo_client->close( ).
    cl_abap_unit_assert=>assert_equals(
      act = lo_client->mv_closed
      exp = abap_true ).

    " Calling close a second time must be a safe no-op
    lo_client->close( ).
    cl_abap_unit_assert=>assert_equals(
      act = lo_client->mv_closed
      exp = abap_true ).

  ENDMETHOD.

  METHOD take_over_transfers_state.

    DATA li_http    TYPE REF TO if_http_client.
    DATA lo_client1 TYPE REF TO zcl_abapgit_http_client.
    DATA lo_client2 TYPE REF TO zcl_abapgit_http_client.

    CREATE OBJECT lo_client1
      EXPORTING
        ii_client = li_http.
    CREATE OBJECT lo_client2
      EXPORTING
        ii_client = li_http.

    lo_client1->close( ).
    lo_client2->mv_sent = abap_true.

    cl_abap_unit_assert=>assert_equals(
      act = lo_client1->is_request_sent( )
      exp = abap_false ).
    cl_abap_unit_assert=>assert_equals(
      act = lo_client1->is_digest( )
      exp = abap_false ).

    lo_client1->take_over( lo_client2 ).

    cl_abap_unit_assert=>assert_equals(
      act = lo_client1->is_request_sent( )
      exp = abap_true ).
    cl_abap_unit_assert=>assert_equals(
      act = lo_client1->mv_closed
      exp = abap_false ).

  ENDMETHOD.

ENDCLASS.
