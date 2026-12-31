CLASS zcl_abapgit_gui_page_commit DEFINITION
  PUBLIC
  INHERITING FROM zcl_abapgit_gui_component
  FINAL
  CREATE PRIVATE.

  PUBLIC SECTION.

    INTERFACES zif_abapgit_gui_event_handler.
    INTERFACES zif_abapgit_gui_renderable.
    INTERFACES zif_abapgit_gui_hotkeys.

    CLASS-METHODS create
      IMPORTING
        !ii_repo_online TYPE REF TO zif_abapgit_repo_online
        !io_stage       TYPE REF TO zcl_abapgit_stage
        !iv_sci_result  TYPE zif_abapgit_definitions=>ty_sci_result DEFAULT zif_abapgit_definitions=>c_sci_result-no_run
      RETURNING
        VALUE(ri_page)  TYPE REF TO zif_abapgit_gui_renderable
      RAISING
        zcx_abapgit_exception.
    "! The form alone, to be shown in a popup over the diff page or beside it
    "! @parameter iv_head | Commit of the remote the changes were reviewed against
    CLASS-METHODS create_embedded
      IMPORTING
        !ii_repo_online TYPE REF TO zif_abapgit_repo_online
        !io_stage       TYPE REF TO zcl_abapgit_stage
        !io_patch       TYPE REF TO zcl_abapgit_gui_page_patch
        !iv_head        TYPE zif_abapgit_git_definitions=>ty_sha1
        !is_commit      TYPE zif_abapgit_services_git=>ty_commit_fields OPTIONAL
      RETURNING
        VALUE(ro_form)  TYPE REF TO zcl_abapgit_gui_page_commit
      RAISING
        zcx_abapgit_exception.
    METHODS constructor
      IMPORTING
        !ii_repo_online TYPE REF TO zif_abapgit_repo_online
        !io_stage       TYPE REF TO zcl_abapgit_stage
        !io_patch       TYPE REF TO zcl_abapgit_gui_page_patch OPTIONAL
        !iv_head        TYPE zif_abapgit_git_definitions=>ty_sha1 OPTIONAL
        !is_commit      TYPE zif_abapgit_services_git=>ty_commit_fields OPTIONAL
        !iv_sci_result  TYPE zif_abapgit_definitions=>ty_sci_result DEFAULT zif_abapgit_definitions=>c_sci_result-no_run
      RAISING
        zcx_abapgit_exception.
    "! The embedded form is done, the page must no longer show it
    METHODS is_closed
      RETURNING
        VALUE(rv_yes) TYPE abap_bool.

  PROTECTED SECTION.
  PRIVATE SECTION.

    CONSTANTS:
      BEGIN OF c_id,
        committer       TYPE string VALUE 'committer',
        committer_name  TYPE string VALUE 'committer_name',
        committer_email TYPE string VALUE 'committer_email',
        message         TYPE string VALUE 'message',
        comment         TYPE string VALUE 'comment',
        body            TYPE string VALUE 'body',
        author          TYPE string VALUE 'author',
        author_name     TYPE string VALUE 'author_name',
        author_email    TYPE string VALUE 'author_email',
        new_branch_name TYPE string VALUE 'new_branch_name',
      END OF c_id.

    CONSTANTS:
      BEGIN OF c_event,
        commit         TYPE string VALUE 'commit',
        commit_patch   TYPE string VALUE 'commit_patch',
        adjust_message TYPE string VALUE 'adjust_message',
        switch_layout  TYPE string VALUE 'switch_commit_layout',
      END OF c_event.

    CONSTANTS c_form_id TYPE string VALUE 'commit-form'.

    DATA mo_form TYPE REF TO zcl_abapgit_html_form.
    DATA mo_form_data TYPE REF TO zcl_abapgit_string_map.
    DATA mo_form_util TYPE REF TO zcl_abapgit_html_form_utils.
    DATA mo_validation_log TYPE REF TO zcl_abapgit_string_map.
    DATA mo_settings TYPE REF TO zcl_abapgit_settings.
    DATA mi_repo_online TYPE REF TO zif_abapgit_repo_online.
    DATA mo_stage TYPE REF TO zcl_abapgit_stage.
    DATA mo_patch TYPE REF TO zcl_abapgit_gui_page_patch.
    DATA mt_stage TYPE zif_abapgit_definitions=>ty_stage_tt.
    DATA ms_commit TYPE zif_abapgit_services_git=>ty_commit_fields.
    DATA mv_sci_result TYPE zif_abapgit_definitions=>ty_sci_result.
    DATA mv_closed TYPE abap_bool.
    " The new branch this form has created. It is selected, a retry commits to it
    DATA mv_created_branch TYPE string.
    " The changes were reviewed against this commit, only it may become the parent
    DATA mv_reviewed_head TYPE zif_abapgit_git_definitions=>ty_sha1.
    " The remote has changed, but reading it again has not succeeded yet
    DATA mv_review_reason TYPE string.
    " The commit the push is based on, initial if it cannot be compared with the remote
    DATA mv_head TYPE zif_abapgit_git_definitions=>ty_sha1.
    " After an error it is not known whether the remote has accepted the push
    DATA mv_push_unclear TYPE abap_bool.

    METHODS commit
      IMPORTING
        !iv_continue    TYPE abap_bool
      RETURNING
        VALUE(rv_state) TYPE i
      RAISING
        zcx_abapgit_exception.
    METHODS create_new_branch
      RAISING
        zcx_abapgit_exception.
    METHODS note_head
      RAISING
        zcx_abapgit_exception.
    METHODS is_head_advanced
      RETURNING
        VALUE(rv_yes) TYPE abap_bool
      RAISING
        zcx_abapgit_exception.
    METHODS is_remote_unchanged
      RETURNING
        VALUE(rv_yes) TYPE abap_bool
      RAISING
        zcx_abapgit_exception.
    METHODS is_pushed_after_error
      IMPORTING
        !ix_error        TYPE REF TO zcx_abapgit_exception
      RETURNING
        VALUE(rv_pushed) TYPE abap_bool
      RAISING
        zcx_abapgit_exception.
    METHODS raise_not_committed
      IMPORTING
        !ix_error TYPE REF TO zcx_abapgit_exception
      RAISING
        zcx_abapgit_exception.
    METHODS review_again
      IMPORTING
        !iv_reason      TYPE string
      RETURNING
        VALUE(rv_state) TYPE i
      RAISING
        zcx_abapgit_exception.
    METHODS render_layout_switch
      IMPORTING
        !iv_side_by_side TYPE abap_bool
      RETURNING
        VALUE(rv_html)   TYPE string.
    METHODS render_stage_summary
      RETURNING
        VALUE(ri_html) TYPE REF TO zif_abapgit_html
      RAISING
        zcx_abapgit_exception.
    METHODS render_remote_changes
      RETURNING
        VALUE(ri_html) TYPE REF TO zif_abapgit_html.
    METHODS render_stage_details
      RETURNING
        VALUE(ri_html) TYPE REF TO zif_abapgit_html
      RAISING
        zcx_abapgit_exception.
    METHODS validate_form
      IMPORTING
        !io_form_data            TYPE REF TO zcl_abapgit_string_map
      RETURNING
        VALUE(ro_validation_log) TYPE REF TO zcl_abapgit_string_map
      RAISING
        zcx_abapgit_exception.
    METHODS switch_layout
      RAISING
        zcx_abapgit_exception.
    METHODS get_form_schema
      RETURNING
        VALUE(ro_form) TYPE REF TO zcl_abapgit_html_form
      RAISING
        zcx_abapgit_exception.
    METHODS get_defaults
      RAISING
        zcx_abapgit_exception.
    METHODS get_comment_default
      RETURNING
        VALUE(rv_text) TYPE string.
    METHODS get_comment_object
      IMPORTING
        !it_stage      TYPE zif_abapgit_definitions=>ty_stage_tt
      RETURNING
        VALUE(rv_text) TYPE string.
    METHODS get_comment_file
      IMPORTING
        !it_stage      TYPE zif_abapgit_definitions=>ty_stage_tt
      RETURNING
        VALUE(rv_text) TYPE string.
    METHODS branch_name_to_internal
      IMPORTING
        iv_branch_name            TYPE string
      RETURNING
        VALUE(rv_new_branch_name) TYPE string.
ENDCLASS.



CLASS zcl_abapgit_gui_page_commit IMPLEMENTATION.


  METHOD branch_name_to_internal.
    rv_new_branch_name = zcl_abapgit_git_branch_utils=>complete_heads_branch_name(
      zcl_abapgit_git_branch_utils=>normalize_branch_name( iv_branch_name ) ).
  ENDMETHOD.


  METHOD commit.

    DATA lx_error TYPE REF TO zcx_abapgit_exception.
    DATA lv_message TYPE string.
    DATA lv_review_reason TYPE string.

    " new branch fields not needed in commit data
    mo_form_data->strict( abap_false ).

    mo_form_data->to_abap( CHANGING cs_container = ms_commit ).

    REPLACE ALL OCCURRENCES
      OF cl_abap_char_utilities=>cr_lf
      IN ms_commit-body
      WITH cl_abap_char_utilities=>newline.

    IF mv_push_unclear = abap_true.
      IF is_remote_unchanged( ) = abap_false.
        rv_state = review_again( 'The previous commit may have been pushed' ).
        RETURN.
      ENDIF.
      mv_push_unclear = abap_false.
    ENDIF.

    create_new_branch( ).

    lv_message = 'Commit was successful'.
    CLEAR mv_head.
    TRY.
        note_head( ).
        IF mv_reviewed_head IS INITIAL OR mv_reviewed_head = mv_head.
          zcl_abapgit_services_git=>commit(
            is_commit         = ms_commit
            iv_save_committer = abap_true
            ii_repo_online    = mi_repo_online
            io_stage          = mo_stage ).
        ELSE.
          lv_review_reason = 'Nothing was committed'.
        ENDIF.
      CATCH zcx_abapgit_auth_required zcx_abapgit_cancel INTO lx_error.
        IF is_head_advanced( ) = abap_false.
          " Nothing was pushed. zcl_abapgit_gui asks for the credentials and repeats the event
          RAISE EXCEPTION lx_error.
        ENDIF.
        lv_message = |{ lv_message }, but then an error occurred: { lx_error->get_text( ) }|.
      CATCH zcx_abapgit_exception INTO lx_error.
        IF is_pushed_after_error( lx_error ) = abap_true.
          lv_message = |{ lv_message }, but then an error occurred: { lx_error->get_text( ) }|.
        ELSE.
          lv_review_reason = lx_error->get_text( ).
        ENDIF.
    ENDTRY.

    IF lv_review_reason IS NOT INITIAL.
      rv_state = review_again( lv_review_reason ).
      RETURN.
    ELSEIF lx_error IS BOUND.
      MESSAGE lv_message TYPE 'S' DISPLAY LIKE 'W'.
    ELSE.
      MESSAGE lv_message TYPE 'S'.
    ENDIF.

    rv_state = zcl_abapgit_gui=>c_event_state-go_back_to_bookmark.
    IF iv_continue = abap_true.
      " The push is complete: a refresh failure must not leave a retryable commit form
      mv_closed = abap_true.
      TRY.
          IF mo_patch->continue_patching( ms_commit ) = abap_true.
            rv_state = zcl_abapgit_gui=>c_event_state-re_render.
          ENDIF.
        CATCH zcx_abapgit_exception INTO lx_error.
          lv_message = |Commit was successful, but reading the remaining changes failed: { lx_error->get_text( ) }|.
          MESSAGE lv_message TYPE 'S' DISPLAY LIKE 'W'.
      ENDTRY.
    ENDIF.

  ENDMETHOD.


  METHOD constructor.

    super->constructor( ).

    mi_repo_online   = ii_repo_online.
    mo_stage         = io_stage.
    mo_patch         = io_patch.
    mv_reviewed_head = iv_head.
    ms_commit        = is_commit.
    mt_stage         = mo_stage->get_all( ).
    mv_sci_result    = iv_sci_result.

    " Get settings from DB
    mo_settings = zcl_abapgit_persist_factory=>get_settings( )->read( ).

    CREATE OBJECT mo_validation_log.
    CREATE OBJECT mo_form_data.
    mo_form = get_form_schema( ).
    mo_form_util = zcl_abapgit_html_form_utils=>create( mo_form ).

  ENDMETHOD.


  METHOD create.

    DATA lo_component TYPE REF TO zcl_abapgit_gui_page_commit.

    CREATE OBJECT lo_component
      EXPORTING
        ii_repo_online = ii_repo_online
        io_stage       = io_stage
        iv_sci_result  = iv_sci_result.

    ri_page = zcl_abapgit_gui_page_hoc=>create(
      iv_page_title      = 'Commit'
      ii_child_component = lo_component ).

  ENDMETHOD.


  METHOD create_embedded.

    ASSERT io_patch IS BOUND.

    CREATE OBJECT ro_form
      EXPORTING
        ii_repo_online = ii_repo_online
        io_stage       = io_stage
        io_patch       = io_patch
        iv_head        = iv_head
        is_commit      = is_commit.

  ENDMETHOD.


  METHOD create_new_branch.

    DATA lv_new_branch_name TYPE string.

    lv_new_branch_name = mo_form_data->get( c_id-new_branch_name ).
    IF lv_new_branch_name IS INITIAL.
      RETURN.
    ENDIF.

    IF mv_reviewed_head IS INITIAL.
      " The new branch starts here. If somebody pushes to it first, the stage is outdated
      mv_reviewed_head = mi_repo_online->get_current_remote( ).
    ENDIF.

    " creates a new branch and automatically switches to it
    lv_new_branch_name = branch_name_to_internal( lv_new_branch_name ).
    mi_repo_online->create_branch( lv_new_branch_name ).

    " A retry after an error must not create it again
    mv_created_branch = lv_new_branch_name.
    mo_form_data->set(
      iv_key = c_id-new_branch_name
      iv_val = '' ).

  ENDMETHOD.


  METHOD get_comment_default.

    rv_text = mo_settings->get_commitmsg_comment_default( ).

    IF rv_text IS INITIAL.
      RETURN.
    ENDIF.

    REPLACE '$FILE'   IN rv_text WITH get_comment_file( mt_stage ).
    REPLACE '$OBJECT' IN rv_text WITH get_comment_object( mt_stage ).

  ENDMETHOD.


  METHOD get_comment_file.

    DATA lv_count TYPE i.

    FIELD-SYMBOLS <ls_stage> LIKE LINE OF it_stage.

    lv_count = lines( it_stage ).

    IF lv_count = 1.
      " Just one file so we use the file name
      READ TABLE it_stage ASSIGNING <ls_stage> INDEX 1.
      ASSERT sy-subrc = 0.

      rv_text = <ls_stage>-file-filename.
    ELSE.
      " For multiple file we use the count instead
      rv_text = |{ lv_count } files|.
    ENDIF.

  ENDMETHOD.


  METHOD get_comment_object.

    DATA:
      lv_count TYPE i,
      ls_item  TYPE zif_abapgit_definitions=>ty_item,
      lt_items TYPE zif_abapgit_definitions=>ty_items_tt.

    FIELD-SYMBOLS <ls_stage> LIKE LINE OF it_stage.

    " Get objects
    LOOP AT it_stage ASSIGNING <ls_stage>.
      CLEAR ls_item.
      ls_item-obj_type = <ls_stage>-status-obj_type.
      ls_item-obj_name = <ls_stage>-status-obj_name.
      COLLECT ls_item INTO lt_items.
    ENDLOOP.

    lv_count = lines( lt_items ).

    IF lv_count = 1.
      " Just one object so we use the object name
      READ TABLE lt_items INTO ls_item INDEX 1.
      ASSERT sy-subrc = 0.

      CONCATENATE ls_item-obj_type ls_item-obj_name INTO rv_text SEPARATED BY space.
    ELSE.
      " For multiple objects we use the count instead
      rv_text = |{ lv_count } objects|.
    ENDIF.

  ENDMETHOD.


  METHOD get_defaults.

    zcl_abapgit_services_git=>get_commit_defaults(
      EXPORTING
        iv_url    = mi_repo_online->get_url( )
      CHANGING
        cs_commit = ms_commit ).

    ms_commit-comment = get_comment_default( ).

    " Committer
    mo_form_data->set(
      iv_key = c_id-committer_name
      iv_val = ms_commit-committer_name ).
    mo_form_data->set(
      iv_key = c_id-committer_email
      iv_val = ms_commit-committer_email ).

    mo_form_data->set(
      iv_key = c_id-author_name
      iv_val = ms_commit-author_name ).
    mo_form_data->set(
      iv_key = c_id-author_email
      iv_val = ms_commit-author_email ).

    " Message
    mo_form_data->set(
      iv_key = c_id-comment
      iv_val = ms_commit-comment ).

  ENDMETHOD.


  METHOD get_form_schema.

    DATA lv_commitmsg_comment_length TYPE i.
    DATA lv_button_text TYPE string.
    CONSTANTS lc_commitmsg_comment_min_len TYPE i VALUE 1.

    ro_form = zcl_abapgit_html_form=>create(
      iv_form_id   = c_form_id
      iv_help_page = 'https://docs.abapgit.org/guide-stage-commit.html' ).

    lv_commitmsg_comment_length = mo_settings->get_commitmsg_comment_length( ).

    ro_form->text(
      iv_name        = c_id-comment
      iv_label       = 'Comment'
      iv_required    = abap_true
      iv_min         = lc_commitmsg_comment_min_len
      iv_max         = lv_commitmsg_comment_length
      iv_placeholder = |Add a mandatory comment with max { lv_commitmsg_comment_length } characters|
    )->textarea(
      iv_name        = c_id-body
      iv_label       = 'Body'
      iv_rows        = 6
      iv_cols        = mo_settings->get_commitmsg_body_size( )
      iv_placeholder = 'Add an optional description...'
    )->text(
      iv_name        = c_id-committer_name
      iv_label       = 'Committer Name'
      iv_required    = abap_true
    )->text(
      iv_name        = c_id-committer_email
      iv_label       = 'Committer Email'
      iv_required    = abap_true ).

    IF mo_settings->get_commitmsg_hide_author( ) IS INITIAL.
      ro_form->text(
        iv_name        = c_id-author_name
        iv_label       = 'Author Name'
        iv_placeholder = 'Optionally, specify an author (same as committer by default)'
      )->text(
        iv_name        = c_id-author_email
        iv_label       = 'Author Email' ).
    ENDIF.

    ro_form->text(
      iv_name        = c_id-new_branch_name
      iv_label       = 'New Branch Name'
      iv_placeholder = 'Optionally, enter a new branch name for this commit'
      iv_condense    = abap_true ).


    ro_form->command(
      iv_label    = 'Commit'
      iv_cmd_type = zif_abapgit_html_form=>c_cmd_type-input_main
      iv_action   = c_event-commit ).

    IF mo_patch IS BOUND.
      ro_form->command(
        iv_label  = 'Commit and Continue'
        iv_action = c_event-commit_patch ).
    ENDIF.

    lv_button_text = zcl_abapgit_exit=>get_instance( )->enable_adjust_commit_message( mi_repo_online ).
    IF lv_button_text IS NOT INITIAL.
      ro_form->command(
        iv_label  = lv_button_text
        iv_action = c_event-adjust_message ).
    ENDIF.

    IF mo_patch IS BOUND.
      lv_button_text = 'Cancel'.
    ELSE.
      lv_button_text = 'Back'.
    ENDIF.
    ro_form->command(
      iv_label  = lv_button_text
      iv_action = zif_abapgit_definitions=>c_action-go_back ).

  ENDMETHOD.


  METHOD is_closed.
    rv_yes = mv_closed.
  ENDMETHOD.


  METHOD is_head_advanced.

    " The repository knows the new commit as soon as the push is complete
    rv_yes = boolc( mv_head IS NOT INITIAL AND mi_repo_online->get_current_remote( ) <> mv_head ).

  ENDMETHOD.


  METHOD is_pushed_after_error.

    " An error can also come after the remote has accepted the push, for example from an exit.
    " Returns false if the remote branch has changed, but it is not known by whom.
    " Raises the error if nothing was pushed

    DATA lv_unchanged TYPE abap_bool.

    IF mv_head IS INITIAL.
      raise_not_committed( ix_error ).
    ENDIF.

    TRY.
        rv_pushed = is_head_advanced( ).
        IF rv_pushed = abap_false.
          lv_unchanged = is_remote_unchanged( ).
        ENDIF.
      CATCH zcx_abapgit_exception.
        " Check again before the next push
        mv_push_unclear = abap_true.
        lv_unchanged = abap_true.
    ENDTRY.

    IF lv_unchanged = abap_true.
      raise_not_committed( ix_error ).
    ENDIF.

  ENDMETHOD.


  METHOD is_remote_unchanged.

    DATA ls_branch TYPE zif_abapgit_git_definitions=>ty_git_branch.

    ls_branch = zcl_abapgit_git_factory=>get_git_transport(
                                      )->branches( mi_repo_online->get_url( )
                                      )->find_by_name( mi_repo_online->get_selected_branch( ) ).
    rv_yes = boolc( ls_branch-sha1 = mv_head ).

  ENDMETHOD.


  METHOD note_head.

    " Otherwise the push is refused anyway
    IF mi_repo_online->get_selected_branch( ) CP zif_abapgit_git_definitions=>c_git_branch-heads
        AND mi_repo_online->get_selected_commit( ) IS INITIAL.
      mv_head = mi_repo_online->get_current_remote( ).
    ENDIF.

  ENDMETHOD.


  METHOD raise_not_committed.

    DATA lv_branch TYPE string.

    IF mv_created_branch IS INITIAL.
      RAISE EXCEPTION ix_error.
    ENDIF.

    lv_branch = zcl_abapgit_git_branch_utils=>get_display_name( mv_created_branch ).
    zcx_abapgit_exception=>raise(
      iv_text     = |{ ix_error->get_text( ) } (branch { lv_branch } was created and is now selected)|
      ix_previous = ix_error ).

  ENDMETHOD.


  METHOD render_layout_switch.

    DATA lv_text TYPE string.
    DATA lv_title TYPE string.
    DATA lv_js TYPE string.

    IF iv_side_by_side = abap_true.
      lv_text  = 'Over the Diff'.
      lv_title = 'Show this form over the diff (saved in your personal settings)'.
    ELSE.
      lv_text  = 'Side by Side'.
      lv_title = 'Show this form beside the diff (saved in your personal settings)'.
    ENDIF.

    " Submit the form, a plain link would lose what is entered
    lv_js = |submitSapeventForm(\{ \}, '{ c_event-switch_layout }', 'post', |
         && |document.getElementById('{ c_form_id }')); return false;|.

    rv_html = |<a href="#" class="layout-switch" data-sapevent="{ c_event-switch_layout }"|
           && | onclick="{ lv_js }" title="{ lv_title }">|
           && |{ zcl_abapgit_html=>icon( 'cog' ) } { lv_text }</a>|.

  ENDMETHOD.


  METHOD render_remote_changes.

    " Files changed on both sides: the commit replaces the change in the remote

    DATA lv_file TYPE string.
    DATA lv_text TYPE string.

    FIELD-SYMBOLS <ls_stage> LIKE LINE OF mt_stage.

    CREATE OBJECT ri_html TYPE zcl_abapgit_html.

    LOOP AT mt_stage ASSIGNING <ls_stage> WHERE status-rstate IS NOT INITIAL.
      lv_file = escape( val    = <ls_stage>-file-path && <ls_stage>-file-filename
                        format = cl_abap_format=>e_html_text ).
      IF <ls_stage>-method = zif_abapgit_definitions=>c_method-rm.
        lv_text = |Deletes { lv_file }, which has also changed in the remote|.
      ELSEIF <ls_stage>-status-rstate = zif_abapgit_definitions=>c_state-deleted.
        lv_text = |Restores { lv_file }, which was deleted in the remote|.
      ELSE.
        lv_text = |Overwrites changes made to { lv_file } in the remote|.
      ENDIF.
      ri_html->add( zcl_abapgit_gui_chunk_lib=>render_warning_banner( lv_text ) ).
    ENDLOOP.

  ENDMETHOD.


  METHOD render_stage_details.

    FIELD-SYMBOLS <ls_stage> LIKE LINE OF mt_stage.

    CREATE OBJECT ri_html TYPE zcl_abapgit_html.

    ri_html->add( '<table class="stage_tab">' ).
    ri_html->add( '<thead>' ).
    ri_html->add( '<tr>' ).
    ri_html->add( '<th colspan="3">Staged Files (See <a href="#top">Summary</a> Above)</th>' ).
    ri_html->add( '</tr>' ).
    ri_html->add( '</thead>' ).

    ri_html->add( '<tbody>' ).
    LOOP AT mt_stage ASSIGNING <ls_stage>.
      ri_html->add( '<tr>' ).
      ri_html->add( '<td>' ).
      ri_html->add( zcl_abapgit_gui_chunk_lib=>render_item_state(
        iv_lstate = <ls_stage>-status-lstate
        iv_rstate = <ls_stage>-status-rstate ) ).
      ri_html->add( '</td>' ).
      ri_html->add( '<td class="method">' ).
      ri_html->add( zcl_abapgit_stage=>method_description( <ls_stage>-method ) ).
      ri_html->add( '</td>' ).
      ri_html->add( '<td>' ).
      ri_html->add( <ls_stage>-file-path && <ls_stage>-file-filename ).
      ri_html->add( '</td>' ).
      ri_html->add( '</tr>' ).
    ENDLOOP.
    ri_html->add( '</tbody>' ).

    ri_html->add( '</table>' ).

  ENDMETHOD.


  METHOD render_stage_summary.

    DATA:
      BEGIN OF ls_sum,
        method TYPE string,
        count  TYPE i,
      END OF ls_sum,
      lt_sum LIKE STANDARD TABLE OF ls_sum WITH DEFAULT KEY.

    FIELD-SYMBOLS <ls_stage> LIKE LINE OF mt_stage.

    CREATE OBJECT ri_html TYPE zcl_abapgit_html.

    LOOP AT mt_stage ASSIGNING <ls_stage>.
      ls_sum-method = <ls_stage>-method.
      ls_sum-count  = 1.
      COLLECT ls_sum INTO lt_sum.
    ENDLOOP.

    ri_html->add( 'Stage Summary: ' ).

    READ TABLE lt_sum INTO ls_sum WITH TABLE KEY method = zif_abapgit_definitions=>c_method-add.
    IF sy-subrc = 0.
      ri_html->add( |<span class="diff_banner diff_ins" title="add">+ { ls_sum-count }</span>| ).
    ENDIF.
    READ TABLE lt_sum INTO ls_sum WITH TABLE KEY method = zif_abapgit_definitions=>c_method-rm.
    IF sy-subrc = 0.
      ri_html->add( |<span class="diff_banner diff_del" title="remove">- { ls_sum-count }</span>| ).
    ENDIF.
    READ TABLE lt_sum INTO ls_sum WITH TABLE KEY method = zif_abapgit_definitions=>c_method-ignore.
    IF sy-subrc = 0.
      ri_html->add( |<span class="diff_banner diff_upd" title="ignore">~ { ls_sum-count }</span>| ).
    ENDIF.

    IF lines( mt_stage ) = 1.
      ri_html->add( 'file' ).
    ELSE.
      ri_html->add( 'files' ).
    ENDIF.

    ri_html->add( '(See <a href="#stage-details">Details</a> Below)' ).

  ENDMETHOD.


  METHOD review_again.

    DATA lv_message TYPE string.

    lv_message = |{ iv_reason }. The remote branch has changed, please review the changes again|.

    IF mo_patch IS NOT BOUND.
      zcx_abapgit_exception=>raise( lv_message ).
    ENDIF.

    " Until the page shows the new state, the form must not commit. The refresh can fail
    " or ask for the credentials first, zcl_abapgit_gui then repeats the commit event
    mv_review_reason = iv_reason.
    mo_patch->refresh_from_remote( ).
    CLEAR mv_review_reason.
    mv_closed = abap_true.
    MESSAGE lv_message TYPE 'S' DISPLAY LIKE 'W'.
    rv_state = zcl_abapgit_gui=>c_event_state-re_render.

  ENDMETHOD.


  METHOD switch_layout.

    IF mo_patch IS NOT BOUND.
      RETURN.
    ENDIF.

    mo_patch->switch_form_layout( ).

  ENDMETHOD.


  METHOD validate_form.

    DATA: lt_branches        TYPE zif_abapgit_git_definitions=>ty_git_branch_list_tt,
          lv_new_branch_name TYPE string.

    ro_validation_log = mo_form_util->validate( io_form_data ).

    IF zcl_abapgit_utils=>is_valid_email( io_form_data->get( c_id-committer_email ) ) = abap_false.
      ro_validation_log->set(
        iv_key = c_id-committer_email
        iv_val = |Invalid email address| ).
    ENDIF.

    IF zcl_abapgit_utils=>is_valid_email( io_form_data->get( c_id-author_email ) ) = abap_false.
      ro_validation_log->set(
        iv_key = c_id-author_email
        iv_val = |Invalid email address| ).
    ENDIF.

    lv_new_branch_name = io_form_data->get( c_id-new_branch_name ).
    IF lv_new_branch_name IS NOT INITIAL.
      " check if branch already exists
      lt_branches = zcl_abapgit_git_factory=>get_git_transport(
                                          )->branches( mi_repo_online->get_url( )
                                          )->get_branches_only( ).
      READ TABLE lt_branches TRANSPORTING NO FIELDS WITH TABLE KEY name_key
        COMPONENTS name = branch_name_to_internal( lv_new_branch_name ).
      IF sy-subrc = 0.
        ro_validation_log->set(
          iv_key = c_id-new_branch_name
          iv_val = |Branch already exists| ).
      ENDIF.
    ENDIF.

  ENDMETHOD.


  METHOD zif_abapgit_gui_event_handler~on_event.
    DATA lv_comment           TYPE string.
    DATA lv_body              TYPE string.
    DATA li_exit              TYPE REF TO zif_abapgit_exit.

    IF mv_review_reason IS NOT INITIAL AND ii_event->mv_action <> c_event-switch_layout.
      IF ii_event->mv_action = c_event-commit OR ii_event->mv_action = c_event-commit_patch.
        rs_handled-state = review_again( mv_review_reason ).
      ENDIF.
      RETURN. " Going back leaves the outdated page
    ENDIF.

    IF mo_patch IS BOUND AND ii_event->mv_action = zif_abapgit_definitions=>c_action-go_back.
      " Also F3 and Escape, see zcl_abapgit_gui->back_graceful
      mv_closed = abap_true.
      rs_handled-state = zcl_abapgit_gui=>c_event_state-re_render.
      RETURN.
    ENDIF.

    mo_form_data = mo_form_util->normalize( ii_event->form_data( ) ).
    IF mv_created_branch IS NOT INITIAL
        AND branch_name_to_internal( mo_form_data->get( c_id-new_branch_name ) ) = mv_created_branch.
      " The same request again, after asking for the credentials
      mo_form_data->set(
        iv_key = c_id-new_branch_name
        iv_val = '' ).
    ENDIF.

    CASE ii_event->mv_action.
      WHEN c_event-switch_layout.
        switch_layout( ).
        CREATE OBJECT mo_validation_log. " The next commit validates again
        rs_handled-state = zcl_abapgit_gui=>c_event_state-re_render.
      WHEN c_event-adjust_message.
        lv_comment = mo_form_data->get( c_id-comment ).
        lv_body    = mo_form_data->get( c_id-body ).

        li_exit = zcl_abapgit_exit=>get_instance( ).
        li_exit->adjust_commit_message(
          EXPORTING
            ii_repo_online = mi_repo_online
            io_stage       = mo_stage
          CHANGING
            cv_comment     = lv_comment
            cv_body        = lv_body ).

        mo_form_data->set(
          iv_key = c_id-comment
          iv_val = lv_comment ).
        mo_form_data->set(
          iv_key = c_id-body
          iv_val = lv_body ).

        rs_handled-state = zcl_abapgit_gui=>c_event_state-re_render.
      WHEN c_event-commit OR c_event-commit_patch.
        IF ii_event->mv_action = c_event-commit_patch AND mo_patch IS NOT BOUND.
          zcx_abapgit_exception=>raise( 'Commit and Continue is only available on the Diff page' ).
        ENDIF.
        " Validate form entries before committing
        mo_validation_log = validate_form( mo_form_data ).

        IF mo_validation_log->is_empty( ) = abap_true.
          rs_handled-state = commit( boolc( ii_event->mv_action = c_event-commit_patch ) ).
        ELSE.
          rs_handled-state = zcl_abapgit_gui=>c_event_state-re_render.
        ENDIF.
      WHEN OTHERS.
        ASSERT 1 = 1.
    ENDCASE.

  ENDMETHOD.


  METHOD zif_abapgit_gui_hotkeys~get_hotkey_actions.

    DATA ls_hotkey LIKE LINE OF rt_hotkey_actions.

    IF mo_patch IS BOUND.
      ls_hotkey-ui_component = 'Commit'.
      ls_hotkey-description = 'Commit and Continue'.
      ls_hotkey-action = c_event-commit_patch.
      ls_hotkey-hotkey = '^Shift+Enter'.
      INSERT ls_hotkey INTO TABLE rt_hotkey_actions.
    ENDIF.

  ENDMETHOD.


  METHOD zif_abapgit_gui_renderable~render.

    register_handlers( ).

    IF mo_form_util->is_empty( mo_form_data ) = abap_true.
      get_defaults( ).
    ENDIF.

    CREATE OBJECT ri_html TYPE zcl_abapgit_html.

    IF mo_patch IS BOUND.
      ri_html->add( '<div id="top" class="commit-popup">' ).
    ELSE.
      ri_html->add( '<div class="repo">' ).
      ri_html->add( '<div id="top" class="paddings">' ).
      ri_html->add( zcl_abapgit_gui_chunk_lib=>render_repo_top(
        iv_show_commit = abap_false
        ii_repo        = mi_repo_online ) ).
      ri_html->add( '</div>' ).
    ENDIF.

    ri_html->add( '<div id="stage-summary" class="dialog w800px paddings">' ).
    IF mo_patch IS BOUND.
      ri_html->add( render_layout_switch( mo_patch->is_form_side_by_side( ) ) ).
    ENDIF.
    ri_html->add( render_stage_summary( ) ).
    IF mo_patch IS BOUND.
      ri_html->add( render_remote_changes( ) ).
    ENDIF.
    ri_html->add( '</div>' ).

    ri_html->add( mo_form->render(
      iv_form_class     = 'w800px'
      io_values         = mo_form_data
      io_validation_log = mo_validation_log ) ).

    ri_html->add( '<div id="stage-details" class="dialog w800px">' ).
    ri_html->add( render_stage_details( ) ).
    ri_html->add( '</div>' ).
    ri_html->add( '</div>' ).

  ENDMETHOD.
ENDCLASS.
