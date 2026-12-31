"! The Diff page of a repository that can be committed to, see zcl_abapgit_gui_page_diff
CLASS zcl_abapgit_gui_page_patch DEFINITION
  PUBLIC
  INHERITING FROM zcl_abapgit_gui_page_diff_base
  CREATE PUBLIC.

  PUBLIC SECTION.

    INTERFACES zif_abapgit_gui_diff_extra.

    CLASS-METHODS create
      IMPORTING
        !iv_key        TYPE zif_abapgit_persistence=>ty_repo-key
        !is_file       TYPE zif_abapgit_git_definitions=>ty_file OPTIONAL
        !is_object     TYPE zif_abapgit_definitions=>ty_item OPTIONAL
        !it_files      TYPE zif_abapgit_definitions=>ty_stage_tt OPTIONAL
        !iv_changed_by TYPE syuname OPTIONAL
        !iv_sci_result TYPE zif_abapgit_definitions=>ty_sci_result DEFAULT zif_abapgit_definitions=>c_sci_result-no_run
      RETURNING
        VALUE(ri_page) TYPE REF TO zif_abapgit_gui_renderable
      RAISING
        zcx_abapgit_exception.

    METHODS constructor
      IMPORTING
        !iv_key        TYPE zif_abapgit_persistence=>ty_repo-key
        !is_file       TYPE zif_abapgit_git_definitions=>ty_file OPTIONAL
        !is_object     TYPE zif_abapgit_definitions=>ty_item OPTIONAL
        !it_files      TYPE zif_abapgit_definitions=>ty_stage_tt OPTIONAL
        !iv_changed_by TYPE syuname OPTIONAL
        !iv_sci_result TYPE zif_abapgit_definitions=>ty_sci_result DEFAULT zif_abapgit_definitions=>c_sci_result-no_run
      RAISING
        zcx_abapgit_exception.

    METHODS continue_patching
      IMPORTING
        !is_commit            TYPE zif_abapgit_services_git=>ty_commit_fields
      RETURNING
        VALUE(rv_has_changes) TYPE abap_bool
      RAISING
        zcx_abapgit_exception.

    "! Read the remote again and keep the selection of unchanged lines
    METHODS refresh_from_remote
      RAISING
        zcx_abapgit_exception.

    "! Read the local objects again and keep the selection of unchanged lines
    METHODS refresh_from_local
      RAISING
        zcx_abapgit_exception.

    "! The commit form is shown beside the diff, not over it
    METHODS is_form_side_by_side
      RETURNING
        VALUE(rv_yes) TYPE abap_bool
      RAISING
        zcx_abapgit_exception.

    "! Show the commit form the other way and save this as personal setting
    METHODS switch_form_layout
      RAISING
        zcx_abapgit_exception.

    "! Show the form to commit the selected changes, in a popup over the diff or beside it
    "! @parameter iv_sci_result | Result of the code inspection the user has accepted
    METHODS open_commit_form
      IMPORTING
        !iv_sci_result TYPE zif_abapgit_definitions=>ty_sci_result
      RAISING
        zcx_abapgit_exception.

    CLASS-METHODS get_patch_data
      IMPORTING
        !iv_patch      TYPE string
      EXPORTING
        !ev_file_id    TYPE string
        !ev_line_index TYPE string
      RAISING
        zcx_abapgit_exception.

    METHODS:
      zif_abapgit_gui_event_handler~on_event REDEFINITION,
      zif_abapgit_gui_hotkeys~get_hotkey_actions REDEFINITION,
      zif_abapgit_gui_renderable~render REDEFINITION.

  PROTECTED SECTION.

    METHODS:
      add_menu_begin REDEFINITION,
      add_menu_end REDEFINITION,
      get_sci_result REDEFINITION,
      refresh REDEFINITION,
      register_handlers REDEFINITION.

  PRIVATE SECTION.

    CONSTANTS:
      BEGIN OF c_patch_actions,
        commit TYPE string VALUE 'patch_commit',
      END OF c_patch_actions .
    " Form field with the ids of all ticked lines and whole files
    CONSTANTS c_field_selected TYPE string VALUE 'selected' .
    " The files with the selection while the page is for review only
    DATA mt_kept_selection TYPE zif_abapgit_gui_diff=>ty_file_diffs .
    DATA mv_section_count TYPE i .
    DATA ms_object TYPE zif_abapgit_definitions=>ty_item.
    DATA mt_files TYPE zif_abapgit_definitions=>ty_stage_tt.
    DATA ms_commit TYPE zif_abapgit_services_git=>ty_commit_fields.
    " The commit of the remote the shown changes are based on
    DATA mv_reviewed_head TYPE zif_abapgit_git_definitions=>ty_sha1.
    " Bound while the commit form is open
    DATA mo_commit_form TYPE REF TO zcl_abapgit_gui_page_commit.
    DATA mi_repo_online TYPE REF TO zif_abapgit_repo_online .
    " Result of the last code inspection, valid for this check variant and the shown changes
    DATA mv_sci_result TYPE zif_abapgit_definitions=>ty_sci_result .
    DATA mv_sci_variant TYPE sci_chkv .
    " The findings, as long as the user has not decided to commit anyway
    DATA mi_findings TYPE REF TO zif_abapgit_gui_renderable .

    METHODS inspect_code
      RETURNING
        VALUE(ri_findings) TYPE REF TO zif_abapgit_gui_renderable
      RAISING
        zcx_abapgit_exception .
    METHODS reset_inspection .
    METHODS render_patch
      IMPORTING
        !ii_html      TYPE REF TO zif_abapgit_html
        !iv_file_id   TYPE string
        !iv_fstate    TYPE c
        !is_diff_line TYPE zif_abapgit_definitions=>ty_diff
        !iv_index     TYPE sy-tabix
      RAISING
        zcx_abapgit_exception .
    METHODS render_patch_head
      IMPORTING
        !ii_html TYPE REF TO zif_abapgit_html
        !is_diff TYPE zif_abapgit_gui_diff=>ty_file_diff .
    METHODS apply_selection
      IMPORTING
        !ii_event TYPE REF TO zif_abapgit_gui_event
      RAISING
        zcx_abapgit_exception .
    METHODS clear_selection
      RAISING
        zcx_abapgit_exception .
    CLASS-METHODS count_selected_lines
      IMPORTING
        !it_diff_files  TYPE zif_abapgit_gui_diff=>ty_file_diffs
      RETURNING
        VALUE(rv_count) TYPE i .
    METHODS select_whole_file
      IMPORTING
        !iv_file_id TYPE string
      RAISING
        zcx_abapgit_exception .
    METHODS stage_file
      IMPORTING
        !io_stage TYPE REF TO zcl_abapgit_stage
        !is_file  TYPE zif_abapgit_gui_diff=>ty_file_diff
      RAISING
        zcx_abapgit_exception .
    METHODS restore_patch_flags
      IMPORTING
        !it_diff_files_old TYPE zif_abapgit_gui_diff=>ty_file_diffs
      RAISING
        zcx_abapgit_exception .
    METHODS build_stage
      RETURNING
        VALUE(ro_stage) TYPE REF TO zcl_abapgit_stage
      RAISING
        zcx_abapgit_exception .
    CLASS-METHODS are_all_changes_selected
      IMPORTING
        !it_diff               TYPE zif_abapgit_definitions=>ty_diffs_tt
      RETURNING
        VALUE(rv_all_selected) TYPE abap_bool .
    CLASS-METHODS has_selectable_lines
      IMPORTING
        !is_diff             TYPE zif_abapgit_gui_diff=>ty_file_diff
      RETURNING
        VALUE(rv_selectable) TYPE abap_bool .
    "! Binary files and files without a changed line, for example empty ones
    CLASS-METHODS is_whole_file_selectable
      IMPORTING
        !is_diff             TYPE zif_abapgit_gui_diff=>ty_file_diff
      RETURNING
        VALUE(rv_selectable) TYPE abap_bool .
    METHODS set_line_selected
      IMPORTING
        !ii_diff      TYPE REF TO zif_abapgit_diff
        !is_diff_line TYPE zif_abapgit_definitions=>ty_diff
        !iv_selected  TYPE abap_bool
      RAISING
        zcx_abapgit_exception .
    METHODS get_diff_object
      IMPORTING
        !iv_file_id    TYPE string
      RETURNING
        VALUE(ri_diff) TYPE REF TO zif_abapgit_diff
      RAISING
        zcx_abapgit_exception .
    METHODS get_diff_line
      IMPORTING
        !ii_diff       TYPE REF TO zif_abapgit_diff
        !iv_line_index TYPE string
      RETURNING
        VALUE(rs_diff) TYPE zif_abapgit_definitions=>ty_diff
      RAISING
        zcx_abapgit_exception .
    CLASS-METHODS is_patch_line_possible
      IMPORTING
        !is_diff_line                    TYPE zif_abapgit_definitions=>ty_diff
      RETURNING
        VALUE(rv_is_patch_line_possible) TYPE abap_bool .
    METHODS render_lock_script
      RETURNING
        VALUE(ri_html) TYPE REF TO zif_abapgit_html
      RAISING
        zcx_abapgit_exception .
    METHODS render_scripts
      RETURNING
        VALUE(ri_html) TYPE REF TO zif_abapgit_html
      RAISING
        zcx_abapgit_exception .
ENDCLASS.



CLASS zcl_abapgit_gui_page_patch IMPLEMENTATION.


  METHOD add_menu_begin.

    io_menu->add(
        iv_txt   = c_action_texts-refresh_local
        iv_typ   = zif_abapgit_html=>c_action_type-dummy
        iv_act   = c_actions-refresh_local
        iv_id    = c_actions-refresh_local
        iv_title = c_action_titles-refresh_local ).

    io_menu->add(
        iv_txt   = c_action_texts-refresh_all
        iv_typ   = zif_abapgit_html=>c_action_type-dummy
        iv_act   = c_actions-refresh_all
        iv_id    = c_actions-refresh_all
        iv_title = c_action_titles-refresh_all ).

  ENDMETHOD.


  METHOD add_menu_end.

    io_menu->add( iv_txt = 'Commit'
                  iv_act = c_patch_actions-commit
                  iv_id  = c_patch_actions-commit
                  iv_typ = zif_abapgit_html=>c_action_type-dummy ).

    io_menu->add( iv_txt = 'Split/Unified'
                  iv_act = c_actions-toggle_unified
                  iv_id  = c_actions-toggle_unified
                  iv_typ = zif_abapgit_html=>c_action_type-dummy ).

    " Dummy links, the actions are sent with the selection in JS (based on ID)
    add_view_sub_menu(
      io_menu = io_menu
      iv_typ  = zif_abapgit_html=>c_action_type-dummy ).

    io_menu->add( iv_txt = 'Back'
                  iv_act = zif_abapgit_definitions=>c_action-go_back ).

  ENDMETHOD.


  METHOD apply_selection.

    DATA:
      lt_selected   TYPE string_table,
      lv_selected   LIKE LINE OF lt_selected,
      lv_file_id    TYPE string,
      lv_line_index TYPE string,
      li_diff       TYPE REF TO zif_abapgit_diff.

    IF is_review_only( ) = abap_true.
      RETURN. " The page has no checkboxes, the selection is kept
    ENDIF.

    " The page always sends all ticked lines, they replace the earlier selection
    clear_selection( ).

    SPLIT ii_event->form_data( )->get( c_field_selected ) AT ',' INTO TABLE lt_selected.

    LOOP AT lt_selected INTO lv_selected.

      IF lv_selected CP 'patch_whole_*'.
        select_whole_file( substring_after( val = lv_selected
                                            sub = 'patch_whole_' ) ).
        CONTINUE.
      ENDIF.

      get_patch_data(
        EXPORTING
          iv_patch      = lv_selected
        IMPORTING
          ev_file_id    = lv_file_id
          ev_line_index = lv_line_index ).

      li_diff = get_diff_object( lv_file_id ).

      set_line_selected(
        ii_diff      = li_diff
        is_diff_line = get_diff_line( ii_diff       = li_diff
                                      iv_line_index = lv_line_index )
        iv_selected  = abap_true ).

    ENDLOOP.

  ENDMETHOD.


  METHOD are_all_changes_selected.

    FIELD-SYMBOLS <ls_diff> LIKE LINE OF it_diff.

    rv_all_selected = abap_true.

    LOOP AT it_diff ASSIGNING <ls_diff> WHERE patch_flag = abap_false.
      IF is_patch_line_possible( <ls_diff> ) = abap_true.
        rv_all_selected = abap_false.
        RETURN.
      ENDIF.
    ENDLOOP.

  ENDMETHOD.


  METHOD build_stage.

    " Always a new stage: files deselected since the last one must not stay in it
    FIELD-SYMBOLS <ls_diff_file> LIKE LINE OF mt_diff_files.

    IF is_review_only( ) = abap_true.
      zcx_abapgit_exception=>raise( |Switch off the "Ignore" options in the View menu to commit changes| ).
    ENDIF.

    CREATE OBJECT ro_stage.

    LOOP AT mt_diff_files ASSIGNING <ls_diff_file>.
      stage_file(
        io_stage = ro_stage
        is_file  = <ls_diff_file> ).
    ENDLOOP.

    IF ro_stage->count( ) = 0.
      zcx_abapgit_exception=>raise( |Nothing selected| ).
    ENDIF.

  ENDMETHOD.


  METHOD clear_selection.

    DATA lt_diff TYPE zif_abapgit_definitions=>ty_diffs_tt.

    FIELD-SYMBOLS <ls_diff_file> LIKE LINE OF mt_diff_files.
    FIELD-SYMBOLS <ls_diff> LIKE LINE OF lt_diff.

    LOOP AT mt_diff_files ASSIGNING <ls_diff_file>.
      CLEAR <ls_diff_file>-selected.
      IF <ls_diff_file>-o_diff IS NOT BOUND.
        CONTINUE.
      ENDIF.
      lt_diff = <ls_diff_file>-o_diff->get( ).
      LOOP AT lt_diff ASSIGNING <ls_diff> WHERE patch_flag = abap_true.
        set_line_selected(
          ii_diff      = <ls_diff_file>-o_diff
          is_diff_line = <ls_diff>
          iv_selected  = abap_false ).
      ENDLOOP.
    ENDLOOP.

  ENDMETHOD.


  METHOD constructor.

    DATA ls_file LIKE LINE OF mt_files.

    super->constructor(
      iv_key        = iv_key
      is_file       = is_file
      is_object     = is_object
      it_files      = it_files
      iv_changed_by = iv_changed_by ).

    IF mi_repo->is_offline( ) = abap_true.
      zcx_abapgit_exception=>raise( |Patching is only possible for online repositories.| ).
    ENDIF.

* access "me" after the super constructor has been called
    mi_extra = me.

    mi_repo_online ?= mi_repo.
    mv_reviewed_head = mi_repo_online->get_current_remote( ).
    mv_sci_result = iv_sci_result.
    mv_sci_variant = mi_repo->get_local_settings( )-code_inspector_check_variant.
    ms_object = is_object.
    mt_files = it_files.
    IF is_file IS NOT INITIAL.
      " Use the file filter so a fully committed or deleted file disappears from the diff
      ls_file-file = is_file.
      INSERT ls_file INTO TABLE mt_files.
    ENDIF.

  ENDMETHOD.


  METHOD continue_patching.

    " Rebuild against the pushed HEAD; old line numbers and selections are no longer valid
    CLEAR mt_kept_selection.
    ms_commit = is_commit.
    CLEAR: ms_commit-comment, ms_commit-body.
    reset_inspection( ).
    refresh_full( ).
    calculate_diff(
      is_object = ms_object
      it_files  = mt_files ).
    mv_reviewed_head = mi_repo_online->get_current_remote( ).
    rv_has_changes = boolc( mt_diff_files IS NOT INITIAL ).

  ENDMETHOD.


  METHOD count_selected_lines.

    DATA lt_diff TYPE zif_abapgit_definitions=>ty_diffs_tt.

    FIELD-SYMBOLS <ls_diff_file> LIKE LINE OF it_diff_files.

    LOOP AT it_diff_files ASSIGNING <ls_diff_file>.
      IF <ls_diff_file>-selected = abap_true.
        rv_count = rv_count + 1.
      ENDIF.
      IF <ls_diff_file>-o_diff IS NOT BOUND.
        CONTINUE.
      ENDIF.
      lt_diff = <ls_diff_file>-o_diff->get( ).
      LOOP AT lt_diff TRANSPORTING NO FIELDS WHERE patch_flag = abap_true.
        rv_count = rv_count + 1.
      ENDLOOP.
    ENDLOOP.

  ENDMETHOD.


  METHOD create.

    DATA lo_component TYPE REF TO zcl_abapgit_gui_page_patch.

    CREATE OBJECT lo_component
      EXPORTING
        iv_key        = iv_key
        is_file       = is_file
        is_object     = is_object
        it_files      = it_files
        iv_changed_by = iv_changed_by
        iv_sci_result = iv_sci_result.

    ri_page = zcl_abapgit_gui_page_hoc=>create(
      iv_page_title         = 'Diff'
      iv_page_layout        = get_page_layout( )
      ii_page_menu_provider = lo_component
      ii_child_component    = lo_component ).

  ENDMETHOD.


  METHOD get_sci_result.

    rv_sci_result = mv_sci_result.

  ENDMETHOD.


  METHOD get_diff_line.

    DATA: lt_diff       TYPE zif_abapgit_definitions=>ty_diffs_tt,
          lv_line_index TYPE sy-tabix.


    lv_line_index = iv_line_index.
    lt_diff = ii_diff->get( ).

    READ TABLE lt_diff INTO rs_diff
                       INDEX lv_line_index.
    IF sy-subrc <> 0.
      zcx_abapgit_exception=>raise( |Invalid line index { lv_line_index }| ).
    ENDIF.

  ENDMETHOD.


  METHOD get_diff_object.

    FIELD-SYMBOLS: <ls_diff_file> LIKE LINE OF mt_diff_files.

    READ TABLE mt_diff_files ASSIGNING <ls_diff_file> WITH KEY id = iv_file_id.
    IF sy-subrc <> 0.
      zcx_abapgit_exception=>raise( |Invalid file { iv_file_id }| ).
    ENDIF.

    " Checked here too, the page does not offer them
    IF has_selectable_lines( <ls_diff_file> ) = abap_false.
      zcx_abapgit_exception=>raise( |Changes in { <ls_diff_file>-filename } cannot be selected| ).
    ENDIF.

    ri_diff = <ls_diff_file>-o_diff.

  ENDMETHOD.


  METHOD get_patch_data.

    DATA: lv_section TYPE string.

    CLEAR: ev_file_id, ev_line_index.

    FIND FIRST OCCURRENCE OF REGEX `patch_line` && `_(.*)_(\d)+_(\d+)`
         IN iv_patch
         SUBMATCHES ev_file_id lv_section ev_line_index ##REGEX_POSIX.
    IF sy-subrc <> 0.
      zcx_abapgit_exception=>raise( |Invalid patch| ).
    ENDIF.

  ENDMETHOD.


  METHOD has_selectable_lines.

    DATA ls_stats TYPE zif_abapgit_definitions=>ty_count.

    " Files changed only in the remote are someone else's changes, committing them would undo these
    IF is_diff-fstate = c_fstate-remote OR is_diff-o_diff IS NOT BOUND.
      RETURN.
    ENDIF.

    ls_stats = is_diff-o_diff->stats( ).
    rv_selectable = boolc( ls_stats-insert + ls_stats-delete + ls_stats-update > 0 ).

  ENDMETHOD.


  METHOD inspect_code.

    " Returns the page with the findings, or nothing if the user can commit

    DATA ls_settings TYPE zif_abapgit_persistence=>ty_repo-local_settings.

    ls_settings = mi_repo->get_local_settings( ).

    IF ls_settings-code_inspector_check_variant <> mv_sci_variant.
      reset_inspection( ).
      mv_sci_variant = ls_settings-code_inspector_check_variant.
    ELSEIF ls_settings-block_commit = abap_true
        AND mv_sci_result = zif_abapgit_definitions=>c_sci_result-failed.
      reset_inspection( ). " Commits were not blocked when the user accepted the errors
    ENDIF.

    IF mv_sci_variant IS INITIAL OR mv_sci_result <> zif_abapgit_definitions=>c_sci_result-no_run.
      RETURN.
    ENDIF.

    IF mi_findings IS NOT BOUND.
      " An inspection that fails raises an exception, it must not count as passed
      mi_findings = zcl_abapgit_gui_page_code_insp=>create(
        ii_repo                 = mi_repo
        io_patch                = me
        iv_check_variant        = mv_sci_variant
        iv_skip_when_no_results = abap_true ).
    ENDIF.

    IF mi_findings IS NOT BOUND.
      mv_sci_result = zif_abapgit_definitions=>c_sci_result-passed.
    ENDIF.

    ri_findings = mi_findings.

  ENDMETHOD.


  METHOD is_patch_line_possible.

    IF is_diff_line-result = zif_abapgit_definitions=>c_diff-update
    OR is_diff_line-result = zif_abapgit_definitions=>c_diff-insert
    OR is_diff_line-result = zif_abapgit_definitions=>c_diff-delete.
      rv_is_patch_line_possible = abap_true.
    ENDIF.

  ENDMETHOD.


  METHOD is_whole_file_selectable.

    rv_selectable = boolc( is_diff-fstate <> c_fstate-remote AND has_selectable_lines( is_diff ) = abap_false ).

  ENDMETHOD.


  METHOD is_form_side_by_side.

    DATA lo_settings TYPE REF TO zcl_abapgit_settings.

    lo_settings = zcl_abapgit_persist_factory=>get_settings( )->read( ).
    rv_yes = boolc( lo_settings->get_commit_form( ) = zcl_abapgit_settings=>c_commit_form-side_by_side ).

  ENDMETHOD.


  METHOD switch_form_layout.

    DATA lo_settings TYPE REF TO zcl_abapgit_settings.
    DATA ls_user_settings TYPE zif_abapgit_persist_user=>ty_s_user_settings.

    lo_settings = zcl_abapgit_persist_factory=>get_settings( )->read( ).
    ls_user_settings = lo_settings->get_user_settings( ).

    IF is_form_side_by_side( ) = abap_true.
      ls_user_settings-commit_form = zcl_abapgit_settings=>c_commit_form-overlay.
    ELSE.
      ls_user_settings-commit_form = zcl_abapgit_settings=>c_commit_form-side_by_side.
    ENDIF.

    " Only the personal settings, the global ones can have been changed by others
    zcl_abapgit_persist_factory=>get_user( )->set_settings( ls_user_settings ).
    lo_settings->set_commit_form( ls_user_settings-commit_form ).

  ENDMETHOD.


  METHOD open_commit_form.

    mo_commit_form = zcl_abapgit_gui_page_commit=>create_embedded(
      ii_repo_online = mi_repo_online
      io_stage       = build_stage( )
      io_patch       = me
      iv_head        = mv_reviewed_head
      is_commit      = ms_commit ).

    mv_sci_result = iv_sci_result.
    CLEAR mi_findings.

  ENDMETHOD.


  METHOD refresh.

    DATA lt_diff_files_old LIKE mt_diff_files.

    IF mt_kept_selection IS INITIAL.
      lt_diff_files_old = mt_diff_files.
    ELSE.
      lt_diff_files_old = mt_kept_selection.
    ENDIF.

    reset_inspection( ).
    super->refresh( iv_action ).
    mv_reviewed_head = mi_repo_online->get_current_remote( ).

    IF is_review_only( ) = abap_true.
      mt_kept_selection = lt_diff_files_old.
    ELSE.
      CLEAR mt_kept_selection.
      restore_patch_flags( lt_diff_files_old ).
    ENDIF.

  ENDMETHOD.


  METHOD refresh_from_local.
    refresh( c_actions-refresh_local ).
  ENDMETHOD.


  METHOD refresh_from_remote.
    refresh( c_actions-refresh_all ).
  ENDMETHOD.


  METHOD register_handlers.

    " While the commit form is open, only the form reacts
    IF mo_commit_form IS NOT BOUND.
      super->register_handlers( ).
    ENDIF.

  ENDMETHOD.


  METHOD render_patch.

    ii_html->add( |<td class="patch">| ).

    IF iv_fstate <> c_fstate-remote
        AND is_review_only( ) = abap_false
        AND is_patch_line_possible( is_diff_line ) = abap_true.
      ii_html->add_checkbox(
        iv_id      = |patch_line_{ iv_file_id }_{ mv_section_count }_{ iv_index }|
        iv_checked = is_diff_line-patch_flag ).
    ENDIF.

    ii_html->add( |</td>| ).

  ENDMETHOD.


  METHOD render_patch_head.

    ii_html->add( |<th class="patch">| ).
    IF is_review_only( ) = abap_false.
      IF has_selectable_lines( is_diff ) = abap_true.
        ii_html->add_checkbox( |patch_file_{ is_diff-id }| ).
      ELSEIF is_whole_file_selectable( is_diff ) = abap_true.
        ii_html->add_checkbox(
          iv_id      = |patch_whole_{ is_diff-id }|
          iv_checked = is_diff-selected ).
      ENDIF.
    ENDIF.
    ii_html->add( '</th>' ).

  ENDMETHOD.


  METHOD render_lock_script.

    CREATE OBJECT ri_html TYPE zcl_abapgit_html.
    ri_html->set_title( 'lock_page' ).
    ri_html->add( 'lockPageBesidePopup();' ).

  ENDMETHOD.


  METHOD render_scripts.

    CREATE OBJECT ri_html TYPE zcl_abapgit_html.

    ri_html->set_title( cl_abap_typedescr=>describe_by_object_ref( me )->get_relative_name( ) ).
    ri_html->add( 'preparePatch();' ).
    ri_html->add( 'registerPatchActions();' ).

  ENDMETHOD.


  METHOD reset_inspection.

    mv_sci_result = zif_abapgit_definitions=>c_sci_result-no_run.
    CLEAR mi_findings.

  ENDMETHOD.


  METHOD restore_patch_flags.

    DATA:
      lt_diff_old TYPE zif_abapgit_definitions=>ty_diffs_tt,
      lv_dropped  TYPE i,
      lv_message  TYPE string.

    FIELD-SYMBOLS:
      <ls_diff_file>     LIKE LINE OF mt_diff_files,
      <ls_diff_file_old> LIKE LINE OF it_diff_files_old,
      <ls_diff_old>      TYPE zif_abapgit_definitions=>ty_diff.

    LOOP AT mt_diff_files ASSIGNING <ls_diff_file>.

      READ TABLE it_diff_files_old ASSIGNING <ls_diff_file_old>
                                   WITH KEY secondary
                                   COMPONENTS path     = <ls_diff_file>-path
                                              filename = <ls_diff_file>-filename.
      IF sy-subrc <> 0.
        CONTINUE. " e.g. new objects
      ENDIF.

      IF <ls_diff_file_old>-selected = abap_true.
        <ls_diff_file>-selected = boolc(
          is_whole_file_selectable( <ls_diff_file> ) = abap_true
          AND <ls_diff_file>-local_data = <ls_diff_file_old>-local_data
          AND <ls_diff_file>-remote_data = <ls_diff_file_old>-remote_data
          AND <ls_diff_file>-lstate = <ls_diff_file_old>-lstate
          AND <ls_diff_file>-rstate = <ls_diff_file_old>-rstate ).
        CONTINUE.
      ENDIF.

      IF <ls_diff_file_old>-o_diff IS NOT BOUND OR has_selectable_lines( <ls_diff_file> ) = abap_false.
        CONTINUE. " e.g. binary files, or now changed only in the remote
      ENDIF.

      IF <ls_diff_file_old>-lstate <> <ls_diff_file>-lstate.
        CONTINUE. " e.g. an emptied file is now deleted
      ENDIF.

      lt_diff_old = <ls_diff_file_old>-o_diff->get( ).

      LOOP AT lt_diff_old ASSIGNING <ls_diff_old>
                          WHERE patch_flag = abap_true.

        <ls_diff_file>-o_diff->set_patch_by_old_diff(
            is_diff_old   = <ls_diff_old>
            iv_patch_flag = abap_true ).

      ENDLOOP.

    ENDLOOP.

    lv_dropped = count_selected_lines( it_diff_files_old ) - count_selected_lines( mt_diff_files ).
    IF lv_dropped > 0.
      lv_message = |{ lv_dropped } selected line(s) or file(s) changed and are no longer selected|.
      MESSAGE lv_message TYPE 'S' DISPLAY LIKE 'W'.
    ENDIF.

  ENDMETHOD.


  METHOD select_whole_file.

    FIELD-SYMBOLS <ls_diff_file> LIKE LINE OF mt_diff_files.

    READ TABLE mt_diff_files ASSIGNING <ls_diff_file> WITH KEY id = iv_file_id.
    IF sy-subrc <> 0.
      zcx_abapgit_exception=>raise( |Invalid file { iv_file_id }| ).
    ENDIF.

    " Checked here too, the page does not offer them
    IF is_whole_file_selectable( <ls_diff_file> ) = abap_false.
      zcx_abapgit_exception=>raise( |{ <ls_diff_file>-filename } cannot be selected as a whole| ).
    ENDIF.

    <ls_diff_file>-selected = abap_true.

  ENDMETHOD.


  METHOD set_line_selected.

    DATA lv_line TYPE i.

    CASE is_diff_line-result.
      WHEN zif_abapgit_definitions=>c_diff-update
        OR zif_abapgit_definitions=>c_diff-insert.

        lv_line = is_diff_line-new_num.
        ii_diff->set_patch_new( iv_line_new   = lv_line
                                iv_patch_flag = iv_selected ).

      WHEN zif_abapgit_definitions=>c_diff-delete.

        lv_line = is_diff_line-old_num.
        ii_diff->set_patch_old( iv_line_old   = lv_line
                                iv_patch_flag = iv_selected ).

    ENDCASE.

  ENDMETHOD.


  METHOD stage_file.

    DATA: lt_diff          TYPE zif_abapgit_definitions=>ty_diffs_tt,
          ls_status        TYPE zif_abapgit_definitions=>ty_result,
          lv_data          TYPE xstring,
          lv_all_selected  TYPE abap_bool,
          lo_git_add_patch TYPE REF TO zcl_abapgit_git_add_patch.

    IF is_file-selected = abap_true.
      lv_all_selected = abap_true.
    ELSEIF is_file-o_diff IS BOUND.
      lt_diff = is_file-o_diff->get( ).
      READ TABLE lt_diff TRANSPORTING NO FIELDS WITH KEY patch_flag = abap_true.
      IF sy-subrc <> 0.
        RETURN.
      ENDIF.
      lv_all_selected = are_all_changes_selected( lt_diff ).
    ELSE.
      RETURN.
    ENDIF.

    ls_status-obj_type = is_file-obj_type.
    ls_status-obj_name = is_file-obj_name.
    ls_status-rstate   = is_file-rstate.
    ls_status-lstate   = zif_abapgit_definitions=>c_state-modified.
    IF lv_all_selected = abap_true.
      ls_status-lstate = is_file-lstate.
    ENDIF.

    IF ls_status-lstate = zif_abapgit_definitions=>c_state-deleted.
      io_stage->rm(
        iv_path     = is_file-path
        is_status   = ls_status
        iv_filename = is_file-filename ).
      RETURN.
    ENDIF.

    IF lv_all_selected = abap_true.
      lv_data = is_file-local_data.
    ELSE.
      CREATE OBJECT lo_git_add_patch
        EXPORTING
          it_diff = lt_diff
          iv_new  = is_file-local_data
          iv_old  = is_file-remote_data.
      lv_data = lo_git_add_patch->get_patch_binary( ).
    ENDIF.

    io_stage->add(
      iv_path     = is_file-path
      iv_filename = is_file-filename
      is_status   = ls_status
      iv_data     = lv_data ).

  ENDMETHOD.


  METHOD zif_abapgit_gui_diff_extra~insert_nav.

    " add beacon at beginning of file
    rv_insert_nav = abap_true.

  ENDMETHOD.


  METHOD zif_abapgit_gui_diff_extra~render_beacon_begin_of_row.

    mv_section_count = mv_section_count + 1.

    ii_html->add( |<th class="patch">| ).
    IF has_selectable_lines( is_diff ) = abap_true AND is_review_only( ) = abap_false.
      ii_html->add_checkbox( |patch_section_{ is_diff-id }_{ mv_section_count }| ).
    ENDIF.
    ii_html->add( '</th>' ).

  ENDMETHOD.


  METHOD zif_abapgit_gui_diff_extra~render_diff_head_after_state.

    DATA: lv_act_id TYPE string.

    lv_act_id = |{ c_actions-refresh_local_object }_{ is_diff-obj_type }_{ is_diff-obj_name }|.

    IF is_diff-obj_type IS NOT INITIAL AND is_diff-obj_name IS NOT INITIAL.
      " Dummy link is handled in JS (based on ID)
      ii_html->add( '<span class="repo_name">' ).
      ii_html->add_a( iv_txt   = ii_html->icon( iv_name  = 'redo-alt-solid'
                                                iv_class = 'pad-sides'
                                                iv_hint  = 'Local refresh of this object' )
                      iv_id    = lv_act_id
                      iv_act   = lv_act_id
                      iv_typ   = zif_abapgit_html=>c_action_type-dummy
                      iv_class = |url| ).
      ii_html->add( '</span>' ).
    ENDIF.

  ENDMETHOD.


  METHOD zif_abapgit_gui_diff_extra~render_binary.

    IF is_whole_file_selectable( is_diff ) = abap_false OR is_review_only( ) = abap_true.
      RETURN.
    ENDIF.

    ii_html->add( '<br><span class="cursor-pointer">' ).
    ii_html->add_checkbox(
      iv_id      = |patch_whole_{ is_diff-id }|
      iv_checked = is_diff-selected ).
    ii_html->add( 'Select the whole file' ).
    ii_html->add( '</span>' ).

  ENDMETHOD.


  METHOD zif_abapgit_gui_diff_extra~render_line_begin_of_row.

    render_patch( ii_html      = ii_html
                  iv_file_id   = iv_file_id
                  iv_fstate    = iv_fstate
                  is_diff_line = is_diff_line
                  iv_index     = iv_index ).

  ENDMETHOD.


  METHOD zif_abapgit_gui_diff_extra~render_table_head_begin_of_row.

    render_patch_head( ii_html = ii_html
                       is_diff = is_diff ).

  ENDMETHOD.


  METHOD zif_abapgit_gui_event_handler~on_event.

    CASE ii_event->mv_action.
      WHEN c_patch_actions-commit.

        apply_selection( ii_event ).
        build_stage( ). " Nothing to inspect if this is not possible

        rs_handled-page = inspect_code( ).
        IF rs_handled-page IS BOUND.
          rs_handled-state = zcl_abapgit_gui=>c_event_state-new_page.
        ELSE.
          open_commit_form( mv_sci_result ).
          rs_handled-state = zcl_abapgit_gui=>c_event_state-re_render.
        ENDIF.

      WHEN OTHERS.

        IF is_refresh( ii_event->mv_action ) = abap_true.

          apply_selection( ii_event ).
          refresh( ii_event->mv_action ).
          rs_handled-state = zcl_abapgit_gui=>c_event_state-re_render.

        ELSE.

          IF ii_event->mv_action CP 'toggle_*'. " View options, they render the page again
            apply_selection( ii_event ).
          ENDIF.

          rs_handled = super->zif_abapgit_gui_event_handler~on_event( ii_event ).

        ENDIF.

    ENDCASE.

  ENDMETHOD.


  METHOD zif_abapgit_gui_hotkeys~get_hotkey_actions.

    DATA ls_hotkey_action LIKE LINE OF rt_hotkey_actions.

    ls_hotkey_action-ui_component = 'Diff'.

    ls_hotkey_action-description = |Commit|.
    ls_hotkey_action-action      = |commitPatch|.
    ls_hotkey_action-hotkey      = |c|.
    INSERT ls_hotkey_action INTO TABLE rt_hotkey_actions.

    ls_hotkey_action-description = |Refresh Local|.
    ls_hotkey_action-action      = |refreshLocal|.
    ls_hotkey_action-hotkey      = |r|.
    INSERT ls_hotkey_action INTO TABLE rt_hotkey_actions.

    ls_hotkey_action-description = |Refresh All|.
    ls_hotkey_action-action      = |refreshAll|.
    ls_hotkey_action-hotkey      = |a|.
    INSERT ls_hotkey_action INTO TABLE rt_hotkey_actions.

    ls_hotkey_action-description = |Toggle Split/Unified|.
    ls_hotkey_action-action      = |toggleUnified|.
    ls_hotkey_action-hotkey      = |u|.
    INSERT ls_hotkey_action INTO TABLE rt_hotkey_actions.

    ls_hotkey_action-description = |Toggle Hidden Characters|.
    ls_hotkey_action-action      = |toggleHiddenChars|.
    ls_hotkey_action-hotkey      = |h|.
    INSERT ls_hotkey_action INTO TABLE rt_hotkey_actions.

  ENDMETHOD.


  METHOD zif_abapgit_gui_renderable~render.

    DATA lv_side_by_side TYPE abap_bool.

    IF mo_commit_form IS BOUND AND mo_commit_form->is_closed( ) = abap_true.
      CLEAR mo_commit_form.
    ENDIF.

    CLEAR mv_section_count.

    IF mo_commit_form IS BOUND.
      lv_side_by_side = is_form_side_by_side( ).
    ENDIF.
    IF lv_side_by_side = abap_true.
      " Before the other scripts, they restore the scroll position of the narrower page
      register_deferred_script( render_lock_script( ) ).
    ENDIF.

    ri_html = super->zif_abapgit_gui_renderable~render( ).

    register_deferred_script( render_scripts( ) ).

    IF mo_commit_form IS BOUND.
      ri_html->add( zcl_abapgit_gui_in_page_modal=>create(
        ii_child        = mo_commit_form
        iv_side_by_side = lv_side_by_side ) ).
    ENDIF.

  ENDMETHOD.
ENDCLASS.
