/**
 * deepclause_mi.pl - Meta-interpreter for DeepClause SDK
 * 
 * The simplified meta-interpreter that handles:
 * - task/1 and task/N predicates (agent loops)
 * - exec/2 predicate (external tool calls)
 * - Memory predicates (system, user) - now backtrackable via state
 * - Output predicates (answer, yield, log)
 * - Parameter handling
 * 
 * Key design decisions:
 * - No @-predicates - all LLM interaction via task()
 * - Cooperative execution via engine yields
 * - BACKTRACKABLE MEMORY via state threading (no external dynamic predicates)
 * - State = state{memory: [...], params: {...}}
 */

:- module(deepclause_mi, [
    parse_dml/5,
    create_engine/6,
    step_engine/4,
    destroy_engine/1,
    % Frame predicates (M0: reentrant, frame-aware execution)
    create_frame/6,
    create_frame_raw/5,
    step_frame/4,
    end_frame/1,
    frame_info/4,
    default_frame/2,
    % REPL session and query mode (M1)
    create_session/4,
    clear_session/1,
    destroy_session/1,
    load_code/3,
    repl_initial_state/3,
    query_start/5,
    repl_solve/4,
    collect_bindings/2,
    repl_listing/2,
    repl_listing/3,
    repl_reserved/1,
    % Freeze lock and export (M2)
    repl_freeze/1,
    repl_unfreeze/1,
    repl_lock/1,
    repl_is_frozen/1,
    repl_try_unfreeze/2,
    export_harness/3,
    export_stats/4,
    repl_script_files/2,
    repl_materialize_embedded/1,
    % Prompt mode (M3)
    repl_meta_prompt/2,
    repl_meta_prompt/3,
    repl_extract_code/2,
    repl_assert/3,
    repl_assert_many/3,
    repl_retract/3,
    repl_define/4,
    repl_delete_predicate/4,
    repl_delete_doc/4,
    repl_delete_schema/3,
    repl_delete_script/3,
    repl_delete_annotation_entry/4,
    repl_trace_json/2,
    repl_trace_clear/1,
    repl_add_harness_import/5,
    repl_set_harness_exports/3,
    repl_trace_tool_start/4,
    repl_trace_tool_end/3,
    repl_load_harness_module/6,
    repl_hs_register_exports/2,
    repl_hs_register_module_exports/2,
    repl_hs_register_imports/5,
    parse_harness_module_string/3,
    process_harness_term/3,
    repl_harness_module_info_json/2,
    repl_edit_touched/2,
    repl_edit_touched_text/2,
    repl_edit_touched_clear/1,
    repl_validate_tools/2,
    repl_validate_docs/2,
    repl_validate_complexity/2,
    schema_fill_fields/3,
    schema_fields_of/3,
    repl_unhandled_directives/2,
    repl_inject_workspace_predicates/1,
    workspace_predicate_name/1,
    repl_set_dml_reference/2,
    repl_set_authoring_examples/2,
    repl_manifest/2,
    repl_display_harness/2,
    repl_shell_json/2,
    repl_history_load/2,
    repl_history_record/2,
    repl_history_summary/2,
    repl_rollback/3,
    repl_user_predicates/2,
    repl_user_predicates_text/2,
    repl_predicate_arities/3,
    repl_probe_nondeterminism/6,
    repl_set_meta_catalog/2,
    repl_set_meta_template/2,
    repl_set_harness_examples/2,
    repl_set_prolog_snippets/2,
    repl_run_meta/4,
    repl_snapshot_save/1,
    repl_snapshot_restore/1,
    repl_commit/3,
    repl_last_commit_summary/2,
    repl_execute_frame/4,
    read_workspace_file/3,
    workspace_read_path/3,
    read_workspace_chars/2,
    repl_record_meta/3,
    repl_memory_term/3,
    repl_get_memory/3,
    repl_set_memory/3,
    repl_note_resumed/2,
    post_agent_result/4,
    post_exec_result/3,
    post_sample_token_result/3,
    post_llm_result/3,
    post_judgment_result/3,
    provide_input/2,
    provide_input_cancelled/1,
    mi/3,
    % Tool engine predicates for isolated tool execution
    create_tool_engine/4,
    step_tool_engine/4,
    destroy_tool_engine/1,
    post_tool_agent_result/5,
    % Forms (docs/DML_FORMS.md)
    post_form_result/2,
    post_next_result/2,
    form_validate_values/3,
    form_advisory_values/3,
    repl_normalize_message/2
]).

:- use_module(deepclause_strings).

%% Allow mi_call/3 clauses to be non-contiguous
:- discontiguous mi_call/3.
:- discontiguous transform_task_calls/3.
:- discontiguous var_to_name/3.
%% `proc_request_payload/2` sits between the process-primitive clauses of
%% `process_engine_result/4`, which is intentional.
:- discontiguous process_engine_result/4.
:- discontiguous process_directive/2.
%% `repl_register_tool/6` sits between the tool clauses of process_clause/2.
:- discontiguous process_clause/2.
%% Tool/workflow conversion helpers sit between the workflow_from/2 clauses.
:- discontiguous workflow_from/2.
%% Harness-local dispatch sits near mi_call/3; the fallbacks live much later.
:- discontiguous mi_call_dispatch/3.

%% Dynamic predicates for session state (engine management only, not memory!)
:- dynamic session_engine/2.       % session_engine(SessionId, Engine) - legacy default engine handle
:- dynamic mi_cut_class/3.         % mi_cut_class(SessionId, Name/Arity, native|interpreted)
:- dynamic mi_purity/3.            % mi_purity(SessionId, Name/Arity, pure|impure|in_progress)
:- dynamic mi_cut_done/1.          % mi_cut_done(CallId) - non-backtrackable clause commit
:- dynamic session_frame/4.        % session_frame(FrameId, SessionId, Kind, Depth)
:- dynamic session_frame_engine/2. % session_frame_engine(FrameId, Engine)
:- dynamic session_default_frame/2. % session_default_frame(SessionId, FrameId)
:- dynamic session_repl_memory/2.   % session_repl_memory(SessionId, HarnessMemory) - object/entry memory
:- dynamic session_meta_memory/2.   % session_meta_memory(SessionId, MetaMemory) - code-writing task memory
:- dynamic session_repl_mode/2.     % session_repl_mode(SessionId, true/false) - gates format/writeln output shims
:- dynamic session_unhandled_directive/2. % session_unhandled_directive(SessionId, Directive)
:- dynamic session_frozen/2.        % session_frozen(SessionId, true/false) - read-only lock
:- dynamic session_locked/2.        % session_locked(SessionId, true/false) - irreversibly frozen (--locked)
:- dynamic session_directive/2.     % session_directive(SessionId, Directive) - recorded :- directives for export
:- dynamic session_meta_catalog/2.  % session_meta_catalog(SessionId, CatalogText) - host tool catalog for the meta prompt
:- dynamic session_dml_reference/2. % session_dml_reference(SessionId, Text) - bundled DML reference for the meta prompt
:- dynamic session_authoring_examples/2. % session_authoring_examples(SessionId, Text) - curated authoring patterns
:- dynamic session_meta_template/2.  % session_meta_template(SessionId, Template) - bundled META_PROMPT.md template
:- dynamic session_harness_examples/2. % session_harness_examples(SessionId, Text) - bundled HARNESS_EXAMPLES.md
:- dynamic session_prolog_snippets/2. % session_prolog_snippets(SessionId, Text) - bundled PROLOG_SNIPPETS.md
:- dynamic session_last_commit/2.    % session_last_commit(SessionId, [Name/Arity]) - predicates the last commit replaced
:- dynamic session_edit_touched/2.   % session_edit_touched(SessionId, Name/Arity) - agent-mode edit transactions
:- dynamic repl_snapshot/2.         % repl_snapshot(SessionId, Snapshot) - transactional edit snapshot
:- dynamic session_params/2.       % session_params(SessionId, ParamsDict)
:- dynamic session_user_tools/2.   % session_user_tools(SessionId, ToolName)
:- dynamic session_user_tool_schema/3. % session_user_tool_schema(SessionId, ToolName, Schema)
:- dynamic session_source_view/3.      % session_source_view(SessionId, Name/Arity, SourceText)
:- dynamic session_pending_input/2. % session_pending_input(SessionId, Input)
:- dynamic session_agent_result/2. % session_agent_result(SessionId, Result)
:- dynamic session_exec_result/2.  % session_exec_result(SessionId, Result)
:- dynamic session_sample_token_result/2. % session_sample_token_result(SessionId, Result)
:- dynamic session_llm_result/2. % session_llm_result(SessionId, Result)
:- dynamic session_judgment_result/2. % session_judgment_result(SessionId, Result)
:- dynamic session_trace_entry/3.  % session_trace_entry(SessionId, Index, Entry) - bounded trace
:- dynamic session_trace_scope/2.  % session_trace_scope(SessionId, [ToolId|...]) - nested tool scope stack
:- dynamic session_harness_module/5. % SessionId, Name, Version, Hash, ModuleId
:- dynamic harness_module_owner/4. % ModuleId, Name, Version, Hash
:- dynamic harness_module_export/3. % ModuleId, Name, Arity
:- dynamic harness_module_import/4. % ModuleId, Name/Arity, TargetModule, TargetName/Arity
:- dynamic session_harness_export/3. % SessionId, Name, Arity
:- dynamic session_harness_import/4. % SessionId, Name/Arity, TargetModule, TargetName/Arity
:- dynamic session_trace_count/2.  % session_trace_count(SessionId, Count)
:- dynamic session_trace_log/2.    % legacy list; retained for compatibility
:- dynamic session_trace_enabled/2. % session_trace_enabled(SessionId, true/false)
:- dynamic session_pending_signal/2. % session_pending_signal(SessionId, Signal) - fallback for engine_fetch
:- dynamic session_proc_result/3.  % session_proc_result(SessionId, Key, Value) - process primitive results
:- dynamic session_user_input/2.   % session_user_input(SessionId, Input) - for ask_user tool
:- dynamic session_input_cancelled/1. % session_input_cancelled(SessionId) - input/2 should fail (non-interactive)
:- dynamic session_form_result/2.  % session_form_result(SessionId, Result) - forms primitive results
:- dynamic session_builtin_tool/2. % session_builtin_tool(SessionId, ToolName) - runtime-installed tools
:- dynamic session_next_result/2. % session_next_result(SessionId, Item) - conversation inbox item
:- dynamic session_resource/2.     % session_resource(SessionId, Resource) - held stream/form (docs/DML_REPL_SUSPEND_RESUME.md)

%% ============================================================
%% DML Parsing
%% ============================================================

%% parse_dml(+FilePath, +SessionId, +MemoryId, +Params, -Error)
%% Parse a DML file and load its clauses into the session module
%% Also asserts param/2 facts from the Params dict
parse_dml(FilePath, SessionId, _MemoryId, Params, Error) :-
    catch(
        (
            % FilePath is an absolute host temp path, not workspace-relative.
            system:read_file_to_string(FilePath, Code, []),
            assert_params(SessionId, Params),
            parse_dml_string(Code, SessionId),
            Error = none
        ),
        ParseError,
        format(atom(Error), '~w', [ParseError])
    ).

%% assert_params(+SessionId, +Params)
%% Assert param/2 facts from the Params dict into the session module
assert_params(SessionId, Params) :-
    (   is_dict(Params)
    ->  dict_pairs(Params, _, Pairs),
        forall(
            member(Key-Value, Pairs),
            assertz(SessionId:param(Key, Value))
        )
    ;   true
    ).

%% Validate that every exported predicate actually exists. Export directives can
%% appear before the definitions, so this runs after the whole source is loaded.
repl_validate_session_exports(SessionId) :-
    findall(Name/Arity, session_harness_export(SessionId, Name, Arity), Exports),
    repl_validate_export_list(Exports, SessionId, session).

repl_validate_module_exports(ModuleId) :-
    findall(Name/Arity, harness_module_export(ModuleId, Name, Arity), Exports),
    repl_validate_export_list(Exports, ModuleId, module).

repl_validate_export_list([], _, _).
repl_validate_export_list([Name/Arity|Rest], Owner, Kind) :-
    (   module_local_predicate(Owner, Name, Arity)
    ->  true
    ;   throw(error(existence_error(export, Name/Arity),
                context(export/1, 'exported predicate is not defined in this harness')))
    ),
    repl_validate_export_list(Rest, Owner, Kind).

%% parse_dml_string(+Code, +SessionId)
%% Parse DML code from a string
parse_dml_string(Code, SessionId) :-
    retractall(session_harness_export(SessionId, _, _)),
    retractall(session_harness_import(SessionId, _, _, _)),
    open_string(Code, Stream),
    parse_clauses(Stream, SessionId),
    close(Stream),
    repl_source_views(SessionId, Code, Views),
    repl_store_source_views(SessionId, Views, append).

%% parse_clauses(+Stream, +SessionId)
%% Read and process all clauses from a stream
%% Uses variable_names to enable compile-time string interpolation
parse_clauses(Stream, SessionId) :-
    read_term(Stream, Term, [module(SessionId), variable_names(Bindings)]),
    (   Term == end_of_file
    ->  install_builtin_tools(SessionId),
        repl_validate_session_exports(SessionId)
    ;   preprocess_loaded_term(Term, Bindings, PreparedTerms),
        forall(member(PreparedTerm, PreparedTerms), process_clause(PreparedTerm, SessionId)),
        parse_clauses(Stream, SessionId)
    ).

%% preprocess_loaded_term(+Term, +Bindings, -PreparedTerms)
%% Apply DML source preprocessing before asserting loaded clauses.
%% This keeps task()/prompt() rewriting and string interpolation working,
%% while also running expand_term/2 so DCG rules (`-->`) become executable
%% difference-list predicates before they are asserted into the session module.
preprocess_loaded_term(Term, Bindings, PreparedTerms) :-
    transform_task_calls(Term, Bindings, TransformedTerm),
    expand_interpolations(TransformedTerm, Bindings, InterpolatedTerm),
    expand_loaded_term(InterpolatedTerm, ExpandedTerms),
    annotate_tool_names_list(ExpandedTerms, Bindings, PreparedTerms).

%% annotate_tool_names(+Term, +Bindings, -Annotated)
%% A `tool(...)` clause is wrapped with the source names of its head variables.
%% Asserting the clause loses them (the listing prints A, B, C), and the schema
%% is what the nested agent reads: `arg1` says nothing, `Path` does.
annotate_tool_names(Term, Bindings, '$dc_tool'(Term, Names)) :-
    tool_clause_head(Term, Head),
    !,
    term_variables(Head, HeadVars),
    findall(Name, (member(Var, HeadVars), member(Name=Var, Bindings)), Names0),
    list_to_set(Names0, Names).
annotate_tool_names(Term, _Bindings, Term).

annotate_tool_names_list([], _, []).
annotate_tool_names_list([Term|Terms], Bindings, [Annotated|Annotateds]) :-
    annotate_tool_names(Term, Bindings, Annotated),
    annotate_tool_names_list(Terms, Bindings, Annotateds).

tool_clause_head((tool(Head, _) :- _), Head).
tool_clause_head((tool(Head, _, _) :- _), Head).
tool_clause_head((tool(Head) :- _), Head).

%% expand_loaded_term(+Term, -ExpandedTerms)
%% Runs SWI term expansion and normalizes the result to a list of terms.
expand_loaded_term(Term, ExpandedTerms) :-
    expand_term(Term, Expanded),
    normalize_expanded_terms(Expanded, ExpandedTerms).

%% normalize_expanded_terms(+Expanded, -Terms)
%% expand_term/2 may return a single term or a list. DML does not need the
%% generated non_terminal/1 directives, so skip them and keep the executable
%% clauses only.
normalize_expanded_terms(Expanded, Terms) :-
    (   is_list(Expanded)
    ->  RawTerms = Expanded
    ;   RawTerms = [Expanded]
    ),
    exclude(skip_expanded_term, RawTerms, Terms).

skip_expanded_term((:- non_terminal(_))).

%% ============================================================
%% Task Call Transformation (compile-time)
%% ============================================================

%% transform_task_calls(+Term, +Bindings, -TransformedTerm)
%% Transform task(Desc, Var1, ...) to task_named(Desc, [Var1, ...], ['Name1', ...])
transform_task_calls(Var, _, Var) :- var(Var), !.
transform_task_calls((Head :- Body), Bindings, (Head :- TransformedBody)) :- !,
    transform_task_calls(Body, Bindings, TransformedBody).
transform_task_calls((A, B), Bindings, (TA, TB)) :- !,
    transform_task_calls(A, Bindings, TA),
    transform_task_calls(B, Bindings, TB).
transform_task_calls((A ; B), Bindings, (TA ; TB)) :- !,
    transform_task_calls(A, Bindings, TA),
    transform_task_calls(B, Bindings, TB).
transform_task_calls((A -> B), Bindings, (TA -> TB)) :- !,
    transform_task_calls(A, Bindings, TA),
    transform_task_calls(B, Bindings, TB).
transform_task_calls(\+ A, Bindings, \+ TA) :- !,
    transform_task_calls(A, Bindings, TA).

%% Transform task/1 to task_named/3 with a hidden Summary variable
%% This ensures task/1 always produces a summary in the conversation history
transform_task_calls(task(Desc), _Bindings, task_named(Desc, [_Summary], [typed_var{name: 'Summary', type: string}])) :- !.

%% Transform task/2 to task_named/3
transform_task_calls(task(Desc, V1), Bindings, task_named(Desc, [Var1], [Info1])) :- !,
    extract_var_info(Bindings, V1, Var1, Info1).

%% Transform task/3 to task_named/3
transform_task_calls(task(Desc, V1, V2), Bindings, task_named(Desc, [Var1, Var2], [Info1, Info2])) :- !,
    extract_var_info(Bindings, V1, Var1, Info1),
    extract_var_info(Bindings, V2, Var2, Info2).

%% Transform task/4 to task_named/3
transform_task_calls(task(Desc, V1, V2, V3), Bindings, task_named(Desc, [Var1, Var2, Var3], [Info1, Info2, Info3])) :- !,
    extract_var_info(Bindings, V1, Var1, Info1),
    extract_var_info(Bindings, V2, Var2, Info2),
    extract_var_info(Bindings, V3, Var3, Info3).

%% Transform task/5 to task_named/3
transform_task_calls(task(Desc, V1, V2, V3, V4), Bindings, task_named(Desc, [Var1, Var2, Var3, Var4], [Info1, Info2, Info3, Info4])) :- !,
    extract_var_info(Bindings, V1, Var1, Info1),
    extract_var_info(Bindings, V2, Var2, Info2),
    extract_var_info(Bindings, V3, Var3, Info3),
    extract_var_info(Bindings, V4, Var4, Info4).

%% Transform prompt/2 to prompt_named/3
transform_task_calls(prompt(Desc, V1), Bindings, prompt_named(Desc, [Var1], [Info1])) :- !,
    extract_var_info(Bindings, V1, Var1, Info1).

%% Transform prompt/3 to prompt_named/3
transform_task_calls(prompt(Desc, V1, V2), Bindings, prompt_named(Desc, [Var1, Var2], [Info1, Info2])) :- !,
    extract_var_info(Bindings, V1, Var1, Info1),
    extract_var_info(Bindings, V2, Var2, Info2).

%% Transform prompt/4 to prompt_named/3
transform_task_calls(prompt(Desc, V1, V2, V3), Bindings, prompt_named(Desc, [Var1, Var2, Var3], [Info1, Info2, Info3])) :- !,
    extract_var_info(Bindings, V1, Var1, Info1),
    extract_var_info(Bindings, V2, Var2, Info2),
    extract_var_info(Bindings, V3, Var3, Info3).

%% Recurse into arbitrary compound terms (like with_tools/2, without_tools/2, etc.)
transform_task_calls(Term, Bindings, TransformedTerm) :-
    compound(Term),
    \+ is_list(Term),  % Don't decompose lists
    Term =.. [Functor|Args],
    Args \= [],  % Has at least one argument
    !,
    maplist(transform_task_calls_arg(Bindings), Args, TransformedArgs),
    TransformedTerm =.. [Functor|TransformedArgs].

%% Helper to transform each argument
transform_task_calls_arg(Bindings, Arg, TransformedArg) :-
    transform_task_calls(Arg, Bindings, TransformedArg).

%% Default: atoms and numbers pass through unchanged
transform_task_calls(Term, _, Term).

%% extract_var_info(+Bindings, +Term, -BareVar, -Info)
%% Extracts name and type from a variable term (which might be wrapped)
%% Supported wrappers: string(V), integer(V), boolean(V), float(V), number(V), list(V), object(V)
extract_var_info(Bindings, Term, BareVar, Info) :-
    (   var(Term)
    ->  % Bare variable - default to string
        BareVar = Term,
        var_to_name(Bindings, Term, Name),
        Info = typed_var{name: Name, type: string}
    ;   compound(Term), Term =.. [schema, SchemaName, Inner], var(Inner)
    ->  % A declared shape: schema(name, Var)
        BareVar = Inner,
        var_to_name(Bindings, Inner, Name),
        Info = typed_var{name: Name, type: object, schema: SchemaName}
    ;   compound(Term), Term =.. [Wrapper, Inner]
    ->  % Wrapped variable
        (   wrapper_type(Wrapper, Type)
        ->  (   var(Inner)
            ->  BareVar = Inner,
                var_to_name(Bindings, Inner, Name),
                Info = typed_var{name: Name, type: Type}
            ;   compound(Inner), Inner =.. [schema, SchemaName, InnerVar], var(InnerVar), Wrapper == list
            ->  % List of declared shapes: list(schema(name, X))
                BareVar = InnerVar,
                var_to_name(Bindings, InnerVar, Name),
                Info = typed_var{name: Name, type: array, itemType: object, schema: SchemaName}
            ;   compound(Inner), Inner =.. [InnerWrapper, InnerVar], var(InnerVar), Wrapper == list
            ->  % List of typed items: list(string(X))
                BareVar = InnerVar,
                var_to_name(Bindings, InnerVar, Name),
                wrapper_type(InnerWrapper, ItemType),
                Info = typed_var{name: Name, type: array, itemType: ItemType}
            ;   % Unknown inner structure
                BareVar = Term,
                Info = typed_var{name: "Unknown", type: string}
            )
        ;   % Unknown wrapper
            BareVar = Term,
            Info = typed_var{name: "Unknown", type: string}
        )
    ;   % Not a variable or known wrapper
        BareVar = Term,
        Info = typed_var{name: "Unknown", type: string}
    ).

%% wrapper_type(?Wrapper, ?Type)
wrapper_type(media, media).
wrapper_type(string, string).
wrapper_type(integer, integer).
wrapper_type(float, number).
wrapper_type(number, number).
wrapper_type(boolean, boolean).
wrapper_type(list, array).
wrapper_type(object, object).
wrapper_type(dict, object).

%% ============================================================
%% Source-facing view of user clauses
%%
%% At load time task/N and prompt/N are rewritten to task_named/3 and
%% prompt_named/3, and interpolated descriptions are hoisted into a preceding
%% format/3. Those internal forms must not leak into listing/export — the meta
%% task only knows task/N — so reverse them for display only.
%% ============================================================

%% clean_clause_body(+Body, -CleanBody)
clean_clause_body(Body, Clean) :-
    conj_list(Body, Goals),
    % `{Var}` interpolation is rewritten to a render goal plus a `~s` format; put
    % the original variables back so the source reads `task("…{X}…")` again.
    fold_interp_renders(Goals, FoldedGoals),
    clean_goal_list(FoldedGoals, CleanGoals),
    (   CleanGoals = [Single]
    ->  Clean = Single
    ;   list_to_conjunction(CleanGoals, Clean)
    ).

%% fold_interp_renders(+Goals, -Folded)
%% Drop `dc_interp_value(Original, Rendered)` goals and put `Original` back into
%% the argument list of the `format/3` they feed.
fold_interp_renders(Goals, Folded) :-
    fold_interp_renders(Goals, [], Folded).

fold_interp_renders([], _, []).
fold_interp_renders([Goal|Rest], Map, Out) :-
    (   interp_render_goal(Goal, Original, Rendered)
    ->  fold_interp_renders(Rest, [Rendered-Original|Map], Out)
    ;   (   Goal = format(string(TextVar), Template, Args),
            is_list(Args)
        ->  swap_interp_vars(Args, Map, Args2),
            Out = [format(string(TextVar), Template, Args2)|Out2]
        ;   Out = [Goal|Out2]
        ),
        fold_interp_renders(Rest, Map, Out2)
    ).

interp_render_goal(deepclause_strings:dc_interp_value(Original, Rendered), Original, Rendered).

swap_interp_vars([], _, []).
swap_interp_vars([Arg|Args], Map, [Swapped|SwappedArgs]) :-
    (   member(Arg-Original, Map)
    ->  Swapped = Original
    ;   Swapped = Arg
    ),
    swap_interp_vars(Args, Map, SwappedArgs).

conj_list((A, B), List) :-
    !,
    conj_list(A, LA),
    conj_list(B, LB),
    append(LA, LB, List).
conj_list(Goal, [Goal]).

clean_goal_list([], []) :- !.
clean_goal_list([Goal], [Clean]) :-
    !,
    clean_atomic(Goal, Clean).
clean_goal_list([First, Second | Rest], [CleanFirst | CleanRest]) :-
    (   merge_interpolation(First, Second, CleanFirst)
    ->  clean_goal_list(Rest, CleanRest)
    ;   clean_atomic(First, CleanFirst),
        clean_goal_list([Second | Rest], CleanRest)
    ).

%% merge_interpolation(+FormatGoal, +TaskGoal, -Merged)
%% Fold `format(string(D), T, Args), task_named(D, ...)` back into
%% `task("…{Var}…", ...)`.
merge_interpolation(FormatGoal, TaskGoal, Merged) :-
    FormatGoal = format(string(D), Template, Args),
    (   TaskGoal = task_named(D, Vars, Infos)
    ;   TaskGoal = prompt_named(D, Vars, Infos)
    ),
    task_functor(TaskGoal, Functor),
    interpolate_template(Template, Args, Description),
    clean_task(Functor, Description, Vars, Infos, Merged).

task_functor(task_named(_, _, _), task).
task_functor(prompt_named(_, _, _), prompt).

clean_atomic(task_named(D, Vars, Infos), Clean) :-
    !,
    clean_task(task, D, Vars, Infos, Clean).
clean_atomic(prompt_named(D, Vars, Infos), Clean) :-
    !,
    clean_task(prompt, D, Vars, Infos, Clean).
clean_atomic((A ; B), (CA ; CB)) :-
    !,
    clean_clause_body(A, CA),
    clean_clause_body(B, CB).
clean_atomic((A -> B), (CA -> CB)) :-
    !,
    clean_clause_body(A, CA),
    clean_clause_body(B, CB).
clean_atomic((A -> B ; C), (CA -> CB ; CC)) :-
    !,
    clean_clause_body(A, CA),
    clean_clause_body(B, CB),
    clean_clause_body(C, CC).
clean_atomic(\+(A), \+ CA) :-
    !,
    clean_clause_body(A, CA).
clean_atomic(not(A), not(CA)) :-
    !,
    clean_clause_body(A, CA).
% Wrappers: recurse into their goal arguments so a task/prompt inside is also
% reversed (the load-time rewrite descends into these via transform_task_calls).
clean_atomic(with_tools(Tools, Goal), with_tools(Tools, CleanGoal)) :-
    !,
    clean_clause_body(Goal, CleanGoal).
clean_atomic(without_tools(Tools, Goal), without_tools(Tools, CleanGoal)) :-
    !,
    clean_clause_body(Goal, CleanGoal).
clean_atomic(with_fresh_memory(Goal), with_fresh_memory(CleanGoal)) :-
    !,
    clean_clause_body(Goal, CleanGoal).
clean_atomic(with_judgment(Backend, Goal), with_judgment(Backend, CleanGoal)) :-
    !,
    clean_clause_body(Goal, CleanGoal).
clean_atomic(require_judgment(Backend, Goal), require_judgment(Backend, CleanGoal)) :-
    !,
    clean_clause_body(Goal, CleanGoal).
clean_atomic(once(Goal), once(CleanGoal)) :-
    !,
    clean_clause_body(Goal, CleanGoal).
clean_atomic(ignore(Goal), ignore(CleanGoal)) :-
    !,
    clean_clause_body(Goal, CleanGoal).
clean_atomic(catch(Goal, Catcher, Recovery), catch(CleanGoal, Catcher, CleanRecovery)) :-
    !,
    clean_clause_body(Goal, CleanGoal),
    clean_clause_body(Recovery, CleanRecovery).
clean_atomic(forall(Generator, Action), forall(CleanGenerator, CleanAction)) :-
    !,
    clean_clause_body(Generator, CleanGenerator),
    clean_clause_body(Action, CleanAction).
clean_atomic(findall(Template, Goal, List), findall(Template, CleanGoal, List)) :-
    !,
    clean_clause_body(Goal, CleanGoal).
clean_atomic(Module:Goal, Module:CleanGoal) :-
    !,
    clean_clause_body(Goal, CleanGoal).
clean_atomic(Goal, Goal).

%% clean_task(+Functor, +Description, +Vars, +Infos, -Clean)
clean_task(Functor, Description, Vars, Infos, Clean) :-
    clean_typed_args(Vars, Infos, CleanVars),
    Clean =.. [Functor, Description | CleanVars].

clean_typed_args([], [], []) :- !.
clean_typed_args([Var | Vars], [Info | Infos], [Wrapped | Wrappeds]) :-
    !,
    typed_arg(Var, Info, Wrapped),
    clean_typed_args(Vars, Infos, Wrappeds).
clean_typed_args(Vars, _, Vars).

%% typed_arg(+Var, +Info, -Wrapped) — reverse typed_var{...} to its wrapper.
typed_arg(Var, Info, Wrapped) :-
    is_dict(Info),
    get_dict(type, Info, Type),
    !,
    typed_arg_type(Type, Var, Info, Wrapped).
typed_arg(Var, _, Var).

typed_arg_type(media, Var, _, media(Var)) :- !.
typed_arg_type(string, Var, _, Var) :- !.
typed_arg_type(integer, Var, _, integer(Var)) :- !.
typed_arg_type(number, Var, _, number(Var)) :- !.
typed_arg_type(boolean, Var, _, boolean(Var)) :- !.
typed_arg_type(object, Var, Info, Wrapped) :-
    !,
    % `schema(name, X)` is an object with a declared shape. Dropping the name
    % here made listing and export show `object(X)`, so an edit made from the
    % listing silently lost the schema.
    (   get_dict(schema, Info, SchemaName)
    ->  Wrapped = schema(SchemaName, Var)
    ;   Wrapped = object(Var)
    ).
typed_arg_type(array, Var, Info, list(Wrapped)) :-
    !,
    (   get_dict(itemType, Info, ItemType)
    ->  true
    ;   ItemType = string
    ),
    (   get_dict(schema, Info, SchemaName)
    ->  Wrapped = schema(SchemaName, Var)
    ;   Wrapped =.. [ItemType, Var]
    ).
typed_arg_type(_, Var, _, Var).

%% interpolate_template(+Template, +Args, -Description)
%% Reverse of the {Var} -> ~w hoist. Succeeds only when every placeholder is a
%% plain variable, so the caller can fall back to keeping the format/3 goal.
interpolate_template(Template, Args, Description) :-
    string(Template),
    string_codes(Template, Codes),
    interpolate_codes(Codes, Args, OutCodes),
    string_codes(Description, OutCodes).

interpolate_codes([], [], []) :- !.
%% A {Var} placeholder consumes one argument; require Args to be exhausted
%% exactly (the []/[] base case above fails if either side has leftovers).
interpolate_codes([0'~, Directive | Rest], [Arg | Args], Out) :-
    ( Directive =:= 0'w ; Directive =:= 0's ),
    !,
    named_var(Arg),
    term_string(Arg, Name, [numbervars(true)]),
    string_codes(Name, NameCodes),
    interpolate_codes(Rest, Args, Tail),
    append([0'{|NameCodes], [0'}|Tail], Out).
interpolate_codes([0'~, 0'~ | Rest], Args, [0'~ | Out]) :-
    !,
    interpolate_codes(Rest, Args, Out).
interpolate_codes([Code | Rest], Args, [Code | Out]) :-
    interpolate_codes(Rest, Args, Out).

%% An interpolation argument is a variable or a `$VAR(N)` term (after
%% numbervars), both of which print as a stable name (A, B, ...).
named_var(Arg) :- var(Arg), !.
named_var('$VAR'(_)).

%% var_to_name(+Bindings, +Var, -Name)
%% Look up a variable's name from the bindings list
var_to_name(Bindings, Var, Name) :-
    (   member(N=V, Bindings), V == Var
    ->  Name = N
    ;   Name = 'Var'  % Fallback if not found
    ).

repl_script_predicate_conflict(SessionId, Name) :-
    current_predicate(SessionId:script_file/2),
    SessionId:script_file(Name, _),
    current_predicate(SessionId:Name/Arity),
    repl_user_predicate(SessionId, Name, Arity).

repl_reject_existing_predicate_for_script(SessionId, Name) :-
    (   current_predicate(SessionId:Name/Arity),
        repl_user_predicate(SessionId, Name, Arity)
    ->  format(atom(Message),
            '~w is already a predicate. Rename the predicate or use a distinct script link name (for example ~w_py); script link names and predicate names must not overlap.',
            [Name, Name]),
        throw(error(permission_error(modify, script_predicate_collision, Name),
                    context(script_file/2, Message)))
    ;   true
    ).

repl_reject_script_predicate_collision(SessionId, Name, Where) :-
    (   repl_script_predicate_conflict(SessionId, Name)
    ->  format(atom(Message),
            '~w is already a script_file/2 link name. Rename the link (for example ~w_py) or rename the predicate; script link names and predicate names must not overlap.',
            [Name, Name]),
        throw(error(permission_error(modify, script_predicate_collision, Name),
                    context(Where, Message)))
    ;   true
    ).

repl_check_script_name_for_head(SessionId, Head) :-
    (   catch(repl_head_of(Head, H), _, fail),
        callable(H),
        functor(H, Name, Arity)
    ->  (   session_harness_import(SessionId, Name/Arity, TargetModule, _)
        ->  format(atom(Message),
                '~w/~w is imported read-only from ~w. Define a different local wrapper instead of redefining it.',
                [Name, Arity, TargetModule]),
            throw(error(permission_error(modify, imported_predicate, Name/Arity),
                        context(process_clause/2, Message)))
        ;   true
        ),
        (   current_predicate(SessionId:script_file/2),
            SessionId:script_file(Name, _)
        ->  format(atom(Message),
                '~w is already a script_file/2 link name. Rename the link (for example ~w_py) or rename the predicate; script link names and predicate names must not overlap.',
                [Name, Name]),
            throw(error(permission_error(modify, script_predicate_collision, Name),
                        context(process_clause/2, Message)))
        ;   true
        )
    ;   true
    ).

%% process_clause(+Term, +SessionId)
%% Process a single clause and add to session.
%% Reject reserved-name definitions (third place of the reserved guard, so
%% consulted/generated code cannot shadow the REPL control surface).
process_clause(Term, _SessionId) :-
    repl_reserved_clause(Term),
    !,
    throw(error(permission_error(modify, reserved_name, Term),
                context(process_clause/2, 'reserved predicate'))).

process_clause((:- Directive), SessionId) :-
    !,
    process_directive(Directive, SessionId).

%% Handle tool/3: description plus per-input types.
%%   tool(Head, Description, [object, number]) :- Body.
%% The leading args are inputs (typed from the list); the last arg is the output.
process_clause((tool(ToolHead, Description, Types) :- Body), SessionId) :-
    !,
    repl_register_tool(SessionId, ToolHead, Description, Types, Body, []).

%% Handle tool/2 with description: tool(Head, Description) :- Body
process_clause((tool(ToolHead, Description) :- Body), SessionId) :-
    !,
    repl_register_tool(SessionId, ToolHead, Description, none, Body, []).

%% Handle tool/1 without description: tool(Head) :- Body
process_clause((tool(ToolHead) :- Body), SessionId) :-
    !,
    repl_register_tool(SessionId, ToolHead, none, none, Body, []).

%% A tool clause annotated with the source variable names of its head, so the
%% schema tells the model `Path` rather than `arg1`. `preprocess_loaded_term/3`
%% wraps tool clauses because the names are lost once the clause is asserted.
process_clause('$dc_tool'(Term, Names), SessionId) :-
    !,
    (   Term = (tool(Head, Description, Types) :- Body)
    ->  repl_register_tool(SessionId, Head, Description, Types, Body, Names)
    ;   Term = (tool(Head, Description) :- Body)
    ->  repl_register_tool(SessionId, Head, Description, none, Body, Names)
    ;   Term = (tool(Head) :- Body)
    ->  repl_register_tool(SessionId, Head, none, none, Body, Names)
    ;   true
    ).

%% A tool written as a *fact* is not an annotation. It used to be asserted as a
%% plain `tool/2` (or `tool/3`) fact that nothing reads: the model got no tool,
%% no error at edit time, and "Tool not found" only when a nested agent called
%% it. Refuse it and name the shape that works.
process_clause(tool(_, _), _SessionId) :-
    !,
    throw(error(domain_error(tool_clause, tool/2),
                context(process_clause/2,
                    'a tool needs a body: tool(Head, "what it does") :- Delegate.'))).
process_clause(tool(_, _, _), _SessionId) :-
    !,
    throw(error(domain_error(tool_clause, tool/3),
                context(process_clause/2,
                    'a tool needs a body: tool(Head, "what it does", [InputTypes]) :- Delegate.'))).

%% repl_register_tool(+SessionId, +Head, +Description, +TypesOrNone, +Body, +Names)
%%
%% One tool per name. A second registration used to be accepted silently, so the
%% same tool appeared twice to the model and an old implementation could stay
%% live while the export carried the new one. Replacing is `define`'s job, whose
%% block may carry the tool clause next to the predicate.
repl_register_tool(SessionId, ToolHead, Description, Types, Body, Names) :-
    repl_check_script_name_for_head(SessionId, ToolHead),
    ToolHead =.. [ToolName|ToolArgs],
    length(ToolArgs, Arity),
    (   session_user_tools(SessionId, ToolName)
    ->  format(atom(Message),
            'tool ~w is already registered. Replace it with define, putting the predicate and its tool(...) clause in the same block.',
            [ToolName]),
        throw(error(permission_error(modify, existing_tool, ToolName),
                    context(process_clause/2, Message)))
    ;   true
    ),
    (catch(expand_dict_dots(Body, ExpandedBody), _, fail) -> true ; ExpandedBody = Body),
    extract_tool_schema(ToolHead, Description, Types, Names, ToolName, Schema),
    assertz(session_user_tools(SessionId, ToolName)),
    assertz(session_user_tool_schema(SessionId, ToolName, Schema)),
    assertz(session_user_tool_arity(SessionId, ToolName, Arity)),
    assertz(session_user_tool_head(SessionId, ToolName, ToolHead)),
    assertz(session_user_tool_desc(SessionId, ToolName, Description)),
    assertz(session_user_tool_names(SessionId, ToolName, Names)),
    (   is_list(Types) -> assertz(session_user_tool_types(SessionId, ToolName, Types)) ; true ),
    assertz(session_user_tool_body(SessionId, ToolName, ExpandedBody)),
    % The export source reverses the load-time task/prompt rewrites and
    % normalizes variables, so an export round-trips deterministically.
    (   Types == none
    ->  format_tool_source(ToolHead, Description, Body, SourceCode)
    ;   format_tool_source(ToolHead, Description, Types, Body, SourceCode)
    ),
    assertz(SessionId:tool_source(ToolName, SourceCode)),
    % Assert the tool implementation (just the head; the body is the delegate).
    assertz(SessionId:(tool(ToolHead) :- ExpandedBody)).

process_clause((Head :- Body), SessionId) :-
    !,
    repl_check_script_name_for_head(SessionId, Head),
    % Expand dict dot-notation (Dict.Key → get_dict), then assert
    (   catch(expand_dict_dots(Body, ExpandedBody), _, fail)
    ->  true
    ;   ExpandedBody = Body
    ),
    assertz(SessionId:(Head :- ExpandedBody)).

%% A script link is a keyed annotation, not a predicate. Refuse a name that is
%% already a user predicate; a later predicate definition checks the reverse in
%% process_clause and repl_register_tool.
process_clause(script_file(Name, Path), SessionId) :-
    !,
    (   atom(Name)
    ->  true
    ;   throw(error(type_error(atom, Name), context(script_file/2, 'the link name must be an atom')))
    ),
    repl_reject_existing_predicate_for_script(SessionId, Name),
    assertz(SessionId:script_file(Name, Path)).

%% repl_delete/1 is a load-time directive that removes a predicate. It must
%% be handled before the generic fact clause so it is never asserted itself.
process_clause(repl_delete(Name/Arity), SessionId) :-
    !,
    (   atom(Name), integer(Arity)
    ->  catch(abolish(SessionId:Name/Arity), _, true)
    ;   true
    ).

process_clause(Fact, SessionId) :-
    % Simple fact
    repl_check_script_name_for_head(SessionId, Fact),
    assertz(SessionId:Fact).

%% ============================================================
%% Dict Dot-Notation Expansion (compile-time)
%% ============================================================
%% SWI-Prolog's dict functional notation (Dict.Key) is normally
%% expanded by goal_expansion during compilation. Since DML clauses
%% are loaded via assertz (no goal expansion), we must expand
%% Dict.Key → get_dict(Key, Dict, Value) manually before asserting.
%%
%% Handles:
%%   Dict.Key = Value   →  get_dict(Key, Dict, Value)
%%   Value = Dict.Key   →  get_dict(Key, Dict, Value)
%%   Dict.Key == Value  →  get_dict(Key, Dict, Tmp), Tmp == Value
%%   Value == Dict.Key  →  get_dict(Key, Dict, Tmp), Tmp == Value

%% expand_dict_dots(+GoalIn, -GoalOut)
%% Top-level expansion for goal bodies
expand_dict_dots(Var, Var) :- var(Var), !.
expand_dict_dots((A, B), (EA, EB)) :- !, expand_dict_dots(A, EA), expand_dict_dots(B, EB).
expand_dict_dots((A ; B), (EA ; EB)) :- !, expand_dict_dots(A, EA), expand_dict_dots(B, EB).
expand_dict_dots((A -> B), (EA -> EB)) :- !, expand_dict_dots(A, EA), expand_dict_dots(B, EB).

%% Unification with dict dot access: Dict.Key = Value
expand_dict_dots(Goal, Result) :-
    nonvar(Goal),
    functor(Goal, =, 2),
    !,
    arg(1, Goal, A),
    arg(2, Goal, B),
    (   nonvar(A), is_dot_access(A, Dict, Key)
    ->  Result = get_dict(Key, Dict, B)
    ;   nonvar(B), is_dot_access(B, Dict, Key)
    ->  Result = get_dict(Key, Dict, A)
    ;   Result = Goal
    ).

%% Equality check with dict dot access: Dict.Key == Value
expand_dict_dots(Goal, Result) :-
    nonvar(Goal),
    functor(Goal, ==, 2),
    !,
    arg(1, Goal, A),
    arg(2, Goal, B),
    (   nonvar(A), is_dot_access(A, Dict, Key)
    ->  Result = (get_dict(Key, Dict, Tmp), Tmp == B)
    ;   nonvar(B), is_dot_access(B, Dict, Key)
    ->  Result = (get_dict(Key, Dict, Tmp), Tmp == A)
    ;   Result = Goal
    ).

expand_dict_dots(Goal, Goal).

%% is_dot_access(+Term, -Dict, -Key)
%% Check if Term is a dict dot-access expression: '.'(Dict, Key) where Key is atom
is_dot_access(Term, Dict, Key) :-
    compound(Term),
    compound_name_arity(Term, '.', 2),
    arg(1, Term, Dict),
    arg(2, Term, Key),
    atom(Key).

%% expand_dict_expr(+ExprIn, -ExprOut)
%% Expand dict access in value-level expressions (just pass through for now)
expand_dict_expr(Var, Var) :- var(Var), !.
expand_dict_expr(Expr, Expr).

%% ============================================================
%% Tool Schema Extraction
%% ============================================================

%% extract_tool_schema(+ToolHead, +Description, -ToolName, -Schema)
extract_tool_schema(ToolHead, Description, ToolName, Schema) :-
    extract_tool_schema(ToolHead, Description, [], [], ToolName, Schema).

%% extract_tool_schema(+Head, +Description, +Types, +Names, -ToolName, -Schema)
%% `Types` is an optional list giving the type of each input (the leading args,
%% in order); a missing entry defaults to `string`. This is what lets a tool take
%% an object, an array or a number rather than only a string. `Names` are the
%% head's source variable names (`Path`, `Question`), so the model sees what an
%% argument means instead of `arg1`.
extract_tool_schema(ToolHead, Description, Types, Names, ToolName, Schema) :-
    ToolHead =.. [ToolName|Args],
    length(Args, Arity),
    extract_params(Args, Names, 1, Arity, Types, Inputs, Outputs),
    (Description == none -> Desc = "" ; Desc = Description),
    Schema = schema{
        name: ToolName,
        arity: Arity,
        description: Desc,
        inputs: Inputs,
        outputs: Outputs
    }.

%% extract_params(+Args, +Names, +Index, +Arity, +Types, -Inputs, -Outputs)
%% The last argument is the output; the rest are inputs, typed from `Types`.
extract_params([], _, _, _, _, [], []) :- !.
extract_params([Arg|Rest], Names, Index, Arity, Types, Inputs, Outputs) :-
    param_name(Arg, Names, Index, Name, Label),
    NextIndex is Index + 1,
    extract_params(Rest, Names, NextIndex, Arity, Types, RestInputs, RestOutputs),
    (   Index == Arity
    ->  IsOutput = true, Type = string
    ;   IsOutput = false, input_type(Index, Types, Type)
    ),
    Param = param{name: Name, type: Type, description: Label},
    (   IsOutput == true
    ->  Inputs = RestInputs, Outputs = [Param|RestOutputs]
    ;   Inputs = [Param|RestInputs], Outputs = RestOutputs
    ).

%% param_name(+HeadArg, +Names, +Index, -Name, -Label)
%% The wire name stays `argN` (a model bridge and existing harnesses use it);
%% the head's variable name becomes the parameter description, so the model
%% reads `Path` and `Question` instead of an unexplained `arg1`.
param_name(_Arg, Names, Index, Name, Label) :-
    format(atom(Name), 'arg~w', [Index]),
    (   nth1(Index, Names, Candidate),
        atom(Candidate)
    ->  Label = Candidate
    ;   Label = Name
    ).

%% input_type(+Index, +Types, -Type): the Index-th input's declared type.
input_type(_, Types, string) :-
    \+ is_list(Types),
    !.
input_type(1, [T|_], T) :- !.
input_type(N, [_|Rest], T) :- N > 1, N1 is N - 1, input_type(N1, Rest, T).
input_type(_, [], string).

module_reference_string(Module, ModuleStr) :-
    atom(Module),
    !,
    atom_string(Module, ModuleStr).
module_reference_string(Module, Module) :-
    string(Module).

workspace_module_reference(Module) :-
    module_reference_string(Module, ModuleStr),
    (   sub_string(ModuleStr, _, _, _, "/")
    ;   sub_string(ModuleStr, _, _, 0, ".dml")
    ;   sub_string(ModuleStr, _, _, 0, ".pl")
    ;   sub_string(ModuleStr, 0, 1, _, ".")
    ).

process_use_module_directive(Module, SessionId) :-
    (   workspace_module_reference(Module)
    ->  process_directive(consult(Module), SessionId)
    ;   SessionId:use_module(Module),
        import_library_into_mi(Module)
    ).

process_use_module_directive(Module, Exports, SessionId) :-
    (   workspace_module_reference(Module)
    ->  process_directive(consult(Module), SessionId)
    ;   SessionId:use_module(Module, Exports),
        import_library_into_mi(Module)
    ).

%% System libraries are also imported into the meta-interpreter module itself,
%% so meta-calls (`call_with_inference_limit/3`, `once/1`, `catch/3`, ...) can
%% resolve them. Without this, `call_with_inference_limit(label(Xs), ...)` fails
%% with `existence_error(deepclause_mi:label/1)` because clpfd was imported only
%% into the session module.
import_library_into_mi(library(Name)) :-
    !,
    catch(deepclause_mi:use_module(library(Name)), _, true).
import_library_into_mi(_).

%% ============================================================
%% Harness modules (export / use_harness)
%% ============================================================

harness_indicator_list(Spec, List) :-
    (   is_list(Spec)
    ->  List = Spec
    ;   Spec = (A, B)
    ->  harness_indicator_list(A, LA),
        harness_indicator_list(B, LB),
        append(LA, LB, List)
    ;   List = [Spec]
    ).

valid_harness_indicator(Name/Arity) :-
    atom(Name), integer(Arity), Arity >= 0,
    \+ repl_reserved_name(Name).

repl_hs_register_exports(SessionId, Spec) :-
    harness_indicator_list(Spec, Exports),
    repl_hs_export_list(Exports, SessionId).

repl_hs_export_list([], _SessionId).
repl_hs_export_list([Indicator|Rest], SessionId) :-
    (   valid_harness_indicator(Indicator)
    ->  Indicator = Name/Arity,
        assertz(session_harness_export(SessionId, Name, Arity))
    ;   throw(error(domain_error(predicate_indicator, Indicator),
                context(export/1, 'export expects Name/Arity')))
    ),
    repl_hs_export_list(Rest, SessionId).

repl_hs_register_module_exports(ModuleId, Spec) :-
    harness_indicator_list(Spec, Exports),
    repl_hs_module_export_list(Exports, ModuleId).

repl_hs_module_export_list([], _ModuleId).
repl_hs_module_export_list([Indicator|Rest], ModuleId) :-
    (   valid_harness_indicator(Indicator)
    ->  Indicator = Name/Arity,
        assertz(harness_module_export(ModuleId, Name, Arity))
    ;   throw(error(domain_error(predicate_indicator, Indicator),
                context(export/1, 'export expects Name/Arity')))
    ),
    repl_hs_module_export_list(Rest, ModuleId).

%% repl_hs_register_imports(+Owner, +SessionId, +Name, +VersionOpt, +Spec)
%% Owner is a harness module id, or the session id for the caller.
repl_hs_register_imports(Owner, SessionId, Name, VersionOpt, Spec) :-
    harness_indicator_list(Spec, Exports),
    repl_hs_find_target(SessionId, Name, VersionOpt, TargetModule),
    repl_hs_import_list(Exports, Owner, SessionId, TargetModule).

repl_hs_find_target(SessionId, Name, none, TargetModule) :-
    findall(ModuleId,
        session_harness_module(SessionId, Name, _, _, ModuleId),
        Modules0),
    sort(Modules0, Modules),
    (   Modules = [TargetModule|_]
    ->  true
    ;   throw(error(existence_error(harness_module, Name),
                context(use_harness/2, 'harness module is not available in this session')))
    ).
repl_hs_find_target(SessionId, Name, version(Version0), TargetModule) :-
    normalize_harness_version(Version0, Version),
    findall(ModuleId,
        session_harness_module(SessionId, Name, Version, _, ModuleId),
        Modules0),
    sort(Modules0, Modules),
    (   Modules = [TargetModule|_]
    ->  true
    ;   throw(error(existence_error(harness_module, Name),
                context(use_harness/2, 'harness module is not available in this session')))
    ).

normalize_harness_version(Value, Normalized) :-
    (   number(Value)
    ->  number_string(Value, Normalized)
    ;   atom(Value)
    ->  atom_string(Value, Normalized)
    ;   string(Value)
    ->  Normalized = Value
    ;   term_string(Value, Normalized)
    ).

harness_import_conflicts(Owner, SessionId, Indicator) :-
    (   Owner == SessionId
    ->  (   session_harness_import(SessionId, Indicator, _, _)
        ;   session_harness_export(SessionId, Name, Arity),
            Indicator = Name/Arity
        )
    ;   harness_module_import(Owner, Indicator, _, _)
    ;   Indicator = Name/Arity,
        module_local_predicate(Owner, Name, Arity)
    ).

repl_hs_import_list([], _Owner, _SessionId, _TargetModule).
repl_hs_import_list([Indicator|Rest], Owner, SessionId, TargetModule) :-
    (   Indicator = ExportName/ExportArity
    ->  true
    ;   throw(error(domain_error(predicate_indicator, Indicator),
                context(use_harness/2, 'imports must be Name/Arity')))
    ),
    (   harness_module_export(TargetModule, ExportName, ExportArity)
    ->  true
    ;   throw(error(existence_error(export, Indicator),
                context(use_harness/2, 'the imported harness does not export this predicate')))
    ),
    (   harness_import_conflicts(Owner, SessionId, Indicator)
    ->  throw(error(permission_error(import, duplicate_predicate, Indicator),
                context(use_harness/2, 'name is already present in the importing harness')))
    ;   true
    ),
    (   Owner == SessionId
    ->  assertz(session_harness_import(SessionId, Indicator, TargetModule, Indicator))
    ;   assertz(harness_module_import(Owner, Indicator, TargetModule, Indicator))
    ),
    repl_hs_import_list(Rest, Owner, SessionId, TargetModule).

%% repl_add_harness_import(+SessionId, +Name, +VersionOpt, +Predicates, -Result)
%% Adds a use_harness directive to the living module inside the current edit
%% transaction. The caller must have preloaded the target module.
repl_add_harness_import(SessionId, Name, VersionOpt, Predicates, Result) :-
    catch(
        (   guard_not_frozen(SessionId),
            (   VersionOpt == none
            ->  Directive = use_harness(Name, Predicates)
            ;   Directive = use_harness(Name, VersionOpt, Predicates)
            ),
            process_directive(Directive, SessionId),
            Result = ok
        ),
        ImportError,
        format(atom(Result), 'error(~w)', [ImportError])
    ).

%% process_directive(export(...), +SessionId)
process_directive(export(Spec), SessionId) :-
    !,
    repl_hs_register_exports(SessionId, Spec),
    record_directive(SessionId, export(Spec)).

%% process_directive(use_harness(Name, Imports), +SessionId)
process_directive(use_harness(Name, Imports), SessionId) :-
    !,
    repl_hs_register_imports(SessionId, SessionId, Name, none, Imports),
    record_directive(SessionId, use_harness(Name, Imports)).
process_directive(use_harness(Name, version(Version), Imports), SessionId) :-
    !,
    repl_hs_register_imports(SessionId, SessionId, Name, version(Version), Imports),
    record_directive(SessionId, use_harness(Name, version(Version), Imports)).

%% repl_harness_module_info_json(+SessionId, -Json)
%% Provenance for the UI: imported modules, exported predicates and the local
%% caller's exports. Never exposes private predicates.
repl_harness_module_info_json(SessionId, Json) :-
    findall(ModuleDict,
        (   session_harness_module(SessionId, Name, Version, Hash, ModuleId),
            findall(ExportName/ExportArity,
                harness_module_export(ModuleId, ExportName, ExportArity),
                ExportIndicators),
            maplist(indicator_text, ExportIndicators, Exports),
            findall(ImportDict,
                (   harness_module_import(ModuleId, FromName/FromArity, Target, TargetName/TargetArity),
                    indicator_text(FromName/FromArity, From),
                    indicator_text(TargetName/TargetArity, As),
                    ImportDict = _{from: From, as: As, module: Target}
                ),
                Imports),
            ModuleDict = _{name: Name, version: Version, hash: Hash, module: ModuleId,
                          exports: Exports, imports: Imports}
        ),
        Modules),
    findall(IndicatorText,
        (   session_harness_export(SessionId, Name, Arity),
            indicator_text(Name/Arity, IndicatorText)
        ),
        LocalExports),
    Json =_{modules: Modules, exports: LocalExports}.

indicator_text(Name/Arity, Text) :-
    format(atom(Text), '~w/~w', [Name, Arity]).

%% repl_set_harness_exports(+SessionId, +Predicates, -Result)
%% Replace the current export contract within the open edit transaction.
repl_set_harness_exports(SessionId, Predicates, Result) :-
    catch(
        (   guard_not_frozen(SessionId),
            repl_validate_export_selection(SessionId, Predicates),
            retractall(session_directive(SessionId, export(_))),
            retractall(session_harness_export(SessionId, _, _)),
            (   Predicates == []
            ->  true
            ;   process_directive(export(Predicates), SessionId)
            ),
            Result = ok
        ),
        ExportError,
        format(atom(Result), 'error(~w)', [ExportError])
    ).

repl_validate_export_selection(_SessionId, []).
repl_validate_export_selection(SessionId, [Name/Arity|Rest]) :-
    (   atom(Name), integer(Arity), Arity >= 0, module_local_predicate(SessionId, Name, Arity)
    ->  repl_validate_export_selection(SessionId, Rest)
    ;   throw(error(existence_error(export, Name/Arity),
                context(export/1, 'can only export predicates defined by this harness')))
    ).

%% ============================================================
%% Module loading (preloaded by the embedding before the main source)
%% ============================================================

ensure_harness_module(ModuleId) :-
    (   current_module(ModuleId)
    ->  true
    ;   assertz(ModuleId:harness_module_marker)
    ).

%% repl_load_harness_module(+SessionId, +ModuleId, +Name, +Version, +Hash, +Code)
%% Loads one dependency into its own SWI module. The module is immutable at the
%% public boundary: only exported predicates are registered as imports.
repl_load_harness_module(SessionId, ModuleId, Name, Version0, Hash, Code) :-
    atom(ModuleId),
    atom(Name),
    normalize_harness_version(Version0, Version),
    (   session_harness_module(SessionId, Name, Version, Hash, _Instance)
    ->  true
    ;   format(atom(Instance), '~w_~w', [ModuleId, SessionId]),
        (   harness_module_owner(Instance, Name, Version, Hash)
        ->  true
        ;   assertz(harness_module_owner(Instance, Name, Version, Hash)),
            ensure_harness_module(Instance),
            parse_harness_module_string(Code, Instance, SessionId)
        ),
        assertz(session_harness_module(SessionId, Name, Version, Hash, Instance))
    ).

parse_harness_module_string(Code, ModuleId, SessionId) :-
    open_string(Code, Stream),
    parse_harness_module_clauses(Stream, ModuleId, SessionId),
    close(Stream),
    repl_validate_module_exports(ModuleId).

parse_harness_module_clauses(Stream, ModuleId, SessionId) :-
    read_term(Stream, RawTerm, [module(ModuleId), variable_names(Bindings)]),
    (   RawTerm == end_of_file
    ->  true
    ;   preprocess_loaded_term(RawTerm, Bindings, PreparedTerms),
        forall(member(Term, PreparedTerms),
            process_harness_term(Term, ModuleId, SessionId)),
        parse_harness_module_clauses(Stream, ModuleId, SessionId)
    ).

process_harness_term((:- export(Spec)), ModuleId, _SessionId) :-
    !, repl_hs_register_module_exports(ModuleId, Spec).
process_harness_term((:- use_harness(Name, Imports)), ModuleId, SessionId) :-
    !, repl_hs_register_imports(ModuleId, SessionId, Name, none, Imports).
process_harness_term((:- use_harness(Name, version(Version), Imports)), ModuleId, SessionId) :-
    !, repl_hs_register_imports(ModuleId, SessionId, Name, version(Version), Imports).
process_harness_term((:- use_module(Module)), ModuleId, _SessionId) :-
    !, catch(ModuleId:use_module(Module), _, true).
process_harness_term((:- ModuleSpec), ModuleId, _SessionId) :-
    !,
    (   ModuleSpec = use_module(Module, _)
    ->  catch(ModuleId:use_module(Module), _, true)
    ;   true
    ).
process_harness_term('$dc_tool'(_, _), _ModuleId, _SessionId) :- !.
process_harness_term((tool(_, _) :- _), _ModuleId, _SessionId) :- !.
process_harness_term((tool(_, _, _) :- _), _ModuleId, _SessionId) :- !.
process_harness_term((tool(_) :- _), _ModuleId, _SessionId) :- !.
process_harness_term((Head :- Body), ModuleId, _SessionId) :-
    !,
    (   catch(expand_dict_dots(Body, ExpandedBody), _, fail)
    ->  true
    ;   ExpandedBody = Body
    ),
    assertz(ModuleId:(Head :- ExpandedBody)).
process_harness_term(Fact, ModuleId, _SessionId) :-
    (   Fact = script_file(_, _)
    ->  true
    ;   Fact = tool(_, _)
    ->  true
    ;   Fact = tool(_, _, _)
    ->  true
    ;   assertz(ModuleId:Fact)
    ).

%% process_directive(+Directive, +SessionId)
process_directive(param(Key, Desc), SessionId) :-
    !,
    assertz(SessionId:param_decl(Key, Desc)).
process_directive(param(Key, Desc, Default), SessionId) :-
    !,
    assertz(SessionId:param_decl(Key, Desc, Default)).

%% Handle consult directive: :- consult(File)
process_directive(consult(File), SessionId) :-
    !,
    % Set session ID for get_session_id to find, then call our custom consult
    nb_setval(current_session_id, SessionId),
    read_workspace_file(SessionId, File, Code),
    consult_string(Code, SessionId).
%% Handle use_module directive
process_directive(use_module(Module), SessionId) :-
    !,
    (   workspace_module_reference(Module)
    ->  true
    ;   record_directive(SessionId, use_module(Module))
    ),
    process_use_module_directive(Module, SessionId).
process_directive(use_module(Module, Exports), SessionId) :-
    !,
    (   workspace_module_reference(Module)
    ->  true
    ;   record_directive(SessionId, use_module(Module, Exports))
    ),
    process_use_module_directive(Module, Exports, SessionId).
%% Handle list-style consult: :- [File] or :- [File1, File2, ...]
process_directive([File|Files], SessionId) :-
    !,
    nb_setval(current_session_id, SessionId),
    process_directive(consult(File), SessionId),
    (Files == [] -> true ; process_directive(Files, SessionId)).
%% `:- repl_delete(Name/Arity).` — the directive form of the fact handled by
%% process_clause/2 below. It used to fall through to the catch-all and be
%% discarded, so a predicate the author asked to remove stayed in the module.
process_directive(repl_delete(Name/Arity), SessionId) :-
    !,
    atom(Name),
    integer(Arity),
    Arity >= 0,
    catch(abolish(SessionId:Name/Arity), _, true).

%% ============================================================
%% Built-in tools (docs/DML_FORMS.md)
%% ============================================================
%%
%% These `tool/2` wrappers are installed into every session, so a harness can
%% hand the model the form tools without declaring anything. They are ordinary
%% `tool/N` clauses: assert them through `process_clause/2` (never into a
%% harness's own clause set) and `task/N` offers them, `with_tools/2` scopes
%% them, and an export carries the source so a standalone run works.
%%
%% The gate that used to guard this — `:- capability(forms).` — was removed: it
%% was file-scoped (processed at load), so it was invisible to a module built
%% through the edit tools, and a harness could not discover it, because a gated
%% primitive is a handler and `current_predicate/1` reports `no` for handlers.

install_builtin_tools(SessionId) :-
    % The marker keeps these out of the harness's own surface — `listing`, the
    % manifest's predicates, the export, and the end_turn probes — while they
    % stay in `session_user_tool_schema/3`, so `task/N` and `with_tools/2` offer
    % them. They are built in, not authored.
    forall(builtin_tool_name(Name),
        (   session_builtin_tool(SessionId, Name)
        ->  true
        ;   assertz(session_builtin_tool(SessionId, Name))
        )),
    % Idempotent: `parse_clauses/2` runs on every load, and a duplicate schema
    % would show the model the same tool twice.
    (   session_user_tool_schema(SessionId, render_form, _)
    ->  true
    ;   forall(builtin_tool_clause(Clause), process_clause(Clause, SessionId))
    ).

builtin_tool_name(render_form).
builtin_tool_name(update_form).
builtin_tool_name(set_form_issues).
builtin_tool_name(wait_for_form_change).
builtin_tool_name(validate_form).
builtin_tool_name(advisories).
builtin_tool_name(close_form).

builtin_tool_clause(
    (tool(render_form(Spec, FormId),
          "Open (or replace) a form. `Spec` is the form spec (version, title, fields, actions). Returns the form id.",
          [object])
        :- form(Spec, FormId))).
builtin_tool_clause(
    (tool(update_form(FormId, Patch, Result),
          "Update form values with a JSON merge patch.",
          [string, object])
        :- form_update(FormId, Patch), Result = ok)).
builtin_tool_clause(
    (tool(set_form_issues(FormId, Issues, Result),
          "Attach per-field errors/warnings. Issues is a list of {path, level, message}.",
          [string, array])
        :- form_errors(FormId, Issues), Result = ok)).
builtin_tool_clause(
    (tool(wait_for_form_change(FormId, Change),
          "Wait for the user to act on a form. Change is a dict with action, values, revision and changed.",
          [string])
        :- await_form(FormId, Change))).
builtin_tool_clause(
    (tool(validate_form(Values, Result),
          "Hard-validate values without submitting. Result is a list of issues.",
          [object])
        :- get_session_id(SessionId),
           form_validate_values(SessionId, Values, Result))).
builtin_tool_clause(
    (tool(advisories(Values, Result),
          "Advisory check of values (never blocks). Result is a list of issues.",
          [object])
        :- get_session_id(SessionId),
           form_advisory_values(SessionId, Values, Result))).
builtin_tool_clause(
    (tool(close_form(FormId, Result), "Close a form.", [string])
        :- close_form(FormId), Result = ok)).

%% form_validate_values(+SessionId, +Values, -IssueDicts)
%% Runs the harness's hard rules if it defines `form_validate/2`, and normalises
%% whatever it returns (`error/2`, `warning/2`, or an issue dict) into issue
%% dicts. With no such predicate, there are no hard errors.
form_validate_values(SessionId, Values, IssueDicts) :-
    (   catch((call(SessionId:form_validate(Values, Issues)), is_list(Issues)), _, fail)
    ->  form_issue_dicts(Issues, IssueDicts)
    ;   IssueDicts = []
    ).

%% repl_normalize_message(+Text, -TermText)
%% The host `call`/`/call` entry takes the request as a term *as text*. Prose is
%% not a term, and interpolating it into `request(From, Ref, Message)` produced a
%% goal the service could not parse — so it never replied and the caller waited
%% out the timeout. Anything that does not parse is quoted as a string; a valid
%% term passes through unchanged.
repl_normalize_message(Text, TermText) :-
    (   catch((term_string(_Term, Text, []), true), _, fail)
    ->  TermText = Text
    ;   format(string(TermText), "~q", [Text])
    ).

%% form_advisory_values(+SessionId, +Values, -IssueDicts)
%% The advisory twin of `form_validate_values/3`: reads the harness's
%% `form_advisories/2` when it defines one. Never blocks anything.
form_advisory_values(SessionId, Values, IssueDicts) :-
    (   catch((call(SessionId:form_advisories(Values, Issues)), is_list(Issues)), _, fail)
    ->  form_issue_dicts(Issues, IssueDicts)
    ;   IssueDicts = []
    ).

%% process_directive(require_sandbox, +SessionId)
%% The harness declares that it must run in an execution sandbox, and the load
%% fails if it cannot. Checked against the **effective** backend rather than
%% mere availability: bwrap being installed while the session resolves to
%% clean-room means the code would run unsandboxed, which is what the directive
%% exists to prevent. Only the user sets this (see repl_commit_directive/2).
process_directive(require_sandbox, SessionId) :-
    (   session_sandbox_backend(SessionId, Kind)
    ->  true
    ;   Kind = 'clean-room'
    ),
    (   sandbox_backend_acceptable(Kind)
    ->  true
    ;   format(atom(Message),
            'harness requires an execution sandbox, but the effective backend is ~w; bwrap, AgentVM or sandbox-exec is required. Install bubblewrap, run with --sandbox (AgentVM), or remove the :- require_sandbox. directive.',
            [Kind]),
        throw(error(permission_error(load, harness, require_sandbox),
                    context(require_sandbox/0, Message)))
    ).

%% Anything else is recorded rather than discarded. An unrecognised directive
%% (`:- dynamic(f/1).`, a `:- op(...)` without use_module, a typo) does nothing,
%% and silently doing nothing is how an edit that never took effect goes
%% unnoticed. The host reports these after a load.
process_directive(Directive, SessionId) :-
    (   repl_benign_directive(Directive)
    ->  true
    ;   assertz(session_unhandled_directive(SessionId, Directive))
    ).

%% Directives DML deliberately accepts and ignores (SWI state it manages itself).
repl_benign_directive(dynamic(_)).
repl_benign_directive(dynamic(_, _)).
repl_benign_directive(discontiguous(_)).
repl_benign_directive(discontiguous(_, _)).
repl_benign_directive(multifile(_)).
repl_benign_directive(multifile(_, _)).
%% The capability gate was removed — every host feature is always available. An
%% older file that still declares one loads unchanged; the directive is ignored
%% rather than reported as a mystery "unhandled directive".
repl_benign_directive(capability(_)).

%% sandbox_kind_atom(+Raw, -Atom)
%% A JS string or an atom in, an atom out.
%%
%% Uses term_string/3, not atom_string/2: in this WASM build `atom_string/2`
%% returns the string unchanged, so an "atom" produced by it still fails `atom/1`
%% and compares unequal to every atom literal. That silently made every backend
%% look unacceptable. `term_string(Atom, "bwrap", [])` does produce the atom.
sandbox_kind_atom(Raw, Atom) :-
    (   atom(Raw)
    ->  Atom = Raw
    ;   catch(term_string(Atom, Raw, []), _, Atom = Raw)
    ).

%% sandbox_backend_acceptable(+Kind)
%% The backends that provide filesystem isolation for `exec(bash(...))`.
%% `clean-room` is the absence of a wrapper and does not qualify. The host
%% normalizes `sandbox-exec` to `sandbox_exec` (see DMLSession.open) because a
%% hyphen makes the token a subtraction expression to a Prolog parser.
sandbox_backend_acceptable(agentvm).
sandbox_backend_acceptable(bwrap).
sandbox_backend_acceptable(sandbox_exec).


%% repl_unhandled_directives(+SessionId, -Directives)
repl_unhandled_directives(SessionId, Directives) :-
    findall(D, session_unhandled_directive(SessionId, D), Directives).

%% ============================================================
%% Engine Management
%% ============================================================

%% create_engine(+SessionId, +MemoryId, +Args, +Params, +InitialMemory, -Engine)
%% Args is a list of positional arguments for agent_main
%% Params is a dict of named parameters (already asserted as param/2 facts)
%%
%% The engine is registered as the session's default `query` frame so that
%% step_engine/4 keeps working as a thin wrapper over step_frame/4.
create_engine(SessionId, _MemoryId, Args, Params, InitialMemory, Engine) :-
    release_stale_resources(SessionId),
    assertz(session_params(SessionId, Params)),
    determine_agent_goal(SessionId, Args, Goal),
    % Check if tracing is enabled and store in session state
    (get_dict(trace, Params, true) -> TraceEnabled = true ; TraceEnabled = false),
    assertz(session_trace_enabled(SessionId, TraceEnabled)),
    % Keep the session trace across turns: create_engine runs once per turn,
    % and a Work session can execute several workflows. Only create_session/
    % explicit clear resets the store.
    (   session_trace_count(SessionId, _)
    ->  true
    ;   assertz(session_trace_count(SessionId, 0))
    ),
    % Check for gas limit in params
    (get_dict(gas_limit, Params, GasLimit) -> true ; GasLimit = -1),
    % Create initial state with provided memory, params, context stack, trace depth and gas
    InitialState = state{memory: InitialMemory, params: Params, context_stack: [], depth: 0, gas_remaining: GasLimit},
    create_frame(SessionId, query, 0, Goal, InitialState, FrameId),
    retractall(session_default_frame(SessionId, _)),
    assertz(session_default_frame(SessionId, FrameId)),
    session_frame_engine(FrameId, Engine),
    retractall(session_engine(SessionId, _)),
    assertz(session_engine(SessionId, Engine)).

%% ============================================================
%% Frames (re-entrant execution)
%% ============================================================
%%
%% Historically a session owned exactly one engine (session_engine/2).
%% Prompt mode requires nested engines: a meta frame that calls `execute`
%% which runs a child frame, which may itself call task() and spawn a
%% further frame. A frame is therefore (FrameId, SessionId, Kind, Depth)
%% with its engine stored in session_frame_engine/2.
%%
%% The legacy step_engine/4 resolves the session's default query frame and
%% delegates to step_frame/4, so single-engine callers are unaffected.

default_frame(SessionId, FrameId) :-
    session_default_frame(SessionId, FrameId).

%% frame_info(+FrameId, -SessionId, -Kind, -Depth)
frame_info(FrameId, SessionId, Kind, Depth) :-
    session_frame(FrameId, SessionId, Kind, Depth).

%% create_frame_raw(+SessionId, +Kind, +Depth, +EngineGoal, -FrameId)
%% Registers a frame whose engine runs EngineGoal verbatim. Most callers want
%% create_frame/6, which wraps the goal in the mi/3 meta-interpreter; goal mode
%% uses this to run repl_solve/4 directly (mi/3 cuts after the first solution).
create_frame_raw(SessionId, Kind, Depth, EngineGoal, FrameId) :-
    gensym(frame_, FrameId),
    engine_create(_, EngineGoal, Engine),
    assertz(session_frame(FrameId, SessionId, Kind, Depth)),
    assertz(session_frame_engine(FrameId, Engine)).

%% create_frame(+SessionId, +Kind, +Depth, +Goal, +InitialState, -FrameId)
%% Kind = query | meta | nested | object
%% Creates an engine running deepclause_mi:mi(Goal, InitialState, SessionId)
%% and registers it as a frame. The caller is responsible for depth-first
%% stepping: a parent frame is suspended while a child frame runs, so the
%% per-session result/signal slots are never concurrently pending.
create_frame(SessionId, Kind, Depth, Goal, InitialState, FrameId) :-
    create_frame_raw(SessionId, Kind, Depth,
        deepclause_mi:mi(Goal, InitialState, SessionId),
        FrameId).

%% step_frame(+FrameId, -Status, -Content, -Payload)
step_frame(FrameId, Status, Content, Payload) :-
    (   session_frame(FrameId, SessionId, _Kind, _Depth),
        session_frame_engine(FrameId, Engine)
    ->  step_engine_handle(SessionId, Engine, Status, Content, Payload)
    ;   Status = error,
        Content = 'No engine found for frame',
        Payload = none
    ).

%% step_engine_handle(+SessionId, +Engine, -Status, -Content, -Payload)
%% Shared stepping logic for both step_frame/4 and the legacy step_engine/4.
step_engine_handle(SessionId, Engine, Status, Content, Payload) :-
    catch(
        (   engine_next(Engine, Result)
        ->  process_engine_result(Result, Status, Content, Payload)
        ;   % Engine finished - return trace if enabled
            Status = finished,
            Content = '',
            (   session_trace_enabled(SessionId, true)
            ->  session_trace_list(SessionId, TraceLog),
                Payload = payload{trace: TraceLog}
            ;   Payload = none
            )
        ),
        Error,
        (   Error = process_exit(_)
        ->  Status = finished,
            Content = '',
            Payload = none
        ;   format(atom(ErrMsg), 'Engine error: ~w', [Error]),
            Status = error,
            Content = ErrMsg,
            (   session_trace_enabled(SessionId, true)
            ->  session_trace_list(SessionId, TraceLog),
                Payload = payload{trace: TraceLog}
            ;   Payload = none
            )
        )
    ).

%% end_frame(+FrameId)
%% Destroys the frame's engine and unregisters the frame. Also clears the
%% session's default-frame pointer if this frame was the default.
end_frame(FrameId) :-
    (   session_frame_engine(FrameId, Engine)
    ->  catch(engine_destroy(Engine), _, true)
    ;   true
    ),
    (   session_frame(FrameId, SessionId, _, _)
    ->  retractall(session_default_frame(SessionId, FrameId))
    ;   true
    ),
    retractall(session_frame_engine(FrameId, _)),
    retractall(session_frame(FrameId, _, _, _)).

%% ============================================================
%% REPL Session and Goal Mode (M1)
%% ============================================================
%%
%% A REPL session owns a persistent living module. Unlike create_engine/6,
%% which is tied to a single run and destroyed by destroy_engine/1, a session
%% lives across inputs; reset/clear_session empties it without tearing down the
%% process-level SWI instance.

%% create_session(+SessionId, +Params, +HarnessMemory, +MetaMemory)
create_session(SessionId, Params, HarnessMemory, MetaMemory) :-
    retractall(session_params(SessionId, _)),
    assertz(session_params(SessionId, Params)),
    (   get_dict(trace, Params, true)
    ->  TraceEnabled = true
    ;   TraceEnabled = false
    ),
    retractall(session_trace_enabled(SessionId, _)),
    assertz(session_trace_enabled(SessionId, TraceEnabled)),
    reset_trace_store(SessionId),
    retractall(session_repl_memory(SessionId, _)),
    assertz(session_repl_memory(SessionId, HarnessMemory)),
    retractall(session_meta_memory(SessionId, _)),
    assertz(session_meta_memory(SessionId, MetaMemory)),
    retractall(session_repl_mode(SessionId, _)),
    assertz(session_repl_mode(SessionId, true)),
    retractall(session_frozen(SessionId, _)),
    assertz(session_frozen(SessionId, false)),
    retractall(session_locked(SessionId, _)),
    assertz(session_locked(SessionId, false)),
    % Stored as an atom. The host sends a JS string, and an atom and a string
    % that print identically are not `==`, so normalize once here rather than at
    % every comparison.
    (   get_dict(sandbox, Params, SandboxRaw)
    ->  sandbox_kind_atom(SandboxRaw, SandboxKind)
    ;   SandboxKind = 'clean-room'
    ),
    retractall(session_sandbox_backend(SessionId, _)),
    assertz(session_sandbox_backend(SessionId, SandboxKind)),
    repl_inject_workspace_predicates(SessionId),
    install_builtin_tools(SessionId).

%% repl_abolish_user_predicates(+SessionId)
%% Removes only the harness's own predicates; imported builtins are untouched.
repl_abolish_user_predicates(SessionId) :-
    (   current_module(SessionId)
    ->  findall(Name/Arity,
            (   current_predicate(SessionId:Name/Arity),
                repl_user_predicate(SessionId, Name, Arity)
            ),
            UserPreds0),
        sort(UserPreds0, UserPreds),
        forall(member(Name/Arity, UserPreds),
            catch(abolish(SessionId:Name/Arity), _, true))
    ;   true
    ).

%% clear_session(+SessionId)
%% Empties the living module, ends all frames, and resets memories. Session
%% params (workspace/gas limit) are preserved so the REPL stays configured.
clear_session(SessionId) :-
    (   findall(FrameId, session_frame(FrameId, SessionId, _, _), FrameIds)
    ->  forall(member(FrameId, FrameIds), end_frame(FrameId))
    ;   true
    ),
    (   session_engine(SessionId, Engine)
    ->  catch(engine_destroy(Engine), _, true)
    ;   true
    ),
    retractall(session_engine(SessionId, _)),
    retractall(session_default_frame(SessionId, _)),
    retractall(session_repl_memory(SessionId, _)),
    assertz(session_repl_memory(SessionId, [])),
    retractall(session_meta_memory(SessionId, _)),
    assertz(session_meta_memory(SessionId, [])),
    retractall(repl_snapshot(SessionId, _)),
    retractall(session_user_tools(SessionId, _)),
    retractall(session_user_tool_schema(SessionId, _, _)),
    retractall(session_source_view(SessionId, _, _)),
    retractall(session_builtin_tool(SessionId, _)),
    retractall(session_harness_export(SessionId, _, _)),
    retractall(session_harness_import(SessionId, _, _, _)),
    repl_abolish_user_predicates(SessionId),
    install_builtin_tools(SessionId).

%% destroy_session(+SessionId)
%% Tears a REPL session down completely: clears the module/frames and removes
%% the session's dynamic bookkeeping so the process can host another session.
destroy_session(SessionId) :-
    clear_session(SessionId),
    retractall(session_repl_memory(SessionId, _)),
    retractall(session_meta_memory(SessionId, _)),
    retractall(session_repl_mode(SessionId, _)),
    retractall(session_frozen(SessionId, _)),
    retractall(session_locked(SessionId, _)),
    retractall(session_directive(SessionId, _)),
    retractall(session_meta_catalog(SessionId, _)),
    retractall(session_dml_reference(SessionId, _)),
    retractall(session_authoring_examples(SessionId, _)),
    retractall(session_meta_template(SessionId, _)),
    retractall(session_harness_examples(SessionId, _)),
    retractall(session_prolog_snippets(SessionId, _)),
    retractall(session_last_commit(SessionId, _)),
    retractall(repl_snapshot(SessionId, _)),
    retractall(session_params(SessionId, _)),
    retractall(session_trace_enabled(SessionId, _)),
    reset_trace_store(SessionId).

%% load_code(+SessionId, +Code, -Error)
%% Parses DML source into the session module, running the normal source
%% preprocessing (task/prompt rewrite, interpolation, expand_term).
load_code(SessionId, Code, Error) :-
    catch(
        (   mi_clear_cut_classes(SessionId),
            guard_not_frozen(SessionId),
            retractall(session_harness_export(SessionId, _, _)),
            retractall(session_harness_import(SessionId, _, _, _)),
            parse_dml_string(Code, SessionId),
            Error = none
        ),
        LoadError,
        format(atom(Error), '~w', [LoadError])
    ).

%% repl_initial_state(+SessionId, +FrameKind, -InitialState)
%% Builds the state{} threaded through a REPL frame. M1 seeds harness memory
%% from session_repl_memory/2; M4 adds the meta/scratch slots.
repl_initial_state(SessionId, FrameKind, InitialState) :-
    session_params(SessionId, Params),
    (   get_dict(gas_limit, Params, GasLimit)
    ->  true
    ;   GasLimit = -1
    ),
    % Two-level memory: meta (code-writing) and harness (runtime) are kept
    % apart. The state carries the slot so write-back goes to the right one.
    (   FrameKind == meta
    ->  MemorySlot = meta,
        (   session_meta_memory(SessionId, Memory)
        ->  true
        ;   Memory = []
        )
    ;   MemorySlot = harness,
        (   session_repl_memory(SessionId, Memory)
        ->  true
        ;   Memory = []
        )
    ),
    InitialState = state{
        memory: Memory,
        params: Params,
        context_stack: [],
        depth: 0,
        gas_remaining: GasLimit,
        memory_slot: MemorySlot,
        frame_kind: FrameKind
    }.

%% query_start(+SessionId, +Text, +FrameKind, +InitialState, -Error)
%% Parses and preprocesses a goal string, then creates a frame running
%% repl_solve/4. The frame becomes the session's default frame so that
%% step_engine/4 and the runner can drive it.
query_start(SessionId, Text, FrameKind, InitialState, Error) :-
    catch(
        (   release_stale_resources(SessionId),
            read_repl_goal(SessionId, Text, Goal, Names),
            create_frame_raw(SessionId, FrameKind, 0,
                deepclause_mi:repl_solve(Goal, Names, SessionId, InitialState),
                FrameId),
            retractall(session_default_frame(SessionId, _)),
            assertz(session_default_frame(SessionId, FrameId)),
            session_frame_engine(FrameId, Engine),
            retractall(session_engine(SessionId, _)),
            assertz(session_engine(SessionId, Engine)),
            Error = none
        ),
        QueryError,
        format(atom(Error), '~w', [QueryError])
    ).

%% ensure_full_stop(+Text, -TextWithStop)
%% Appends a terminating full stop + newline when the goal text lacks one, so
%% both `goal: p(X).` and `-g "p(X)"` read cleanly.
ensure_full_stop(Text, Text1) :-
    atom_string(TextAtom, Text),
    (   atom_ends_with_stop(TextAtom)
    ->  atom_concat(TextAtom, '\n', Text1)
    ;   atom_concat(TextAtom, '.\n', Text1)
    ).

%% atom_ends_with_stop(+Atom)
%% True when the last non-whitespace character is a full stop. A naive
%% "ends with ." test would append an extra full stop to any block that ends
%% with a newline, and read_term/3 then fails on the lone '.' (end_of_clause).
atom_ends_with_stop(TextAtom) :-
    atom_string(TextAtom, TextStr),
    string_length(TextStr, Len0),
    trim_trailing_ws(TextStr, Len0, Len),
    Len > 0,
    Pos is Len - 1,
    sub_string(TextStr, Pos, 1, _, ".").

trim_trailing_ws(Str, Len0, Len) :-
    (   Len0 > 0,
        Pos is Len0 - 1,
        sub_string(Str, Pos, 1, _, Ch),
        ( Ch == " " ; Ch == "\t" ; Ch == "\n" ; Ch == "\r" )
    ->  Len1 is Len0 - 1,
        trim_trailing_ws(Str, Len1, Len)
    ;   Len = Len0
    ).

%% read_repl_goal(+SessionId, +Text, -Goal, -Names)
%% Names is the read_term variable_names list (Name=Var), used to render
%% bindings for solution events.
read_repl_goal(SessionId, Text, Goal, Names) :-
    catch(read_repl_goal_once(SessionId, Text, Goal, Names), ReadError,
        (   repl_clp_operator_error(ReadError),
            repl_install_clp_operators(SessionId)
        ->  read_repl_goal_once(SessionId, Text, Goal, Names)
        ;   throw(ReadError)
        )).

read_repl_goal_once(SessionId, Text, Goal, Names) :-
    % read_term/3 requires a full stop; REPL callers may omit it (`-g "p(X)"`).
    ensure_full_stop(Text, Text1),
    open_string(Text1, Stream),
    read_term(Stream, RawGoal, [module(SessionId), variable_names(Names0)]),
    close(Stream),
    (   RawGoal == end_of_file
    ->  throw(error(syntax_error('empty goal'), _))
    ;   true
    ),
    % Apply only the goal-relevant source transforms. Do NOT run
    % preprocess_loaded_term/3 here: its file-load term expansion flattens a
    % list goal such as ["file.dml"] into its elements.
    transform_task_calls(RawGoal, Names0, Transformed),
    % Use the body expander (not expand_term_interp/3) so a `{Var}` string is
    % hoisted into a goal *before* the goal that uses it. expand_term_interp
    % embeds the interpolation term in the argument position instead, which is
    % wrong for a raw goal such as verify(X, "Is {X} > 0?", V).
    expand_body_interp(Transformed, Names0, Interpolated),
    % `Dict.key` is expanded when a clause is asserted, but an `execute` goal is
    % read and called directly, so it used to reach `'.'/2` and silently return
    % the term `_{a:1}.a` instead of 1.
    (   catch(expand_dict_dots(Interpolated, Expanded), _, fail)
    ->  Goal = Expanded
    ;   Goal = Interpolated
    ),
    Names = Names0.

%% repl_clp_operator_error(+Error)
%% `X #> 3` in a goal is a *syntax* error until the CLP operators are declared
%% in the session module: the docs tell the agent to run CLP with `execute`, and
%% without this it got `syntax_error(operator_expected)` and no hint.
repl_clp_operator_error(error(syntax_error(operator_expected), _)).

repl_install_clp_operators(SessionId) :-
    % Import predicates *and* operators, into the session module and the
    % meta-interpreter's module: the goal is read against the session and run
    % through `deepclause_mi`.
    forall(member(Library, [clpfd, clpr, clpq]),
        catch(repl_load_clp_library(SessionId, Library), _, true)).

repl_load_clp_library(SessionId, Library) :-
    catch(SessionId:use_module(library(Library)), _, true),
    catch(import_library_into_mi(library(Library)), _, true).

%% repl_solve(+Goal, +Names, +SessionId, +State)
%% Enumerating goal-mode solver. Yields one solution(Bindings, Deterministic)
%% per answer and fails so engine_next/2 backtracks for the next solution.
%% answer/1 commits (throws '$answer_commit') and stops enumeration.
%% mi/3 is deliberately not used: it cuts after the first solution.
repl_solve(Goal, Names, SessionId, State) :-
    nb_setval(current_session_id, SessionId),
    catch(
        repl_solve_loop(Goal, Names, SessionId, State),
        Error,
        % `answer/1` and `suspend/1` both stop enumeration, and both have already
        % yielded to the host (the answer text, or the continuation). Anything else
        % is a real error.
        (   Error == '$answer_commit'
        ->  true
        ;   Error == '$suspend_commit'
        ->  true
        ;   throw(Error)
        )
    ).

repl_solve_loop(Goal, Names, SessionId, State) :-
    (   mi_native_query(SessionId, Goal)
    ->  % A cut in a query commits the query itself. A pure query has no
        % state to thread, so it can run natively and get real cut semantics.
        call(SessionId:Goal),
        StateOut = State
    ;   mi_call(Goal, State, StateOut)
    ),
    collect_bindings(Names, Bindings),
    store_memory_for_state(SessionId, StateOut),
    engine_yield(solution(Bindings, false)),
    fail.

%% collect_bindings(+Names, -Bindings)
%% Bindings is a list of Name-RenderedText. Unbound variables render as '_'.
collect_bindings(Names, Bindings) :-
    findall(Name-Text,
        (   member(Name=Var, Names),
            render_binding(Var, Text)
        ),
        Bindings).

render_binding(Var, '_') :-
    var(Var),
    !.
render_binding(Value, Text) :-
    with_output_to(string(Text), write_term(Value, [quoted(true), max_depth(20)])).

%% store_memory_for_state(+SessionId, +State)
%% Writes the threaded memory back to the slot named by the state.
store_memory_for_state(SessionId, State) :-
    (   is_dict(State),
        get_dict(memory, State, Memory)
    ->  (   get_dict(memory_slot, State, meta)
        ->  retractall(session_meta_memory(SessionId, _)),
            assertz(session_meta_memory(SessionId, Memory))
        ;   retractall(session_repl_memory(SessionId, _)),
            assertz(session_repl_memory(SessionId, Memory))
        )
    ;   true
    ).

%% repl_listing(+SessionId, +Filter, -Text)
%% Read-only listing used by the meta tool and the `listing.` REPL command.
repl_listing(SessionId, Filter, Text) :-
    with_output_to(string(Text), repl_listing_output(SessionId, Filter)).

%% repl_listing(+Filter, -Text) uses the current session id.
repl_listing(Filter, Text) :-
    get_session_id(SessionId),
    repl_listing(SessionId, Filter, Text).

repl_listing_output(SessionId, Filter) :-
    (   Filter == tools
    ->  repl_listing_tools(SessionId, false)
    ;   Filter == 'tools:all'
    ->  repl_listing_tools(SessionId, true)
    ;   Filter == scripts
    ->  repl_listing_scripts(SessionId)
    ;   Filter == history
    ->  repl_history_listing(SessionId)
    ;   (   current_predicate(SessionId:module_doc/1),
            SessionId:module_doc(Skill)
        ->  format("skill: ~w~n~n", [Skill])
        ;   true
        ),
        findall(Name/Arity,
            (   current_predicate(SessionId:Name/Arity),
                repl_user_predicate(SessionId, Name, Arity)
            ),
            Preds0),
        sort(Preds0, Preds),
        forall(member(Name/Arity, Preds),
            (   repl_listing_match(Filter, Name, Arity),
                \+ repl_annotation_predicate(Name, Arity)
            ->  format("~w/~w~n", [Name, Arity]),
                (   current_predicate(SessionId:doc/2),
                    SessionId:doc(Name/Arity, DocText)
                ->  format("  % ~w~n", [DocText])
                ;   true
                ),
                repl_listing_tool_line(SessionId, Name, Arity),
                (   session_source_view(SessionId, Name/Arity, SourceView)
                ->  format("~w", [SourceView])
                ;   functor(Head, Name, Arity),
                    forall(clause(SessionId:Head, ClauseBody), print_user_clause(Head, ClauseBody))
                )
            ;   true
            )
        ),
        findall(Name/Arity-TargetModule,
            (   session_harness_import(SessionId, Name/Arity, TargetModule, _),
                repl_listing_match(Filter, Name, Arity)
            ),
            Imports0),
        sort(Imports0, Imports),
        forall(member(Name/Arity-TargetModule, Imports),
            format("~w/~w  [imported from ~w, read-only]~n", [Name, Arity, TargetModule])
        ),
        repl_listing_tool_summary(SessionId)
    ).

%% repl_listing_scripts(+SessionId): the linked script files, which are
%% annotations rather than predicates.
repl_listing_scripts(SessionId) :-
    (   current_predicate(SessionId:script_file/2)
    ->  findall(Name-Path,
            (   SessionId:script_file(Name, Path),
                ( atom(Path) ; string(Path) )
            ),
            Links0),
        sort(Links0, Links),
        (   Links == []
        ->  format("no script_file/2 links.~n")
        ;   forall(member(Name-Path, Links), format("~w -> ~w~n", [Name, Path]))
        )
    ;   format("no script_file/2 links.~n")
    ).

%% repl_listing_tool_line(+SessionId, +Name, +Arity)
%% A tool annotation is stored outside the clause database, so `listing` used to
%% show a predicate with no hint that a nested agent can call it — an agent that
%% had just added a tool could not confirm it from the listing, and added it
%% again.
repl_listing_tool_line(SessionId, Name, Arity) :-
    session_user_tools(SessionId, Name),
    session_user_tool_arity(SessionId, Name, Arity),
    !,
    session_user_tool_head(SessionId, Name, Head),
    ( session_user_tool_types(SessionId, Name, Types) -> true ; Types = none ),
    ( session_user_tool_desc(SessionId, Name, Desc), Desc \== none -> true ; Desc = "" ),
    (   Types == none
    ->  format("  % tool ~q — ~w~n", [Head, Desc])
    ;   format("  % tool ~q ~w — ~w~n", [Head, Types, Desc])
    ).
repl_listing_tool_line(_, _, _).

%% repl_listing_tool_summary(+SessionId): one line at the end of `all`.
repl_listing_tool_summary(SessionId) :-
    findall(ToolName/Arity,
        (   session_user_tools(SessionId, ToolName),
            \+ session_builtin_tool(SessionId, ToolName),
            session_user_tool_arity(SessionId, ToolName, Arity)
        ),
        Tools0),
    sort(Tools0, Tools),
    (   Tools == []
    ->  true
    ;   format("~ntools: ~w~n", [Tools])
    ).

%% repl_listing_tools(+SessionId, +IncludeBuiltins)
%% User tools first and compact; the built-in form tools only on request. The
%% old listing led with seven built-ins as raw schema dicts, which buried the
%% harness's own tools.
repl_listing_tools(SessionId, IncludeBuiltins) :-
    findall(ToolName/Arity,
        (   session_user_tools(SessionId, ToolName),
            session_user_tool_arity(SessionId, ToolName, Arity),
            (   IncludeBuiltins == true
            ->  true
            ;   \+ session_builtin_tool(SessionId, ToolName)
            )
        ),
        Tools0),
    sort(Tools0, Tools),
    (   Tools == []
    ->  format("no tools registered. A tool is tool(Head, \"description\", [InputTypes]) :- Delegate.~n")
    ;   forall(member(ToolName/Arity, Tools),
            (   session_user_tool_head(SessionId, ToolName, Head),
                ( session_user_tool_types(SessionId, ToolName, Types) -> true ; Types = none ),
                ( session_user_tool_desc(SessionId, ToolName, Desc), Desc \== none -> true ; Desc = "" ),
                format("~w/~w~n  % tool ~q", [ToolName, Arity, Head]),
                (   Types == none
                ->  true
                ;   format(" ~w", [Types])
                ),
                format(" — ~w~n", [Desc]),
                (   SessionId:tool_source(ToolName, Source)
                ->  format("~w~n", [Source])
                ;   true
                )
            ))
    ).

%% A filter either names a predicate (`name/arity`), names a prefix, or is `all`.
%% Anything else matches **nothing**.
%%
%% There used to be a final `repl_listing_match(_, _, _)` catch-all, which turned any
%% filter it did not understand into "the whole module" — silently. `listing('alpha/1')`
%% therefore listed every predicate, so the side view's drill-down showed the module
%% instead of the predicate under the cursor.
repl_listing_match(all, _, _) :- !.
repl_listing_match(Name/Arity, Name, Arity) :- !.
repl_listing_match(Filter, Name, _) :-
    atom(Filter),
    !,
    (   sub_atom(Name, 0, _, _, Filter)
    ;   sub_atom(Filter, 0, _, _, Name)
    ).
repl_listing_match(_, _, _) :-
    fail.

%% repl_user_predicate(+SessionId, +Name, +Arity)
%% Excludes reserved and internal predicates from listing/export.
repl_user_predicate(_SessionId, Name, _Arity) :-
    repl_reserved_name(Name),
    !,
    fail.
repl_user_predicate(_SessionId, Name, _Arity) :-
    internal_session_predicate(Name),
    !,
    fail.
repl_user_predicate(_SessionId, Name, _Arity) :-
    history_predicate(Name),
    !,
    fail.
%% Runtime-installed tools (the built-in form tools) are visible to `task/N` but
%% are not part of the harness: they do not appear in `listing`, the manifest's
%% predicates, the exported clauses, or the counts.
repl_user_predicate(SessionId, Name, _Arity) :-
    session_builtin_tool(SessionId, Name),
    !,
    fail.
repl_user_predicate(SessionId, Name, Arity) :-
    % User DML clauses are asserted (interpreted) into the session module.
    % Exclude predicates imported via use_module (e.g. library(clpfd)) and
    % foreign/builtin predicates. Build a callable head rather than a predicate
    % indicator: predicate_property/2 wants a goal (Module:Goal).
    functor(Head, Name, Arity),
    predicate_property(SessionId:Head, interpreted),
    \+ predicate_property(SessionId:Head, imported_from(_)),
    \+ predicate_property(SessionId:Head, foreign).

internal_session_predicate(param).
internal_session_predicate(param_decl).
internal_session_predicate(tool).
internal_session_predicate(tool_source).
internal_session_predicate('__session__').
internal_session_predicate(Name) :- workspace_predicate_name(Name).

%% history_predicate(+Name)
%% Runtime-owned harness-history facts. Excluded from the user predicate set (so
%% they are neither listed as harness predicates nor exported nor replaced by a
%% commit) and protected from user definition -- but CALLABLE from DML, so the
%% harness can query what happened in previous sessions.
history_predicate(Name) :-
    atom(Name),
    sub_atom(Name, 0, _, _, harness_).

%% repl_reserved_name(+Name)
%% Names owned by the REPL runtime. M4 uses repl_reserved/1 to refuse goals
%% that try to re-enter or shadow the REPL control surface.
%% Any repl_*/meta_* name is reserved (namespace guard), plus the explicit
%% control names below. repl_delete is a protected exception for definition
%% purposes (see repl_protected_name/1).
repl_reserved_name(Name) :-
    atom(Name),
    (   sub_atom(Name, 0, _, _, repl_)
    ;   sub_atom(Name, 0, _, _, meta_)
    ).

repl_reserved_name(repl_meta_prompt).
repl_reserved_name(repl_extract_code).
repl_reserved_name(repl_reserved).
repl_reserved_name(repl_reserved_name).
repl_reserved_name(repl_tool_catalog).
repl_reserved_name(repl_listing).
repl_reserved_name(repl_assert).
repl_reserved_name(require_sandbox).
repl_reserved_name(repl_retract).
repl_reserved_name(repl_delete).
repl_reserved_name(repl_freeze).
repl_reserved_name(repl_unfreeze).
repl_reserved_name(repl_is_frozen).
repl_reserved_name(repl_solve).
repl_reserved_name(repl_initial_state).
repl_reserved_name(repl_user_predicate).
repl_reserved_name(query_start).
repl_reserved_name(read_repl_goal).
repl_reserved_name(create_session).
repl_reserved_name(clear_session).
repl_reserved_name(destroy_session).
repl_reserved_name(create_frame).
repl_reserved_name(create_frame_raw).
repl_reserved_name(step_frame).
repl_reserved_name(end_frame).
repl_reserved_name(frame_info).
repl_reserved_name(default_frame).
repl_reserved_name(load_code).
repl_reserved_name(freeze).
repl_reserved_name(unfreeze).
repl_reserved_name(reset).
repl_reserved_name(export).

%% repl_reserved(+TermOrNameArity)
repl_reserved(Name) :-
    atom(Name),
    repl_reserved_name(Name).
repl_reserved(Name/Arity) :-
    atom(Name),
    integer(Arity),
    repl_reserved_name(Name).
repl_reserved(Term) :-
    compound(Term),
    functor(Term, Name, _),
    repl_reserved_name(Name).

%% ============================================================
%% Freeze Lock and Export (M2)
%% ============================================================

%% repl_freeze(+SessionId)
%% Makes the living module read-only. Queries, `execute`, and nested task()
%% calls still work; only mutation is refused.
repl_freeze(SessionId) :-
    retractall(session_frozen(SessionId, _)),
    assertz(session_frozen(SessionId, true)).

%% repl_lock(+SessionId)
%% Irreversibly freezes: repl_unfreeze/1 refuses. Used by --locked.
repl_lock(SessionId) :-
    repl_freeze(SessionId),
    retractall(session_locked(SessionId, _)),
    assertz(session_locked(SessionId, true)).

%% repl_unfreeze(+SessionId)
repl_unfreeze(SessionId) :-
    (   session_locked(SessionId, true)
    ->  throw(error(permission_error(modify, locked_harness, SessionId),
                context(repl_unfreeze/1, 'harness is locked; unfreeze is disabled')))
    ;   retractall(session_frozen(SessionId, _)),
        assertz(session_frozen(SessionId, false))
    ).

%% repl_is_frozen(+SessionId)
repl_is_frozen(SessionId) :-
    session_frozen(SessionId, true),
    !.

%% repl_try_unfreeze(+SessionId, -Error)
%% Non-throwing wrapper so the host can report a locked harness cleanly.
repl_try_unfreeze(SessionId, Error) :-
    catch(repl_unfreeze(SessionId), UnfreezeError,
        format(atom(Error), '~w', [UnfreezeError])),
    (   var(Error)
    ->  Error = none
    ;   true
    ).

%% guard_not_frozen(+SessionId)
%% Shared mutation guard for assert/retract/consult/load.
guard_not_frozen(SessionId) :-
    (   session_frozen(SessionId, true)
    ->  throw(error(permission_error(modify, frozen_harness, SessionId),
                context(mi_call/3, 'harness is frozen; assert/retract/load are disabled')))
    ;   true
    ).

%% record_directive(+SessionId, +Directive)
record_directive(SessionId, Directive) :-
    (   session_directive(SessionId, Directive)
    ->  true
    ;   assertz(session_directive(SessionId, Directive))
    ).

%% ---- Export (serialization) ----

%% export_harness(+SessionId, +Header, -Text)
%% Deterministically serialize the living module into self-contained DML:
%% directives, tools, embedded scripts, then user predicates sorted name/arity.
export_harness(SessionId, Header, Text) :-
    with_output_to(string(Text), export_harness_output(SessionId, Header)).

%% repl_shell_json(+SessionId, -Json)
%%
%% How the harness wants to be presented in Work mode. Two shapes are accepted:
%%
%%   shell(agent([system("…"), host_tools(show_image, execute)]),
%%         workflows([name("Check mail"), predicate([goal(check_mail), args([(string:"Account")])])]),
%%         welcome("## …")).
%%
%%   shell(workflow([goal(entry_point), args([(string:"Param 1")])])).
%%
%% A `shell(_{...})` dict is the third form. Everything is normalized to one
%% JSON object; a harness without a shell is `null` and Work keeps its old view.
repl_shell_json(SessionId, Json) :-
    (   repl_shell_spec(SessionId, Spec)
    ->  atom_json_dict(Json, Spec, [])
    ;   Json = "null"
    ).

repl_shell_spec(SessionId, Spec) :-
    (   clause(SessionId:shell(One), true)
    ->  shell_from_one(One, Spec)
    ;   clause(SessionId:shell(Agent, Workflows, Welcome), true)
    ->  shell_from_parts(Agent, Workflows, Welcome, Spec)
    ;   current_predicate(SessionId:workflow/1),
        findall(Entry, clause(SessionId:workflow(Entry),true), [Declared]),
        repl_workflow_literal(Declared),workflow_from(Declared,Workflow),
        Spec=shell_spec{kind:workflow,system:"Execute the declared workflow.",hostTools:[],tools:[],workflows:[Workflow],welcome:""}
    ).

shell_from_one(workflow(Items), Spec) :-
    !,
    workflow_from(workflow(Items), Workflow),
    Spec = shell_spec{kind: workflow, system: "", hostTools: [], tools: [], workflows: [Workflow], welcome: ""}.
shell_from_one(Dict, Spec) :-
    is_dict(Dict),
    !,
    shell_from_dict(Dict, Spec).
shell_from_one(agent(Items), Spec) :-
    !,
    agent_items(Items, System, Tools),
    Spec = shell_spec{kind: agent, system: System, hostTools: Tools, tools: [], workflows: [], welcome: ""}.

shell_from_parts(AgentTerm, WorkflowsTerm, WelcomeTerm, Spec) :-
    agent_term(AgentTerm, System, Tools),
    workflows_term(WorkflowsTerm, Workflows),
    (   WelcomeTerm = welcome(Welcome0)
    ->  text_value(Welcome0, Welcome)
    ;   text_value(WelcomeTerm, Welcome)
    ),
    Spec = shell_spec{kind: agent, system: System, hostTools: Tools, tools: [], workflows: Workflows, welcome: Welcome}.

shell_from_dict(Dict, Spec) :-
    (   get_dict(kind, Dict, Kind0)
    ->  text_value(Kind0, Kind)
    ;   shell_infer_kind(Dict, Kind)
    ),
    (   get_dict(system, Dict, Sys0) -> text_value(Sys0, System) ; System = "" ),
    (   get_dict(host_tools, Dict, Tools0)
    ->  host_tools_value(Tools0, Tools)
    ;   get_dict(hostTools, Dict, Tools1)
    ->  host_tools_value(Tools1, Tools)
    ;   Tools = ["show_image", "execute"]
    ),
    (   get_dict(tools, Dict, ToolsList0) -> tools_term(ToolsList0, ToolSpecs) ; ToolSpecs = [] ),
    (   get_dict(workflows, Dict, Wfs0) -> workflows_term(Wfs0, Workflows) ; Workflows = [] ),
    (   get_dict(welcome, Dict, Welcome0) -> text_value(Welcome0, Welcome) ; Welcome = "" ),
    Base = shell_spec{kind: Kind, system: System, hostTools: Tools, tools: ToolSpecs, workflows: Workflows, welcome: Welcome},
    (   get_dict(hooks, Dict, Hooks0)
    ->  is_dict(Hooks0), dict_pairs(Hooks0, _, Pairs),
        maplist(shell_hook_pair, Pairs, HookPairs),
        dict_pairs(Hooks, hooks, HookPairs), put_dict(hooks, Base, Hooks, WithHooks)
    ;   WithHooks = Base
    ),
    ( get_dict(inbox, Dict, Inbox) -> put_dict(inbox, WithHooks, Inbox, Spec) ; Spec = WithHooks ).

shell_hook_pair(Key-Value, Key-Text) :- text_value(Value, Text).

shell_infer_kind(Dict, Kind) :-
    (   get_dict(system, Dict, _)
    ;   get_dict(host_tools, Dict, _)
    ;   get_dict(hostTools, Dict, _)
    ),
    !,
    Kind = agent.
shell_infer_kind(_, workflow).

agent_term(agent(Items), System, Tools) :- !, agent_items(Items, System, Tools).
agent_term(Items, System, Tools) :- is_list(Items), !, agent_items(Items, System, Tools).
agent_term(_, "", ["show_image", "execute"]).

agent_items(Items, System, Tools) :-
    (   member(system(S), Items) -> text_value(S, System) ; System = "" ),
    (   member(Term, Items),
        compound(Term),
        ( compound_name_arity(Term, host_tools, _) ; compound_name_arity(Term, hostTools, _) )
    ->  Term =.. [_|Args],
        host_tools_args(Args, Tools)
    ;   Tools = ["show_image", "execute"]
    ).

host_tools_args([Single], Tools) :-
    is_list(Single),
    !,
    host_tools_value(Single, Tools).
host_tools_args(Args, Tools) :-
    maplist(text_value, Args, Tools).

host_tools_value(Tools, Normalized) :-
    (   is_list(Tools)
    ->  maplist(text_value, Tools, Normalized)
    ;   Normalized = []
    ).

workflows_term(workflows(Items), Workflows) :- !, workflows_list(Items, Workflows).
workflows_term(Items, Workflows) :- is_list(Items), !, workflows_list(Items, Workflows).
workflows_term(Item, [Workflow]) :- workflow_from(Item, Workflow).

workflows_list([], []).
workflows_list([name(Name), predicate(Pred)|Rest], [Workflow|Workflows]) :-
    !,
    text_value(Name, N),
    workflow_from_parts(N, Pred, Workflow),
    workflows_list(Rest, Workflows).
workflows_list([name(Name), workflow(Pred)|Rest], [Workflow|Workflows]) :-
    !,
    text_value(Name, N),
    workflow_from_parts(N, Pred, Workflow),
    workflows_list(Rest, Workflows).
workflows_list([Item|Rest], [Workflow|Workflows]) :-
    workflow_from(Item, Workflow),
    workflows_list(Rest, Workflows).

workflow_from(Dict, Workflow) :-
    is_dict(Dict),
    !,
    workflow_dict_parts(Dict, Name, Goal, Inputs, Outputs),
    Base = shell_workflow{name: Name, goal: Goal, inputs: Inputs, outputs: Outputs},
    (get_dict(description,Dict,Desc0) -> text_value(Desc0,Description),put_dict(description,Base,Description,Workflow) ; Workflow=Base).

workflow_dict_parts(Dict, Name, Goal, Inputs, Outputs) :-
    ( get_dict(name, Dict, Name0) -> text_value(Name0, Name) ; Name = "" ),
    ( get_dict(goal, Dict, Goal0) -> text_value(Goal0, Goal) ; Goal = "" ),
    ( get_dict(inputs, Dict, In0) -> workflow_args(In0, Inputs)
    ; get_dict(args, Dict, Args0) -> workflow_args(Args0, Inputs)
    ; Inputs = []
    ),
    ( get_dict(outputs, Dict, Out0) -> workflow_args(Out0, Outputs) ; Outputs = [] ).

tool_from(Dict, Tool) :-
    is_dict(Dict),
    !,
    workflow_dict_parts(Dict, Name, Goal, Inputs, Outputs),
    ( get_dict(description, Dict, Desc0) -> text_value(Desc0, Description) ; Description = "" ),
    Tool = shell_tool{name: Name, goal: Goal, inputs: Inputs, outputs: Outputs, description: Description}.

tools_term(Tools, ToolsOut) :-
    ( is_list(Tools) -> maplist(tool_from, Tools, ToolsOut) ; ToolsOut = [] ).
workflow_from(workflow(Name, Pred), Workflow) :- !, text_value(Name, N), workflow_from_parts(N, Pred, Workflow).
workflow_from(workflow(Pred), Workflow) :- !, workflow_from_parts("", Pred, Workflow).
workflow_from(predicate(Pred), Workflow) :- !, workflow_from_parts("", Pred, Workflow).

workflow_from_parts(Name, Pred, Workflow) :-
    (   Pred = predicate(Items) -> true ; Items = Pred ),
    (   is_list(Items)
    ->  (   member(goal(Goal0), Items) -> text_value(Goal0, Goal) ; Goal = "" ),
        (   member(inputs(Inputs0), Items) -> workflow_args(Inputs0, Inputs)
        ;   member(args(Args0), Items) -> workflow_args(Args0, Inputs)
        ;   Inputs = []
        ),
        (   member(outputs(Outputs0), Items) -> workflow_args(Outputs0, Outputs) ; Outputs = [] )
    ;   text_value(Pred, Goal), Inputs = [], Outputs = []
    ),
    (   Name == "" -> WorkflowName = Goal ; WorkflowName = Name ),
    Workflow = shell_workflow{name: WorkflowName, goal: Goal, inputs: Inputs, outputs: Outputs}.

workflow_args(Args, Normalized) :-
    (   Args = args(Inner) -> true ; Inner = Args ),
    (   is_list(Inner) -> maplist(workflow_arg, Inner, Normalized) ; Normalized = [] ).

workflow_arg(Type:Label, shell_arg{name: Name, type: TypeText}) :-
    !,
    text_value(Label, Name),
    text_value(Type, TypeText).
workflow_arg(Dict, Arg) :-
    is_dict(Dict),
    !,
    ( get_dict(name, Dict, N0) -> text_value(N0, Name) ; Name = "" ),
    ( get_dict(type, Dict, T0) -> text_value(T0, TypeText) ; TypeText = "string" ),
    workflow_arg_metadata([description,required,default], Dict, shell_arg{name:Name,type:TypeText}, Arg).
workflow_arg(arg(Name0, Type0), shell_arg{name: Name, type: TypeText}) :-
    !,
    text_value(Name0, Name),
    text_value(Type0, TypeText).
workflow_arg(Value, shell_arg{name: Value, type: "string"}) :- atom(Value), !.
workflow_arg(Value, shell_arg{name: Value, type: "string"}) :- string(Value), !.
workflow_arg(_, shell_arg{name: "", type: "string"}).

workflow_arg_metadata([], _, Arg, Arg).
workflow_arg_metadata([Key|Keys], Dict, In, Out) :-
    ( get_dict(Key, Dict, Value) -> Next=In.put(Key,Value) ; Next=In ),
    workflow_arg_metadata(Keys, Dict, Next, Out).

text_value(Value, Text) :-
    (   string(Value) -> Text = Value
    ;   atom(Value) -> atom_string(Value, Text)
    ;   number(Value) -> number_string(Value, Text)
    ;   Text = ""
    ).

%% repl_display_harness(+SessionId, -Text)
%% The same module as `export_harness/3`, but for humans: clauses come from the
%% stored source view, so variable names, `{Var}` and `schema(...)` are the ones
%% the author wrote. Export keeps its deterministic A/B numbering for hashing and
%% byte-stable round-trips.
repl_display_harness(SessionId, Text) :-
    with_output_to(string(Text), repl_display_output(SessionId)).

repl_display_output(SessionId) :-
    export_directives(SessionId),
    export_tools(SessionId),
    repl_display_clauses(SessionId).

repl_display_clauses(SessionId) :- repl_display_clauses(SessionId, []).
repl_display_clauses(SessionId, Excluded) :-
    findall(Name/Arity,
        (   current_predicate(SessionId:Name/Arity),
            export_user_predicate(SessionId, Name, Arity),
            \+ memberchk(Name/Arity, Excluded)
        ),
        Preds0),
    sort(Preds0, Preds),
    forall(member(Name/Arity, Preds),
        (   session_source_view(SessionId, Name/Arity, SourceView)
        ->  format("~w~n", [SourceView])
        ;   functor(Head, Name, Arity),
            forall(clause(SessionId:Head, Body), export_clause(Head, Body))
        )).

export_harness_output(SessionId, Header) :-
    (   Header == none
    ->  true
    ;   format("% ~w~n", [Header])
    ),
    export_directives(SessionId),
    export_tools(SessionId),
    export_clauses(SessionId).

export_directives(SessionId) :-
    findall(Directive, session_directive(SessionId, Directive), Directives0),
    sort(Directives0, Directives),
    forall(member(Directive, Directives), format(":- ~q.~n", [Directive])),
    (   Directives == []
    ->  true
    ;   nl
    ).

export_tools(SessionId) :-
    % Built-in tools are re-installed on load (install_builtin_tools/1), so they
    % are not written into the harness — an export carries the harness, not the
    % runtime.
    findall(Name,
        (   session_user_tool_schema(SessionId, Name, _),
            \+ session_builtin_tool(SessionId, Name)
        ),
        Names0),
    sort(Names0, Names),
    forall(member(Name, Names),
        (   SessionId:tool_source(Name, Source)
        ->  format("~w~n~n", [Source])
        ;   true
        )).

export_clauses(SessionId) :-
    findall(Name/Arity,
        (   current_predicate(SessionId:Name/Arity),
            export_user_predicate(SessionId, Name, Arity)
        ),
        Preds0),
    sort(Preds0, Preds),
    forall(member(Name/Arity, Preds),
        (   functor(Head, Name, Arity),
            forall(clause(SessionId:Head, Body), export_clause(Head, Body))
        )).

export_user_predicate(SessionId, Name, Arity) :-
    repl_user_predicate(SessionId, Name, Arity),
    \+ tool_predicate_name(Name).

%% export_clause(+Head, +Body)
%% Copy + numbervars the clause so variable names are deterministic (A, B, …),
%% which is required for byte-stable export → reload → export.
%% export_stats(+SessionId, -Clauses, -Tools, -Scripts)
export_stats(SessionId, Clauses, Tools, Scripts) :-
    findall(Name/Arity,
        (   current_predicate(SessionId:Name/Arity),
            export_user_predicate(SessionId, Name, Arity)
        ),
        Preds0),
    sort(Preds0, Preds),
    findall(Count,
        (   member(PredName/PredArity, Preds),
            functor(PredHead, PredName, PredArity),
            aggregate_all(count, clause(SessionId:PredHead, _), Count)
        ),
        PredCounts),
    sum_list(PredCounts, Clauses),
    findall(Name,
        (   session_user_tool_schema(SessionId, Name, _),
            \+ session_builtin_tool(SessionId, Name)
        ),
        ToolNames0),
    sort(ToolNames0, ToolNames),
    length(ToolNames, Tools),
    (   current_predicate(SessionId:script_file/2)
    ->  findall(Path, SessionId:script_file(_, Path), ScriptPaths0),
        sort(ScriptPaths0, ScriptPaths),
        length(ScriptPaths, Scripts)
    ;   Scripts = 0
    ).

export_clause(Head, Body) :-
    print_user_clause(Head, Body),
    nl.

%% format_tool_source(+Head, +Description, +Body, -SourceCode)
%% Source text for a tool, used by `listing(tools)` and export. Reverses the
%% load-time task/prompt rewrites so readers see `task/N`, not `task_named/3`.
%% Render a tool clause back to source for `listing`/`export`.
format_tool_source(Head, Description, Body, SourceCode) :-
    format_tool_source(Head, Description, none, Body, SourceCode).

%% With an explicit input-type list: `tool(Head, Desc, [object]) :- Body.`
format_tool_source(Head, Description, Types, Body, SourceCode) :-
    Types \== none,
    !,
    copy_term(Head-Description-Types-Body, NH-ND-NT-NB),
    numbervars(NH-ND-NT-NB, 0, _),
    clean_clause_body(NB, CleanBody),
    (   CleanBody == true
    ->  format(string(SourceCode), "tool(~q, ~q, ~q).", [NH, ND, NT])
    ;   format(string(SourceCode), "tool(~q, ~q, ~q) :-~n    ~q.", [NH, ND, NT, CleanBody])
    ).
format_tool_source(Head, none, _Types, Body, SourceCode) :-
    !,
    copy_term(Head-Body, NH-NB),
    numbervars(NH-NB, 0, _),
    clean_clause_body(NB, CleanBody),
    (   CleanBody == true
    ->  format(string(SourceCode), "tool(~q).", [NH])
    ;   format(string(SourceCode), "tool(~q) :-~n    ~q.", [NH, CleanBody])
    ).
format_tool_source(Head, Description, _Types, Body, SourceCode) :-
    copy_term(Head-Description-Body, NH-ND-NB),
    numbervars(NH-ND-NB, 0, _),
    clean_clause_body(NB, CleanBody),
    (   CleanBody == true
    ->  format(string(SourceCode), "tool(~q, ~q).", [NH, ND])
    ;   format(string(SourceCode), "tool(~q, ~q) :-~n    ~q.", [NH, ND, CleanBody])
    ).

%% print_user_clause(+Head, +Body)
%% Copy + numbervars for deterministic variable names, reverse the load-time
%% task/prompt rewrites (see clean_clause_body/2), then print in source form.
print_user_clause(Head, Body) :-
    copy_term(Head-Body, NumberedHead-NumberedBody),
    numbervars(NumberedHead-NumberedBody, 0, _),
    clean_clause_body(NumberedBody, CleanBody),
    (   CleanBody == true
    ->  format("~q.~n", [NumberedHead])
    ;   format("~q :-~n    ~q.~n", [NumberedHead, CleanBody])
    ).

tool_predicate_name(tool).
tool_predicate_name(tool_source).

%% repl_script_files(+SessionId, -Paths)
%% Workspace-relative files linked by script_file/2 facts; the host bundles them.
repl_script_files(SessionId, Paths) :-
    (   current_predicate(SessionId:script_file/2)
    ->  % Only literal paths count; a stray variable path is ignored.
        findall(Path,
            (   SessionId:script_file(_, Path),
                (atom(Path) ; string(Path))
            ),
            Paths0),
        sort(Paths0, Paths)
    ;   Paths = []
    ).

%% repl_materialize_embedded(+SessionId)
%% Writes every embedded_file(Path, Content) fact to its workspace path. Used
%% after loading a single-file .dml export (where linked scripts are inlined).
repl_materialize_embedded(SessionId) :-
    (   current_predicate(SessionId:embedded_file/2)
    ->  forall(SessionId:embedded_file(Path, Content),
            (   catch(
                    (   file_directory_name(Path, Dir),
                        make_directory_path(Dir),
                        setup_call_cleanup(
                            open(Path, write, Stream),
                            format(Stream, "~s", [Content]),
                            close(Stream))
                    ),
                    _,
                    true
                )
            ))
    ;   true
    ).

%% ============================================================
%% Prompt Mode (M3)
%% ============================================================

%% repl_protected_name(+Name)
%% Reserved names that generated code may not (re)define. repl_delete is a
%% legitimate harness directive and is allowed through.
repl_protected_name(Name) :-
    history_predicate(Name).
repl_protected_name(Name) :-
    repl_reserved_name(Name),
    Name \== repl_delete.

repl_protected_clause((Head :- _)) :-
    callable(Head),
    functor(Head, Name, _),
    repl_protected_name(Name).
repl_protected_clause(Head) :-
    callable(Head),
    functor(Head, Name, _),
    repl_protected_name(Name).

%% repl_set_meta_catalog(+SessionId, +CatalogText)
repl_set_meta_catalog(SessionId, CatalogText) :-
    retractall(session_meta_catalog(SessionId, _)),
    assertz(session_meta_catalog(SessionId, CatalogText)).

%% repl_prepare_single(+SessionId, +ClauseText, -PreparedTerms)
%% Reads exactly ONE source term and runs the SAME load-time preprocessing as
%% parse_dml_string/2: transform_task_calls/3 (task/N, prompt/N ->
%% task_named/3, prompt_named/3), expand_interpolations/3 ({Var} strings), and
%% expand_term/2 (e.g. DCG rules). Scratch asserts must be preprocessed exactly
%% like a file load, or a clause asserted mid-turn keeps task/N, which has no
%% runtime handler and fails silently.
%%
%% Trailing content is an error so `assert` can never silently drop clauses that
%% `assert_many` would have kept.
repl_prepare_single(SessionId, ClauseText, PreparedTerms) :-
    ensure_full_stop(ClauseText, Text1),
    open_string(Text1, Stream),
    read_term(Stream, Term, [module(SessionId), variable_names(Bindings)]),
    (   read_term(Stream, Extra, [module(SessionId)]),
        Extra \== end_of_file
    ->  close(Stream),
        throw(error(syntax_error('assert expects a single clause; use assert_many for multiple'), _))
    ;   close(Stream)
    ),
    preprocess_loaded_term(Term, Bindings, PreparedTerms).

%% repl_read_clause(+SessionId, +ClauseText, -Clause)
%% Reads exactly one term without preprocessing. Used by retract, which only
%% needs the predicate's name/arity. Trailing content is an error.
repl_read_clause(SessionId, ClauseText, Clause) :-
    ensure_full_stop(ClauseText, Text1),
    open_string(Text1, Stream),
    read_term(Stream, Clause, [module(SessionId)]),
    (   read_term(Stream, Extra, [module(SessionId)]),
        Extra \== end_of_file
    ->  close(Stream),
        throw(error(syntax_error('retract expects a single clause pattern'), _))
    ;   close(Stream)
    ).

%% repl_head_of(+Term, -Head)
%% Strips a rule body, so retracting with a full clause pattern targets the
%% predicate instead of accidentally matching every rule ((:-)/2).
repl_head_of((Head :- _Body), Head) :- !.
repl_head_of(Head, Head).

%% repl_assert_clause(+PreparedTerm, +SessionId)
%% Asserts one already-preprocessed term, rejecting reserved names.
repl_assert_clause(PreparedTerm, SessionId) :-
    (   repl_protected_clause(PreparedTerm)
    ->  throw(error(permission_error(modify, reserved_name, PreparedTerm),
                context(repl_assert/3, 'cannot define a reserved predicate')))
    ;   process_clause(PreparedTerm, SessionId)
    ).

%% repl_assert(+SessionId, +ClauseText, -Result)
%% Parses and asserts generated DML with the load-time preprocessing applied,
%% so scratch-asserted clauses behave exactly like loaded ones.
%% Refused when frozen; reserved names are rejected.
repl_assert(SessionId, ClauseText, Result) :-
    catch(
        (   guard_not_frozen(SessionId),
            repl_prepare_single(SessionId, ClauseText, PreparedTerms),
            forall(member(PreparedTerm, PreparedTerms),
                repl_require_new_predicate(SessionId, PreparedTerm)),
            forall(member(PreparedTerm, PreparedTerms),
                repl_assert_clause(PreparedTerm, SessionId)),
            repl_source_views(SessionId, ClauseText, Views),
            repl_store_source_views(SessionId, Views, append),
            Result = ok
        ),
        AssertError,
        format(atom(Result), 'error(~w)', [AssertError])
    ).

%% repl_set_dml_reference(+SessionId, +Text)
%% Stores the bundled DML reference so the meta prompt can include it.
repl_set_dml_reference(SessionId, Text) :-
    retractall(session_dml_reference(SessionId, _)),
    assertz(session_dml_reference(SessionId, Text)).

%% repl_set_authoring_examples(+SessionId, +Text)
%% Stores the curated authoring patterns for the meta prompt.
repl_set_authoring_examples(SessionId, Text) :-
    retractall(session_authoring_examples(SessionId, _)),
    assertz(session_authoring_examples(SessionId, Text)).

%% repl_set_meta_template(+SessionId, +Template)
%% Stores the meta-prompt template (the bundled META_PROMPT.md). Placeholders
%% {{CATALOG}}, {{REFERENCE}}, {{EXAMPLES}}, {{MANIFEST}}, {{MEMORY}}, {{REQUEST}}
%% are filled by repl_meta_prompt/3.
repl_set_meta_template(SessionId, Template) :-
    retractall(session_meta_template(SessionId, _)),
    assertz(session_meta_template(SessionId, Template)).

%% repl_set_harness_examples(+SessionId, +Text)
%% Stores the bundled HARNESS_EXAMPLES.md ({{EXAMPLES}}).
repl_set_harness_examples(SessionId, Text) :-
    retractall(session_harness_examples(SessionId, _)),
    assertz(session_harness_examples(SessionId, Text)).

%% repl_set_prolog_snippets(+SessionId, +Text)
%% Stores the bundled PROLOG_SNIPPETS.md ({{SNIPPETS}}).
repl_set_prolog_snippets(SessionId, Text) :-
    retractall(session_prolog_snippets(SessionId, _)),
    assertz(session_prolog_snippets(SessionId, Text)).

%% Host-scoped workflow authoring: inspect before any edit/load. Only trusted
%% standard-library operator imports run during parsing; never arbitrary directives.
%% Partial blocks are allowed for define; complete files require one literal interface.
repl_validate_workflow_source(SessionId, Code, Complete, Result) :-
    catch((setup_call_cleanup(open_string(Code,Stream),repl_workflow_read_terms(Stream,SessionId,Terms),close(Stream)),
        forall(member(Term,Terms),repl_workflow_owned_term(SessionId,Term)),
        ( Complete==true -> findall(Entry,member(workflow(Entry),Terms),[Entry]),repl_workflow_literal(Entry),is_dict(Entry),
            dict_pairs(Entry,_,Pairs),forall(member(Key-_,Pairs),memberchk(Key,[name,goal,inputs,outputs,description])) ; true ),
        Result=ok),Error,format(atom(Result),'error(~w)',[Error])).

repl_workflow_read_terms(Stream,SessionId,Terms) :-
    read_term(Stream,Term,[module(SessionId)]),
    ( Term==end_of_file -> Terms=[]
    ; (nonvar(Term) -> true ; throw(error(instantiation_error,workflow))),
      ( Term=(:- use_module(library(Library))),ground(Library),memberchk(Library,[clpfd,clpq,clpr,lists,apply,dcg/basics]) -> catch(SessionId:use_module(library(Library)),_,true) ; true ),
      Terms=[Term|Rest],repl_workflow_read_terms(Stream,SessionId,Rest) ).

repl_workflow_literal(Value) :-
    nonvar(Value),
    ( is_dict(Value) -> dict_pairs(Value,_,Pairs),forall(member(_-Item,Pairs),repl_workflow_literal(Item))
    ; is_list(Value) -> maplist(repl_workflow_literal,Value)
    ; atomic(Value) ).

repl_workflow_owned_term(SessionId, (:- Directive)) :- !,
    ( ground(Directive),Directive=use_module(library(Library)),memberchk(Library,[clpfd,clpq,clpr,lists,apply,dcg/basics]) -> true
    ; ground(Directive),Directive=use_harness(Name,Imports),session_harness_module(SessionId,Name,_,_,_),is_list(Imports) -> true
    ; ground(Directive),Directive=use_harness(Name,version(Version),Imports),normalize_harness_version(Version,V),session_harness_module(SessionId,Name,V,_,_),is_list(Imports) -> true
    ; throw(error(permission_error(modify,workflow_dependency,Directive),workflow)) ).
repl_workflow_owned_term(SessionId, (Head --> Body)) :- !,repl_workflow_owned_term(SessionId,(Head :- Body)).
repl_workflow_owned_term(SessionId, '$dc_tool'(Term,_)) :- !,repl_workflow_owned_term(SessionId,Term).
repl_workflow_owned_term(SessionId, (tool(Head,_) :- Body)) :- !,repl_workflow_owned_term(SessionId,(Head :- Body)).
repl_workflow_owned_term(SessionId, (tool(Head,_,_) :- Body)) :- !,repl_workflow_owned_term(SessionId,(Head :- Body)).
repl_workflow_owned_term(SessionId, Term) :-
    repl_head_of(Term,Head),
    ( Head=workflow(Entry) -> (Term=workflow(Entry),repl_workflow_literal(Entry),is_dict(Entry) -> true ; throw(error(domain_error(workflow_interface,Term),workflow)))
    ; callable(Head),Head\=(_: _),functor(Head,Name,_),Name\==shell,Name\==agent_main,Name\==term_expansion,Name\==goal_expansion,\+sub_atom(Name,0,3,_,bp_),\+sub_atom(Name,0,3,_,dc_),repl_require_committable(SessionId,Term) -> true
    ; throw(error(permission_error(modify,workflow_owned_source,Head),workflow)) ).

%% repl_parse_clauses(+SessionId, +ClausesText, -Terms)
%% Parse and preprocess a block of DML clauses without asserting them.
repl_parse_clauses(SessionId, ClausesText, Terms) :-
    repl_parse_clauses(SessionId, ClausesText, Terms, _Views).

%% repl_parse_clauses/4 also returns the source view: the block as written, with
%% the author's variable names, before task/N rewriting. Asserting a clause loses
%% those names (listing used to show A, B, C), so the view is what listing prints.
repl_parse_clauses(SessionId, ClausesText, Terms, Views) :-
    ensure_full_stop(ClausesText, Text1),
    open_string(Text1, Stream),
    repl_read_prepared_terms(Stream, SessionId, Terms),
    close(Stream),
    repl_source_views(SessionId, ClausesText, Views).

%% repl_source_views(+Text, -Views): Indicator-Source pairs, one per clause.
%% A source view is best-effort: it only improves `listing`. Read the text as it
%% is first — a comment-only harness (the export header) and an empty string are
%% both valid, and `ensure_full_stop` would append a lone `.` after the comment,
%% which the reader rejects with `end_of_clause`. Only when the final clause
%% lacks a full stop does a retry with one make sense.
repl_source_views(SessionId, Text, Views) :-
    (   catch(repl_source_views_raw(SessionId, Text, Views0), _, fail)
    ->  Views = Views0
    ;   catch(( ensure_full_stop(Text, Text1),
                repl_source_views_raw(SessionId, Text1, Views)
              ), _, Views = [])
    ).

repl_source_views_raw(SessionId, Text, Views) :-
    open_string(Text, Stream),
    call_cleanup(repl_source_views_loop(Stream, SessionId, Views), close(Stream)).

repl_source_views_loop(Stream, SessionId, Views) :-
    read_term(Stream, Term, [module(SessionId), variable_names(Bindings)]),
    (   Term == end_of_file
    ->  Views = []
    ;   (   repl_term_indicator(Term, Indicator)
        ->  with_output_to(string(Body),
                write_term(Term, [variable_names(Bindings), quoted(true)])),
            format(string(Source), "~w.~n", [Body]),
            Views = [Indicator-Source|Rest]
        ;   Views = Rest
        ),
        repl_source_views_loop(Stream, SessionId, Rest)
    ).

%% repl_store_source_views(+SessionId, +Views, +Mode)
%% Mode is `replace` (define) or `append` (assert).
repl_store_source_views(SessionId, Views, Mode) :-
    keysort(Views, Sorted),
    repl_store_view_groups(SessionId, Sorted, Mode).

repl_store_view_groups(_, [], _).
repl_store_view_groups(SessionId, [Indicator-Source|Rest], Mode) :-
    % keysort/2 is stable: retain that order within each predicate. These
    % views are reloaded as executable snapshots, so rotating even one clause
    % changes cuts, fallback handlers, and coordinator lookup-before-spawn.
    repl_same_indicator(Indicator, Rest, Sources, Remaining),
    atomic_list_concat([Source|Sources], '', NewText),
    (   Mode == append,
        session_source_view(SessionId, Indicator, Existing)
    ->  atomic_list_concat([Existing, NewText], '', Text)
    ;   Text = NewText
    ),
    retractall(session_source_view(SessionId, Indicator, _)),
    assertz(session_source_view(SessionId, Indicator, Text)),
    repl_store_view_groups(SessionId, Remaining, Mode).

repl_same_indicator(Indicator, [Indicator-Source|Rest], [Source|Same], Remaining) :-
    !,
    repl_same_indicator(Indicator, Rest, Same, Remaining).
repl_same_indicator(_, Rest, [], Rest).

%% repl_drop_source_view(+SessionId, +Indicator)
repl_drop_source_view(SessionId, Indicator) :-
    retractall(session_source_view(SessionId, Indicator, _)).

repl_read_prepared_terms(Stream, SessionId, Terms) :-
    read_term(Stream, Term, [module(SessionId), variable_names(Bindings)]),
    (   Term == end_of_file
    ->  Terms = []
    ;   % Apply the same preprocessing as parse_dml_string/2 so scratch clauses
        % match loaded ones (task/prompt rewrite, interpolation, expand_term).
        preprocess_loaded_term(Term, Bindings, Prepared),
        % Directives (e.g. use_module(library(clpfd))) must run while parsing so
        % their operators are visible to the terms that follow; keep them out of
        % the returned list so repl_commit_terms does not process them twice.
        partition_directives(Prepared, Rules, Directives),
        forall(member(Directive, Directives), repl_commit_directive(Directive, SessionId)),
        append(Rules, Rest, Terms),
        repl_read_prepared_terms(Stream, SessionId, Rest)
    ).

%% repl_commit_directive(+Directive, +SessionId)
%% Directives written by the *agent* (assert_many/define) run here. `require_sandbox`
%% is the user's to set — through `/set-require-sandbox` — so an agent cannot
%% declare a requirement it was not asked for, nor lift one by re-asserting the
%% harness. The file-load path (parse_clauses/2) is deliberately not guarded:
%% that is what the user's own harness file goes through.
repl_commit_directive((:- require_sandbox), _SessionId) :-
    !,
    throw(error(permission_error(modify, reserved_name, require_sandbox),
                context(repl_commit_directive/2,
                        'only the user can set the sandbox requirement'))).
repl_commit_directive(Directive, SessionId) :-
    process_clause(Directive, SessionId).

partition_directives([], [], []).
partition_directives([Term|Terms], Rules, Directives) :-
    (   Term = (:- _)
    ->  Rules = Rules0,
        Directives = [Term|Directives0]
    ;   Rules = [Term|Rules0],
        Directives = Directives0
    ),
    partition_directives(Terms, Rules0, Directives0).

%% repl_commit_terms(+SessionId, +Terms)
%% Assert already-preprocessed terms (the shared tail of assert_many/define).
repl_commit_terms(SessionId, Terms) :-
    forall(member(PreparedTerm, Terms),
        (   repl_protected_clause(PreparedTerm)
        ->  throw(error(permission_error(modify, reserved_name, PreparedTerm),
                    context(repl_assert_many/3, 'cannot define a reserved predicate')))
        ;   repl_replace_annotation(SessionId, PreparedTerm)
        ->  process_clause(PreparedTerm, SessionId)
        ;   process_clause(PreparedTerm, SessionId)
        )).

%% repl_replace_annotation(+SessionId, +Term)
%% Remove the existing entry with the same key before asserting the new one.
repl_replace_annotation(SessionId, Term) :-
    repl_annotation_key(Term, AnnotationName, Key),
    current_predicate(SessionId:AnnotationName/2),
    functor(Template, AnnotationName, 2),
    arg(1, Template, Key),
    retractall(SessionId:Template),
    !.

%% repl_assert_many(+SessionId, +ClausesText, -Result)
%% Parses a block of clauses and asserts them in the order written. Prefer this
%% for defining a predicate: clause order matters for backtracking, so asserting
%% one clause at a time can produce a wrong program.
repl_assert_many(SessionId, ClausesText, Result) :-
    catch(
        (   guard_not_frozen(SessionId),
            repl_parse_clauses(SessionId, ClausesText, Terms, SourceViews),
            % assert appends; against an existing predicate that leaves both
            % versions live with their clauses interleaved.
            forall(member(Term, Terms), repl_require_new_predicate(SessionId, Term)),
            repl_commit_terms(SessionId, Terms),
            repl_note_touched(SessionId, Terms),
            repl_store_source_views(SessionId, SourceViews, append),
            Result = ok
        ),
        AssertError,
        format(atom(Result), 'error(~w)', [AssertError])
    ).

%% repl_term_indicator(+Term, -Name/Arity)
%% The plain predicate a parsed clause defines. Directives and tool/2 wrappers
%% have no plain indicator here (process_clause owns them).
repl_term_indicator((:- _), _) :- !, fail.
repl_term_indicator('$dc_tool'(_, _), _) :- !, fail.
repl_term_indicator((tool(_, _) :- _), _) :- !, fail.
repl_term_indicator((tool(_, _, _) :- _), _) :- !, fail.
repl_term_indicator((tool(_) :- _), _) :- !, fail.
repl_term_indicator(Term, Name/Arity) :-
    repl_head_of(Term, Head),
    callable(Head),
    functor(Head, Name, Arity).

%% repl_note_touched(+SessionId, +Terms)
%% Record the predicate indicators a term list defines, for history recording.
repl_note_touched(SessionId, Terms) :-
    forall(( member(Term, Terms), repl_term_indicator(Term, Name/Arity) ),
        repl_note_indicator(SessionId, Name/Arity)).

repl_note_indicator(SessionId, Name/Arity) :-
    (   session_edit_touched(SessionId, Name/Arity)
    ->  true
    ;   assertz(session_edit_touched(SessionId, Name/Arity))
    ).

%% repl_require_new_predicate(+SessionId, +Term)
%% `assert`/`assert_many` append. Against a predicate that already has clauses
%% that mixes the old and the new version — both stay live, clause order
%% interleaves them, and nothing says so. Refuse instead, and name the remedy.
repl_require_new_predicate(SessionId, Term) :-
    % Annotation facts (`doc/2`, `schema/2`, `script_file/2`) are keyed records,
    % not appendable clauses: a new key is fine, an existing key must be replaced.
    (   repl_annotation_key(Term, AnnotationName, Key)
    ->  (   functor(AnnotationTemplate, AnnotationName, 2),
            clause(SessionId:AnnotationTemplate, Body),
            repl_annotation_clause_key(AnnotationName, Body, Key)
        ->  format(atom(AnnotationMessage),
                '~w(~w, …) already exists. Use define("~w", "…") to replace that entry (other entries are kept).',
                [AnnotationName, Key, AnnotationName]),
            throw(error(permission_error(modify, existing_annotation, AnnotationName),
                        context(repl_require_new_predicate/2, AnnotationMessage)))
        ;   true
        )
    ;   repl_term_indicator(Term, Name/Arity),
        findall(x,
        (   functor(Head, Name, Arity),
            clause(SessionId:Head, _)
        ),
        Existing),
        Existing \== [],
        !,
        length(Existing, Count),
        format(atom(Message),
            '~w/~w already has ~w clause(s). assert appends, so the old and the new clauses would both be present and clause order would interleave them. Use define("~w/~w", "...") to replace the predicate, or delete("~w/~w") first.',
            [Name, Arity, Count, Name, Arity, Name, Arity]),
        throw(error(permission_error(modify, existing_predicate, Name/Arity),
                    context(repl_require_new_predicate/2, Message)))
    ).
repl_require_new_predicate(_SessionId, _Term).

%% repl_annotation_key(+Term, -Name, -Key)
%% The annotation predicates whose entries are keyed: one per documented
%% predicate, schema or linked script. Defining one entry must not delete the
%% others, which is exactly what "replace the whole predicate" used to do.
repl_annotation_key(doc(Key, _), doc, Key) :- !.
repl_annotation_key(schema(Key, _), schema, Key) :- !.
repl_annotation_key(script_file(Key, _), script_file, Key).
repl_annotation_key((Head :- _), Name, Key) :- !, repl_annotation_key(Head, Name, Key).

repl_annotation_clause_key(doc, doc(Key, _), Key) :- !.
repl_annotation_clause_key(schema, schema(Key, _), Key) :- !.
repl_annotation_clause_key(script_file, script_file(Key, _), Key).

repl_annotation_predicate(doc, 2).
repl_annotation_predicate(schema, 2).
repl_annotation_predicate(script_file, 2).

%% repl_forget_tool(+SessionId, +Name)
%% Drop the tool annotation that belonged to a predicate being removed, and the
%% `tool/1` implementation clause that carried it. Leaving the implementation
%% behind meant a later `task/N` still offered the old body while the export
%% carried the new one, so the live session and the exported harness disagreed.
repl_forget_tool(SessionId, Name) :-
    (   session_user_tools(SessionId, Name)
    ->  retractall(session_user_tools(SessionId, Name)),
        retractall(session_user_tool_schema(SessionId, Name, _)),
        retractall(session_user_tool_arity(SessionId, Name, _)),
        retractall(session_user_tool_head(SessionId, Name, _)),
        retractall(session_user_tool_desc(SessionId, Name, _)),
        retractall(session_user_tool_names(SessionId, Name, _)),
        retractall(session_user_tool_types(SessionId, Name, _)),
        retractall(session_user_tool_body(SessionId, Name, _)),
        catch(retractall(SessionId:tool_source(Name, _)), _, true)
    ;   true
    ),
    repl_forget_tool_clauses(SessionId, Name).

%% repl_forget_tool_clauses(+SessionId, +Name)
%% Every `tool(Head) :- Body` whose head is this tool. The clause lives in the
%% module's `tool/1` predicate, so it cannot be abolished by name/arity.
repl_forget_tool_clauses(SessionId, Name) :-
    forall(( clause(SessionId:tool(Head), Body), compound(Head), functor(Head, Name, _) ),
        (   Body == true
        ->  retract(SessionId:tool(Head))
        ;   retract(SessionId:(tool(Head) :- Body))
        )).

%% repl_capture_predicates(+SessionId, +Indicators, -Captured)
%% Copy the clauses and tool bookkeeping a replacement is about to destroy, so
%% a failure part-way through can put them back.
repl_capture_predicates(SessionId, Indicators, Captured) :-
    findall(indicator(Name, Arity, Clauses, ToolInfo),
        (   member(Name/Arity, Indicators),
            findall(Stored, capture_clause(SessionId, Name, Arity, Stored), Clauses),
            capture_tool_info(SessionId, Name, ToolInfo)
        ),
        Captured).

capture_clause(SessionId, Name, Arity, Stored) :-
    functor(Head, Name, Arity),
    clause(SessionId:Head, Body),
    (   Body == true
    ->  Stored = Head
    ;   Stored = (Head :- Body)
    ).

capture_tool_info(SessionId, Name, ToolInfo) :-
    (   session_user_tools(SessionId, Name),
        \+ session_builtin_tool(SessionId, Name),
        % Head and Body must come from the *same* clause: reading the stored head
        % and body separately gives two copies with unrelated variables, and the
        % restored tool then delegates to an unbound goal.
        clause(SessionId:tool(Head), Body),
        compound(Head),
        functor(Head, Name, _),
        session_user_tool_desc(SessionId, Name, Desc)
    ->  ( session_user_tool_names(SessionId, Name, Names) -> true ; Names = [] ),
        ( session_user_tool_types(SessionId, Name, Types) -> true ; Types = none ),
        ToolInfo = tool(true, tool_meta(Head, Desc, Names, Types, Body))
    ;   ToolInfo = none
    ).

%% repl_restore_captured(+SessionId, +Captured)
repl_restore_captured(SessionId, Captured) :-
    forall(member(indicator(Name, Arity, Clauses, ToolInfo), Captured),
        (   % Only the arity this transaction touched: other arities of the same
            % name were never part of it.
            catch(abolish(SessionId:Name/Arity), _, true),
            repl_forget_tool(SessionId, Name),
            forall(member(Clause, Clauses), assertz(SessionId:Clause)),
            (   ToolInfo = tool(true, tool_meta(Head, Desc, Names, Types, Body))
            ->  catch(repl_register_tool(SessionId, Head, Desc, Types, Body, Names), _, true)
            ;   true
            )
        )).

%% repl_replace_predicates(+SessionId, +Indicators, +Terms)
%% The destructive half of define: abolish the targets, then assert the block.
repl_replace_predicates(SessionId, Indicators, Terms) :-
    forall(member(Name/Arity, Indicators),
        (   % Annotation predicates merge per key (repl_commit_terms replaces the
            % entry the block defines); abolishing them deleted every other
            % predicate's doc/schema/script link.
            repl_annotation_predicate(Name, Arity)
        ->  true
        ;   catch(abolish(SessionId:Name/Arity), _, true),
            repl_forget_tool(SessionId, Name)
        )),
    repl_commit_terms(SessionId, Terms).

%% repl_edit_touched(+SessionId, -Indicators)
%% Predicates touched by edit tools since the last clear (sorted, unique).
repl_edit_touched(SessionId, Indicators) :-
    findall(Name/Arity, session_edit_touched(SessionId, Name/Arity), Raw),
    sort(Raw, Indicators).

%% repl_edit_touched_text(+SessionId, -Text)
%% "Name/Arity, Name/Arity" of the predicates an agent turn touched.
repl_edit_touched_text(SessionId, Text) :-
    repl_edit_touched(SessionId, Indicators),
    with_output_to(string(Text), print_pred_list(Indicators)).

repl_edit_touched_clear(SessionId) :-
    retractall(session_edit_touched(SessionId, _)).

%% repl_callable_indicator(+Head, -Name, -Arity)
%% Validate a predicate head: an ordinary (non-operator, non-system) functor.
repl_callable_indicator(Head, Name, Arity) :-
    callable(Head),
    functor(Head, Name, Arity),
    atom(Name),
    Name \== '[]',
    Name \== '{}',
    \+ repl_system_functor(Name/Arity).

%% Functors that are list/operator/system structure, never user predicates.
repl_system_functor(Name/_) :-
    member(Name, ['.', ',', ';', ':-', '->', ':', '|', '!', '\\+', '=', 'is']).

%% repl_retract(+SessionId, +ClausePattern, -Result)
%% Removes the clauses that match the pattern, and says how many.
%%
%% This used to build a fresh head with `functor/3` and call `retractall/1`, so
%% the pattern's *arguments were discarded*: `retract("g(1)")` removed every
%% g/1 clause and reported `ok`. It now retracts what was asked for, and fails
%% loudly when nothing matched — a silent no-op is how an agent concludes a
%% clause is gone when it never was.
repl_retract(SessionId, ClauseText, Result) :-
    catch(
        (   guard_not_frozen(SessionId),
            repl_read_clause(SessionId, ClauseText, Pattern),
            (   repl_tool_pattern_name(Pattern, ToolName)
            ->  repl_forget_tool(SessionId, ToolName),
                format(atom(Result), 'ok(removed tool ~w)', [ToolName])
            ;   repl_retract_predicate_clause(SessionId, Pattern, Result)
            )
        ),
        RetractError,
        format(atom(Result), 'error(~w)', [RetractError])
    ).

%% A `tool(...)` pattern names an annotation, not a module clause. The
%% implementation lives in `tool/1` and the metadata outside the module, so the
%% generic retract found nothing and reported "no clause of tool/2 matched" —
%% while the tool stayed registered and the agent had no way to remove it.
repl_tool_pattern_name(Pattern, Name) :-
    repl_tool_pattern_head(Pattern, Head),
    compound(Head),
    functor(Head, Name, _),
    \+ Name == tool_source.

repl_tool_pattern_head((tool(Head) :- _), Head) :- !.
repl_tool_pattern_head((tool(Head, _) :- _), Head) :- !.
repl_tool_pattern_head((tool(Head, _, _) :- _), Head) :- !.
repl_tool_pattern_head(tool(Head), Head) :- !.
repl_tool_pattern_head(tool(Head, _), Head) :- !.
repl_tool_pattern_head(tool(Head, _, _), Head).

repl_retract_predicate_clause(SessionId, Pattern, Result) :-
    repl_head_of(Pattern, Clause),
    repl_callable_indicator(Clause, Name, Arity),
    (   session_harness_import(SessionId, Name/Arity, TargetModule, _)
    ->  format(atom(ImportMessage),
            '~w/~w is imported read-only from ~w and cannot be retracted here.',
            [Name, Arity, TargetModule]),
        throw(error(permission_error(modify, imported_predicate, Name/Arity),
                    context(repl_retract/3, ImportMessage)))
    ;   true
    ),
    (   repl_protected_clause(Clause)
    ->  throw(error(permission_error(modify, reserved_name, Clause),
                context(repl_retract/3, 'cannot retract a reserved predicate')))
    ;   true
    ),
    findall(x, retract(SessionId:Pattern), Removed),
    length(Removed, RemovedCount),
    (   RemovedCount =:= 0
    ->  format(atom(Message),
            'no clause of ~w/~w matched ~w, so nothing was removed',
            [Name, Arity, Clause]),
        throw(error(existence_error(clause, Clause),
                    context(repl_retract/3, Message)))
    ;   true
    ),
    % Only drop the tool annotation when the predicate is really gone;
    % other clauses of it may still be live.
    (   functor(Head, Name, Arity),
        clause(SessionId:Head, _)
    ->  true
    ;   repl_forget_tool(SessionId, Name)
    ),
    repl_note_indicator(SessionId, Name/Arity),
    (   RemovedCount =:= 1
    ->  Suffix = ''
    ;   Suffix = 's'
    ),
    format(atom(Result), 'ok(removed ~w clause~w)', [RemovedCount, Suffix]).

%% repl_delete_predicate(+SessionId, +Name, +Arity, -Result)
%% Fully remove a predicate. Unlike retract (which only removes matching
%% clauses and can leave an empty predicate behind), this abolishes it.
repl_delete_predicate(SessionId, Name, Arity, Result) :-
    catch(
        (   mi_clear_cut_classes(SessionId),
            guard_not_frozen(SessionId),
            atom(Name), integer(Arity), Arity >= 0,
            (   session_harness_import(SessionId, Name/Arity, TargetModule, _)
            ->  format(atom(ImportMessage),
                    '~w/~w is imported read-only from ~w and cannot be deleted here.',
                    [Name, Arity, TargetModule]),
                throw(error(permission_error(modify, imported_predicate, Name/Arity),
                            context(repl_delete_predicate/4, ImportMessage)))
            ;   true
            ),
            (   repl_protected_name(Name)
            ->  throw(error(permission_error(modify, reserved_name, Name/Arity),
                        context(repl_delete_predicate/4, 'cannot delete a reserved predicate')))
            ;   true
            ),
            (   repl_annotation_predicate(Name, Arity)
            ->  throw(error(permission_error(modify, annotation_predicate, Name/Arity),
                        context(repl_delete_predicate/4,
                            'doc/2, schema/2 and script_file/2 are keyed annotations, not skills. Remove one entry with retract("doc(name/arity, _)") / retract("schema(name, _)") / retract("script_file(name, _)"), or replace it with define.')))
            ;   true
            ),
            (   Name == tool
            ->  throw(error(domain_error(delete_target, tool/Arity),
                        context(repl_delete_predicate/4,
                            'tool/2 and tool/1 are the annotation mechanism, not a predicate to delete. To remove one tool use delete("tool:Name/Arity") or retract("tool(Head, _)").')))
            ;   true
            ),
            catch(abolish(SessionId:Name/Arity), _, true),
            repl_drop_source_view(SessionId, Name/Arity),
            (   session_user_tools(SessionId, Name)
            ->  repl_forget_tool(SessionId, Name)
            ;   true
            ),
            (   session_edit_touched(SessionId, Name/Arity)
            ->  true
            ;   assertz(session_edit_touched(SessionId, Name/Arity))
            ),
            Result = ok
        ),
        DeleteError,
        format(atom(Result), 'error(~w)', [DeleteError])
    ).

%% repl_delete_doc(+SessionId, +Name, +Arity, -Result)
%% Remove one keyed doc/2 entry, leaving every other doc entry alone.
repl_delete_doc(SessionId, Name, Arity, Result) :-
    catch(
        (   guard_not_frozen(SessionId),
            integer(Arity),
            Key = Name/Arity,
            repl_delete_annotation_entry(SessionId, doc, Key, Result)
        ),
        DeleteError,
        format(atom(Result), 'error(~w)', [DeleteError])
    ).

%% repl_delete_schema(+SessionId, +Key, -Result)
%% Remove one keyed schema/2 entry.
repl_delete_schema(SessionId, Key, Result) :-
    catch(
        (   guard_not_frozen(SessionId),
            atom(Key),
            repl_delete_annotation_entry(SessionId, schema, Key, Result)
        ),
        DeleteError,
        format(atom(Result), 'error(~w)', [DeleteError])
    ).

%% repl_delete_script(+SessionId, +Key, -Result)
%% Remove one keyed script_file/2 link.
repl_delete_script(SessionId, Key, Result) :-
    catch(
        (   guard_not_frozen(SessionId),
            atom(Key),
            repl_delete_annotation_entry(SessionId, script_file, Key, Result)
        ),
        DeleteError,
        format(atom(Result), 'error(~w)', [DeleteError])
    ).

repl_delete_annotation_entry(SessionId, Kind, Key, Result) :-
    functor(Template, Kind, 2),
    arg(1, Template, Key),
    (   current_predicate(SessionId:Kind/2),
        clause(SessionId:Template, _)
    ->  retractall(SessionId:Template),
        format(atom(Result), 'ok(removed ~w(~w))', [Kind, Key])
    ;   format(atom(Annotation), '~w(~w)', [Kind, Key]),
        throw(error(existence_error(annotation, Annotation),
                context(repl_delete_annotation_entry/4,
                    'no such keyed annotation entry; check the key exactly')))
    ).

%% repl_delete_tool(+SessionId, +ToolName, -Result)
%% `delete("tool:name/arity")`. Removes the annotation and its implementation,
%% and leaves the delegate predicate alone — that is a skill in its own right.
repl_delete_tool(SessionId, ToolName, Result) :-
    catch(
        (   guard_not_frozen(SessionId),
            atom(ToolName),
            (   session_user_tools(SessionId, ToolName)
            ->  repl_forget_tool(SessionId, ToolName),
                Result = ok
            ;   format(atom(Message),
                    'no tool named ~w is registered, so nothing was removed', [ToolName]),
                throw(error(existence_error(tool, ToolName),
                            context(repl_delete_tool/3, Message)))
            )
        ),
        DeleteToolError,
        format(atom(Result), 'error(~w)', [DeleteToolError])
    ).

%% repl_define(+SessionId, +HeadPatternText, +ClausesText, -Result)
%% Replace every predicate the clause block defines, all or nothing.
%%
%% The order matters and used to be wrong. Abolishing first and asserting after
%% means any failure in between leaves the target *destroyed*: a block with one
%% reserved name in it removed the predicate it was replacing and reported an
%% error, and a following `end_turn` then committed the deletion as a version.
%% So everything that can fail is checked before anything is touched, and the
%% clauses being replaced are copied first so a failure can still put them back.
repl_define(SessionId, HeadPatternText, ClausesText, Result) :-
    catch(
        (   mi_clear_cut_classes(SessionId),
            guard_not_frozen(SessionId),
            repl_define_target(SessionId, HeadPatternText, HeadName, HeadArity),
            repl_parse_clauses(SessionId, ClausesText, Terms, SourceViews),
            findall(Name/Arity,
                ( member(Term, Terms), repl_term_indicator(Term, Name/Arity) ),
                BlockIndicators0),
            sort(BlockIndicators0, BlockIndicators),
            forall(member(Term, Terms), repl_check_script_name_for_head(SessionId, Term)),
            repl_reject_script_predicate_collision(SessionId, HeadName, repl_define/4),
            % The head names the predicate being replaced. If it is not one of
            % them the target is almost certainly a typo, and silently replacing
            % a *different* predicate is worse than refusing.
            (   BlockIndicators \== [],
                \+ member(HeadName/HeadArity, BlockIndicators)
            ->  format(atom(TargetMessage),
                    'define was told to replace ~w/~w, but the clause block defines ~w. Pass the predicate you are replacing as the head.',
                    [HeadName, HeadArity, BlockIndicators]),
                throw(error(domain_error(define_target, HeadName/HeadArity),
                            context(repl_define/4, TargetMessage)))
            ;   true
            ),
            sort([HeadName/HeadArity|BlockIndicators], Indicators),
            % Validate everything that can fail, before anything is removed.
            forall(member(Term, Terms), repl_require_committable(SessionId, Term)),
            forall(member(Name/Arity, Indicators), repl_require_not_reserved(SessionId, Name/Arity)),
            repl_capture_predicates(SessionId, Indicators, Captured),
            (   catch(repl_replace_predicates(SessionId, Indicators, Terms), ReplaceError,
                    (   repl_restore_captured(SessionId, Captured),
                        throw(ReplaceError)
                    ))
            ),
            repl_note_touched(SessionId, Terms),
            repl_restore_kept_tools(SessionId, Captured),
            repl_store_source_views(SessionId, SourceViews, replace),
            Result = ok
        ),
        DefineError,
        format(atom(Result), 'error(~w)', [DefineError])
    ).

%% repl_restore_kept_tools(+SessionId, +Captured)
%%
%% `define` replaces a predicate; the tool annotation is separate bookkeeping.
%% It used to be dropped whenever the new block did not repeat the tool clause,
%% so a perfectly good capability silently disappeared from the next `task/N`.
%% Keep it when the delegate still exists at the same arity; a block that
%% re-declares the tool has already registered it.
repl_restore_kept_tools(SessionId, Captured) :-
    forall(member(indicator(Name, _Arity, _Clauses, ToolInfo), Captured),
        (   ToolInfo = tool(true, tool_meta(Head, Desc, Names, Types, Body)),
            \+ session_user_tools(SessionId, Name)
        ->  Head =.. [Name|Args],
            length(Args, HeadArity),
            (   current_predicate(SessionId:Name/HeadArity)
            ->  catch(repl_register_tool(SessionId, Head, Desc, Types, Body, Names), _, true)
            ;   true
            )
        ;   true
        )).

%% repl_define_target(+SessionId, +HeadText, -Name, -Arity)
%% The first argument of `define` names the predicate being replaced, written as
%% an indicator (`f/1`) or as a clause head (`f(_)`).
%%
%% It has to be decomposed explicitly: `f/1` *reads* as the operator term
%% `/(f, 1)`, so treating it as a clause head yields the functor `//2`. That is
%% what used to happen — the target was silently ignored and the clause block
%% alone decided what got replaced, so `define` accepted any name at all.
repl_define_target(SessionId, HeadText, Name, Arity) :-
    repl_read_clause(SessionId, HeadText, Pattern),
    (   Pattern = IndicatorName/IndicatorArity,
        atom(IndicatorName),
        integer(IndicatorArity),
        IndicatorArity >= 0
    ->  Name = IndicatorName,
        Arity = IndicatorArity
    ;   repl_head_of(Pattern, HeadClause),
        repl_callable_indicator(HeadClause, Name, Arity)
    ),
    (   Name == tool
    ->  throw(error(domain_error(define_target, tool/Arity),
                context(repl_define/4,
                    'define the predicate the tool delegates to, and put the tool(...) clause in the same block: define("up/2", "up(X, Y) :- ... . tool(up(X, Y), \"…\") :- up(X, Y).")')))
    ;   true
    ).

%% repl_require_committable(+SessionId, +Term)
repl_require_committable(SessionId, Term) :-
    (   repl_protected_clause(Term)
    ->  throw(error(permission_error(modify, reserved_name, Term),
                context(repl_define/4, 'cannot define a reserved predicate')))
    ;   true
    ),
    (   catch(repl_head_of(Term, Head), _, fail),
        callable(Head),
        functor(Head, Name, Arity),
        session_harness_import(SessionId, Name/Arity, TargetModule, _)
    ->  format(atom(ImportMessage),
            '~w/~w is imported read-only from ~w and cannot be redefined here.',
            [Name, Arity, TargetModule]),
        throw(error(permission_error(modify, imported_predicate, Name/Arity),
                    context(repl_define/4, ImportMessage)))
    ;   true
    ).

%% repl_require_not_reserved(+SessionId, +Indicator)
repl_require_not_reserved(SessionId, Name/Arity) :-
    (   repl_protected_name(Name)
    ->  throw(error(permission_error(modify, reserved_name, Name/Arity),
                context(repl_define/4, 'cannot define a reserved predicate')))
    ;   true
    ),
    (   session_harness_import(SessionId, Name/Arity, TargetModule, _)
    ->  format(atom(ImportMessage),
            '~w/~w is imported read-only from ~w and cannot be redefined here.',
            [Name, Arity, TargetModule]),
        throw(error(permission_error(modify, imported_predicate, Name/Arity),
                    context(repl_define/4, ImportMessage)))
    ;   true
    ).

%% repl_extract_code(+Text, -Source)
%% Extracts a ```dml fenced block; falls back to the whole answer.
repl_extract_code(Text, Source) :-
    atom_string(TextAtom, Text),
    (   sub_string(TextAtom, Start0, _, _, "```dml")
    ->  Start is Start0 + 6,
        % After = 0 takes the remainder of the text (an unbound After would
        % bind Rest to the empty prefix first).
        sub_string(TextAtom, Start, _, 0, Rest),
        % Search for the closing fence by offset: binding Before=0 here would
        % require the fence to be at the very start of Rest.
        (   sub_string(Rest, FenceEnd, _, _, "```")
        ->  sub_string(Rest, 0, FenceEnd, _, Source)
        ;   Source = Rest
        )
    ;   Source = TextAtom
    ).

%% repl_manifest(+SessionId, -ManifestText)
%% Compact signatures + tools + entries + directives for the meta prompt.
repl_manifest(SessionId, Manifest) :-
    findall(Name/Arity,
        (   current_predicate(SessionId:Name/Arity),
            repl_user_predicate(SessionId, Name, Arity)
        ),
        Preds0),
    sort(Preds0, Preds),
    findall(Name, session_user_tool_schema(SessionId, Name, _), Tools0),
    sort(Tools0, Tools),
    findall(Directive, session_directive(SessionId, Directive), Directives0),
    sort(Directives0, Directives),
    findall(Name/Arity-TargetModule,
        session_harness_import(SessionId, Name/Arity, TargetModule, _),
        Imports0),
    sort(Imports0, Imports),
    (   current_predicate(SessionId:module_doc/1),
        SessionId:module_doc(Summary0)
    ->  Summary = Summary0
    ;   Summary = ""
    ),
    (   current_predicate(SessionId:doc/2)
    ->  findall(PI-DocText, SessionId:doc(PI, DocText), Docs0)
    ;   Docs0 = []
    ),
    repl_history_summary(SessionId, HistorySummary),
    with_output_to(string(Manifest),
        (   (   Summary == ""
            ->  format("- skill: (none; add module_doc/1 so the harness describes itself and can be routed)~n")
            ;   format("- skill: ~w~n", [Summary])
            ),
            format("- predicates: ~w~n", [Preds]),
            format("- tools: ~w~n", [Tools]),
            format("- imports: ~w~n", [Imports]),
            format("- directives: ~w~n", [Directives]),
            (   Docs0 == []
            ->  format("- docs: (none; add doc(Name/Arity, Text) facts)~n")
            ;   forall(member(PI-DocText, Docs0), format("- doc(~w): ~w~n", [PI, DocText]))
            ),
            format("- history: ~w~n", [HistorySummary])
        )).

%% repl_meta_memory_text(+SessionId, -Text)
repl_meta_memory_text(SessionId, Text) :-
    (   session_meta_memory(SessionId, Memory)
    ->  true
    ;   Memory = []
    ),
    last_n(Memory, 10, Recent),
    with_output_to(string(Text),
        forall(member(message{role: Role, content: Content}, Recent),
            format("~w: ~w~n", [Role, Content]))).

%% repl_memory_term(+SessionId, +Slot, -TermText)
%% Serializes a live memory slot (harness|meta) as a Prolog term so a session
%% can persist it and restore it on `--session` resume.
repl_memory_term(SessionId, Slot, Text) :-
    (   Slot == meta
    ->  (   session_meta_memory(SessionId, Memory)
        ->  true
        ;   Memory = []
        )
    ;   (   session_repl_memory(SessionId, Memory)
        ->  true
        ;   Memory = []
        )
    ),
    with_output_to(string(Text),
        write_term(Memory, [quoted(true), max_depth(0)])).

last_n(List, N, Tail) :-
    length(List, Len),
    (   Len =< N
    ->  Tail = List
    ;   Skip is Len - N,
        length(Prefix, Skip),
        append(Prefix, Tail, List)
    ).

%% ============================================================
%% Harness history (see docs/DML_REPL_SESSION_HISTORY.md)
%% ============================================================

%% repl_history_load(+SessionId, +Text)
%% Asserts harness_* history facts (the persisted .deepclause/repl/history.dml)
%% into the session module so the harness can query prior sessions.
repl_history_load(SessionId, Text) :-
    (   var(Text)
    ->  true
    ;   open_string(Text, Stream),
        repl_history_read_stream(Stream, SessionId),
        close(Stream)
    ).

repl_history_read_stream(Stream, SessionId) :-
    catch(read_term(Stream, Term, [module(SessionId)]), _, Term = end_of_file),
    (   Term == end_of_file
    ->  true
    ;   repl_history_assert_term(Term, SessionId),
        repl_history_read_stream(Stream, SessionId)
    ).

%% repl_history_record(+SessionId, +FactText)
%% Asserts one or more history facts into the live module. The recorder persists
%% the same facts to history.dml; here they become queryable.
repl_history_record(SessionId, FactText) :-
    (   var(FactText)
    ->  true
    ;   ensure_full_stop(FactText, Text1),
        open_string(Text1, Stream),
        repl_history_read_stream(Stream, SessionId),
        close(Stream)
    ).

%% Only harness_* facts may be asserted through this path.
repl_history_assert_term(Term, SessionId) :-
    (   nonvar(Term),
        Term \== end_of_file,
        Term \== none,
        callable(Term),
        functor(Term, Name, _),
        history_predicate(Name)
    ->  % harness_head is a singleton: keep the latest (rollback moves it back).
        (   Name == harness_head
        ->  retractall(SessionId:harness_head(_, _, _, _))
        ;   true
        ),
        % Migrate pre-/5 harness_change facts (they carried an unused Entry arg).
        (   Term = harness_change(V, Ts, Kind, Sid, Turn, _Entry)
        ->  assertz(SessionId:harness_change(V, Ts, Kind, Sid, Turn))
        ;   assertz(SessionId:Term)
        )
    ;   true
    ).

%% repl_rollback(+SessionId, +Source, -Result)
%% Restores the living module from a history version's serialized source:
%% abolishes the user predicates and reloads the source (directives, tools and
%% entries come from the source too). Refused when frozen. Runtime conversation
%% memory is preserved.
repl_rollback(SessionId, Source, Result) :-
    catch(
        (   mi_clear_cut_classes(SessionId),
            guard_not_frozen(SessionId),
            repl_abolish_user_predicates(SessionId),
            retractall(session_source_view(SessionId, _, _)),
            retractall(session_directive(SessionId, _)),
            retractall(session_user_tools(SessionId, _)),
            retractall(session_user_tool_schema(SessionId, _, _)),
            (   current_predicate(SessionId:tool_source/2)
            ->  retractall(SessionId:tool_source(_, _))
            ;   true
            ),
            (   Source == ""
            ->  Result = ok
            ;   load_code(SessionId, Source, LoadError),
                (   LoadError == none
                ->  Result = ok
                ;   format(atom(Result), 'error(~w)', [LoadError])
                )
            )
        ),
        RollbackError,
        format(atom(Result), 'error(~w)', [RollbackError])
    ).

%% repl_harness_view(+SessionId, -Rows)
%% One row per predicate of the harness, for the live side view:
%%   "Name/Arity|ClauseCount|flag,flag"
%% Text rather than terms, so the host does not have to decode compound terms through
%% the bridge — the view needs identity (to diff) and a little detail, not structure.
repl_harness_view(SessionId, Rows) :-
    repl_user_predicates(SessionId, Preds),
    findall(Row,
        (   member(Name/Arity, Preds),
            repl_predicate_clause_count(SessionId, Name, Arity, Clauses),
            repl_harness_flags(SessionId, Name, Arity, Flags),
            (   Flags == []
            ->  FlagText = ""
            ;   atomic_list_concat(Flags, ',', FlagText)
            ),
            format(atom(Row), "~w/~w|~w|~w", [Name, Arity, Clauses, FlagText])
        ),
        OwnRows),
    findall(Row,
        (   session_harness_import(SessionId, Name/Arity, TargetModule, _),
            format(atom(Row), "~w/~w|0|imported,read-only,~w", [Name, Arity, TargetModule])
        ),
        ImportedRows),
    append(OwnRows, ImportedRows, Rows).

repl_predicate_clause_count(SessionId, Name, Arity, Count) :-
    functor(Head, Name, Arity),
    findall(x, clause(SessionId:Head, _), All),
    length(All, Count).

repl_harness_flags(SessionId, Name, Arity, Flags) :-
    findall(Flag,
        (   member(Flag, [entry, tool, doc, touched]),
            repl_harness_flag(SessionId, Name, Arity, Flag)
        ),
        Flags).

repl_harness_flag(_SessionId, agent_main, _Arity, entry).
repl_harness_flag(SessionId, Name, _Arity, tool) :-
    session_user_tools(SessionId, Name).
repl_harness_flag(SessionId, Name, Arity, doc) :-
    current_predicate(SessionId:doc/2),
    catch(SessionId:doc(Name/Arity, _), _, fail).
repl_harness_flag(SessionId, Name, Arity, touched) :-
    session_edit_touched(SessionId, Name/Arity).

%% repl_user_predicates(+SessionId, -Preds)
%% Sorted Name/Arity list of the harness's own predicates.
repl_user_predicates(SessionId, Preds) :-
    findall(Name/Arity,
        (   current_predicate(SessionId:Name/Arity),
            repl_user_predicate(SessionId, Name, Arity)
        ),
        Preds0),
    sort(Preds0, Preds).

%% repl_user_predicates_text(+SessionId, -Text)
%% Rendered "name/arity, name/arity" for change diffing on the host side.
repl_user_predicates_text(SessionId, Text) :-
    repl_user_predicates(SessionId, Preds0),
    % doc/2, schema/2 and script_file/2 are annotations. Reporting them as
    % changed predicates invited `delete(doc/2)`, which wipes every doc at once.
    exclude(repl_annotation_indicator, Preds0, Preds),
    with_output_to(string(Text), print_pred_list(Preds)).

repl_annotation_indicator(Name/Arity) :-
    repl_annotation_predicate(Name, Arity).

%% repl_predicate_arities(+SessionId, +Name, -Arities)
%% Sorted arities of a user predicate, e.g. agent_main -> [0,1,2]. Used by
%% `deepclause run` to pick the agent_main/N to call for the given arguments.
repl_predicate_arities(SessionId, Name, Arities) :-
    atom(Name),
    findall(Arity,
        (   current_predicate(SessionId:Name/Arity),
            repl_user_predicate(SessionId, Name, Arity)
        ),
        Arities0),
    sort(Arities0, Arities).

%% ============================================================
%% Nondeterminism probe (end_turn advisory)
%%
%% After a commit, the host may probe each changed pure predicate: if calling it
%% with fresh variables yields more than a threshold of solutions, the predicate
%% is probably missing a commit (`once/1` / `!`) and would flood an `execute`.
%% Only a conservative subset of pure logic is eligible. Unknown/native host
%% capabilities and exception handlers are skipped, not assumed pure. A catch/3
%% retry loop can swallow inference-limit exceptions, hanging this synchronous
%% advisory and the entire Node event loop. JavaScript timers cannot preempt it.
%% ============================================================

repl_predicate_pure(SessionId, Name, Arity) :-
    % Bound the static call-graph walk too (shared branches can grow exponentially).
    catch(call_with_inference_limit(
        once(repl_probe_safe_predicate(SessionId, Name, Arity, [])), 10000, Status),
        _, fail),
    memberchk(Status, [true, !]).

repl_probe_safe_predicate(SessionId, Name, Arity, Seen) :-
    (   memberchk(Name/Arity, Seen)
    ->  true
    ;   repl_user_predicate(SessionId, Name, Arity),
        functor(Head, Name, Arity),
        forall(clause(SessionId:Head, Body),
            repl_probe_safe_goal(SessionId, Body, [Name/Arity|Seen]))
    ).

%% Inspect data, never execute the inspected body. Recurse through *all* local
%% delegates, so wrapping receive/2 or assertz/1 in a helper does not evade this.
%% catch/3, call/N, budget overrides, module qualification and opaque libraries
%% deliberately have no safe case. Skipping a warning is better than running a
%% service, changing the DB, doing IO, or losing the probe's own stopping rule.
repl_probe_safe_goal(_, Goal, _) :- var(Goal), !, fail.
repl_probe_safe_goal(S, (A, B), Seen) :- !,
    repl_probe_safe_goal(S, A, Seen), repl_probe_safe_goal(S, B, Seen).
repl_probe_safe_goal(S, (A ; B), Seen) :- !,
    repl_probe_safe_goal(S, A, Seen), repl_probe_safe_goal(S, B, Seen).
repl_probe_safe_goal(S, (A -> B), Seen) :- !,
    repl_probe_safe_goal(S, A, Seen), repl_probe_safe_goal(S, B, Seen).
repl_probe_safe_goal(S, \+ A, Seen) :- !, repl_probe_safe_goal(S, A, Seen).
repl_probe_safe_goal(S, once(A), Seen) :- !, repl_probe_safe_goal(S, A, Seen).
repl_probe_safe_goal(S, ignore(A), Seen) :- !, repl_probe_safe_goal(S, A, Seen).
repl_probe_safe_goal(S, forall(A, B), Seen) :- !,
    repl_probe_safe_goal(S, A, Seen), repl_probe_safe_goal(S, B, Seen).
repl_probe_safe_goal(S, findall(_, A, _), Seen) :- !, repl_probe_safe_goal(S, A, Seen).
repl_probe_safe_goal(S, findall(_, A, _, _), Seen) :- !, repl_probe_safe_goal(S, A, Seen).
repl_probe_safe_goal(S, bagof(_, A, _), Seen) :- !, repl_probe_safe_goal(S, A, Seen).
repl_probe_safe_goal(S, setof(_, A, _), Seen) :- !, repl_probe_safe_goal(S, A, Seen).
repl_probe_safe_goal(S, Goal, Seen) :-
    callable(Goal), functor(Goal, Name, Arity),
    (   repl_user_predicate(S, Name, Arity)
    ->  repl_probe_safe_predicate(S, Name, Arity, Seen)
    ;   repl_probe_safe_builtin(Name/Arity),
        (   predicate_property(S:Goal, built_in)
        ;   predicate_property(S:Goal, imported_from(Module)),
            memberchk(Module, [system, lists])
        )
    ).

%% Closed, non-meta leaves only. In particular, do not allow arbitrary built_in
%% predicates: sleep/1, halt/0, assertz/1, IO and flag mutation are built-ins too.
repl_probe_safe_builtin(Indicator) :-
    memberchk(Indicator, [
        true/0, fail/0, false/0, (!)/0,
        (=)/2, (\=)/2, (==)/2, (\==)/2, (=@=)/2, (\=@=)/2,
        is/2, (=:=)/2, (=\=)/2, (<)/2, (>)/2, (=<)/2, (>=)/2,
        var/1, nonvar/1, atom/1, string/1, integer/1, float/1, number/1,
        atomic/1, compound/1, callable/1, ground/1, is_list/1, acyclic_term/1,
        between/3, succ/2, plus/3, compare/3,
        functor/3, arg/3, (=..)/2, compound_name_arity/3, compound_name_arguments/3,
        term_variables/2, copy_term/2, sort/2, msort/2, keysort/2,
        member/2, memberchk/2, append/3, length/2, reverse/2, last/2,
        nth0/3, nth1/3, select/3, numlist/3,
        is_dict/1, is_dict/2, get_dict/3, put_dict/3, put_dict/4, dict_pairs/3,
        atom_length/2, string_length/2, atom_string/2, atom_chars/2, string_chars/2,
        atom_number/2, number_string/2, atom_concat/3, string_concat/3,
        sub_atom/5, sub_string/5, downcase_atom/2, upcase_atom/2,
        string_lower/2, string_upper/2, atomic_list_concat/2, atomic_list_concat/3
    ]).

%% ============================================================
%% Tool contract validation (end_turn advisory)
%% ============================================================
%%
%% A tool head is what the nested agent calls; the tool body is what runs. So a
%% well-formed tool is `tool(foo(A,B), "…") :- foo(A,B)` with foo/2 defined
%% separately. The declared head arrives structurally through `clause/2` (its
%% body is NOT executed), so a declared-but-undefined tool is caught here rather
%% than at call time deep inside a nested agent.
%%
%% Known limitation: a module-qualified skill delegate (e.g. `other:solve(A,B)`)
%% is not a session predicate and is reported; use `with_tools/2` for those.

%% repl_validate_tools(+SessionId, -Warnings)
repl_validate_tools(SessionId, Warnings) :-
    findall(W,
        (   tool_contract_violation(SessionId, W)
        ;   tool_shape_violation(SessionId, W)
        ),
        Raw),
    list_to_set(Raw, Warnings).

%% tool_shape_violation(+SessionId, -Warning)
%%
%% A tool head has exactly one output, and it is the last argument. The type
%% list labels only the inputs, so a mismatch means the author's `Content` is
%% being offered to the model as an output — the `fs_write(Path, Content)` shape,
%% which a nested agent cannot fill in. This used to be printed to stderr at
%% registration time, where the agent never saw it.
tool_shape_violation(SessionId, Warning) :-
    session_user_tools(SessionId, ToolName),
    \+ session_builtin_tool(SessionId, ToolName),
    session_user_tool_arity(SessionId, ToolName, Arity),
    session_user_tool_types(SessionId, ToolName, Types),
    is_list(Types),
    length(Types, Declared),
    Inputs is Arity - 1,
    Declared =\= Inputs,
    !,
    format(string(Warning),
        'tool ~w/~w declares ~w input type(s) but has ~w input argument(s). The last argument of a tool head is its output; put several values in one dict or JSON string, or add an explicit result argument.',
        [ToolName, Arity, Declared, Inputs]).

%% repl_validate_docs(+SessionId, -Warnings)
%%
%% `doc(Name/Arity, Text)` is an annotation: it documents a predicate, it does
%% not create one. A `doc/2` whose predicate has no clauses names a goal that
%% fails silently when called, and the name still appears in the manifest, so the
%% listing looks healthy. Reported at `end_turn`.
repl_validate_docs(SessionId, Warnings) :-
    findall(W, doc_without_clauses(SessionId, W), Raw),
    list_to_set(Raw, Warnings).

doc_without_clauses(SessionId, Warning) :-
    % A harness with no `doc/2` at all would otherwise make this call an
    % undefined-procedure warning (`Unknown procedure: repl_x:doc/2`).
    current_predicate(SessionId:doc/2),
    SessionId:doc(Name/Arity, _),
    (   \+ current_predicate(SessionId:Name/Arity)
    ;   functor(Head, Name, Arity),
        \+ clause(SessionId:Head, _)
    ),
    !,
    format(string(Warning),
        'doc(~w/~w) documents a predicate with no clauses, so calling it fails silently and yields an empty result. Define ~w/~w, or remove the doc/2.',
        [Name, Arity, Name, Arity]).

%% tool_contract_violation(+SessionId, -Warning)
%% A nested agent calls the tool body, so it must reach real logic with the same
%% name and arity as its head.
tool_contract_violation(SessionId, Warning) :-
    clause(SessionId:tool(Head), Body),
    compound(Head),
    Head =.. [Name|HeadArgs],
    % Built-in tools call host handlers (`form/2`, …), which are not session
    % predicates by design — they are not the author's to define.
    \+ session_builtin_tool(SessionId, Name),
    length(HeadArgs, Arity),
    tool_body_goal(Body, Call),
    Call =.. [Callee|Args],
    length(Args, CalleeArity),
    (   Callee == Name, CalleeArity == Arity, \+ repl_user_predicate(SessionId, Name, Arity)
    ->  format(string(Warning),
            'tool ~w/~w calls ~w/~w, which does not exist, so a nested agent gets "Tool not found". Define ~w/~w and delegate to it: tool(~w(A, B), "…") :- ~w(A, B).',
            [Name, Arity, Callee, CalleeArity, Name, Arity, Name, Name])
    ;   Callee == Name, CalleeArity \== Arity
    ->  format(string(Warning),
            'tool ~w/~w declares a different arity than its body calls (~w/~w). A tool head and its delegate must match, with the output argument last.',
            [Name, Arity, Callee, CalleeArity])
    ;   \+ ( SessionId:current_predicate(Callee/CalleeArity) ; tool_host_predicate(Callee, CalleeArity) )
    ->  format(string(Warning),
            'tool ~w/~w calls ~w/~w, which is not defined, so a nested agent gets "Tool not found". Define ~w/~w and delegate to it.',
            [Name, Arity, Callee, CalleeArity, Callee, CalleeArity])
    ).

%% Host handlers (service_call/3, form/2, exec/2, …) are mi_call specials, not
%% session clauses. A tool that wraps one is valid even though
%% current_predicate/1 reports false.
tool_host_predicate(Name, Arity) :-
    atom(Name),
    Name \== (:),
    integer(Arity),
    Arity >= 0,
    functor(Goal, Name, Arity),
    is_mi_special_predicate(Goal).

%% tool_body_goal(+Body, -FirstCall): a tool body must reach a call, not be empty.
tool_body_goal(Body, Call) :-
    Body \== true,
    tool_first_goal(Body, Call),
    compound(Call),
    functor(Call, F, _),
    F \== (',').

%% tool_first_goal(+Body, -Call): the first call in a conjunction body.
%% tool_first_goal((A, _), Call) :- !, tool_first_goal(A, Call).
tool_first_goal(Call, Call).

%% ============================================================
%% Complexity advisories
%% ============================================================
%%
%% The goal is many small composable skills, not one clever predicate. These
%% checks catch the shapes a model falls into when it reaches for Prolog instead
%% of composition: a long clause, inline Python long enough to belong in a
%% script, and an `agent_main` that returns a value instead of answering.
repl_validate_complexity(SessionId, Warnings) :-
    findall(W, complexity_violation(SessionId, W), Raw),
    list_to_set(Raw, Warnings).

complexity_violation(SessionId, Warning) :-
    current_predicate(SessionId:Name/Arity),
    integer(Arity),
    repl_user_predicate(SessionId, Name, Arity),
    functor(Head, Name, Arity),
    clause(SessionId:Head, Body),
    Body \== true,
    (   Name == agent_main,
        Arity > 0,
        \+ body_calls_predicate(Body, answer, 1)
    ->  format(string(Warning),
            'agent_main/~w has arguments but never calls answer/1. `agent_main/N` takes the run inputs; return the result with answer/1, not as an extra output argument.',
            [Arity])
    ;   body_goal_count(Body, Count),
        Count > 12
    ->  format(string(Warning),
            '~w/~w has ~w goals in one clause. Split it into named skills and compose them (A, B) or with maplist/3; a clause this long is where a harness stops being reviewable.',
            [Name, Arity, Count])
    ;   body_inline_python_lines(Body, Lines),
        Lines > 3
    ->  format(string(Warning),
            '~w/~w embeds ~w lines of Python in a DML string. Put the script in a workspace file, link it with script_file/2, and call run_script(Name, Args, Value).',
            [Name, Arity, Lines])
    ;   fail
    ).

body_calls_predicate(Body, Name, Arity) :-
    sub_term(Sub, Body),
    compound(Sub),
    compound_name_arity(Sub, Name, Arity).

body_goal_count(Body, Count) :-
    conj_list(Body, Goals),
    length(Goals, Count).

body_inline_python_lines(Body, Lines) :-
    sub_term(Sub, Body),
    compound(Sub),
    compound_name_arity(Sub, python, _Arity),
    Sub =.. [_|Options],
    python_option(code, Options, Code),
    string(Code),
    split_string(Code, "\n", "", Lines0),
    length(Lines0, Lines).

%% python_option(+Key, +Options, -Value)
%% `exec(python(code: "…"))` reaches Prolog as `python(:(code, "…"))`; a dict is
%% also accepted. Both spell the same option.
python_option(Key, Options, Value) :-
    member(Option, Options),
    (   is_dict(Option)
    ->  get_dict(Key, Option, Value)
    ;   compound_name_arity(Option, :, 2),
        arg(1, Option, Key),
        arg(2, Option, Value)
    ).

%% True when the predicate has at least one clause with a real body (not a fact).
repl_predicate_has_rule(SessionId, Name, Arity) :-
    functor(Head, Name, Arity),
    clause(SessionId:Head, Body),
    Body \== true,
    !.

%% repl_probe_nondeterminism(+SessionId, +Name, +Arity, +Threshold, +Bound, -Result)
%% Result: one | many | timeout | data | unsafe | removed | error.
repl_probe_nondeterminism(SessionId, Name, Arity, Threshold, Bound, Result) :-
    (   \+ current_predicate(SessionId:Name/Arity)
    ->  Result = removed
    ;   \+ repl_predicate_has_rule(SessionId, Name, Arity)
    ->  Result = data
    ;   \+ repl_predicate_pure(SessionId, Name, Arity)
    ->  Result = unsafe
    ;   functor(Head, Name, Arity),
        N is Threshold + 1,
        catch(
            (   with_output_to(string(_),
                    call_with_inference_limit(call_nth(SessionId:Head, N), Bound, R)),
                (   R == false -> Result = one
                ;   R == inference_limit_exceeded -> Result = timeout
                ;   R == true -> Result = many
                ;   R == (!) -> Result = many   % success is returned as `!` in this build
                ;   Result = error
                )
            ),
            _,
            Result = error
        )
    ).

%% repl_history_listing(+SessionId)
%% Human-readable tail for `listing(history)`.
repl_history_listing(SessionId) :-
    (   current_predicate(SessionId:harness_head/4),
        SessionId:harness_head(Version, Timestamp, HeadSession, _Turn)
    ->  format("harness_head(~w, ~w, ~w)~n", [Version, Timestamp, HeadSession])
    ;   format("harness_head(none)~n")
    ),
    (   current_predicate(SessionId:harness_session/5)
    ->  forall(SessionId:harness_session(Sid, Started, Model, Backend, Dir),
            format("harness_session(~w, ~w, ~w, ~w, ~w)~n", [Sid, Started, Model, Backend, Dir]))
    ;   true
    ),
    (   current_predicate(SessionId:harness_change/5)
    ->  forall(SessionId:harness_change(V, Ts, Kind, Sid, Turn),
            format("harness_change(~w, ~w, ~w, ~w, ~w)~n", [V, Ts, Kind, Sid, Turn]))
    ;   true
    ).

%% repl_history_summary(+SessionId, -Text)
%% One-line history for the meta prompt manifest.
repl_history_summary(SessionId, Text) :-
    (   current_predicate(SessionId:harness_head/4),
        SessionId:harness_head(Version, Timestamp, HeadSession, _Turn)
    ->  true
    ;   Version = none, Timestamp = none, HeadSession = none
    ),
    (   current_predicate(SessionId:harness_session/5)
    ->  findall(s, SessionId:harness_session(_, _, _, _, _), Sessions0),
        length(Sessions0, Sessions)
    ;   Sessions = 0
    ),
    (   current_predicate(SessionId:harness_change/5)
    ->  findall(c, SessionId:harness_change(_, _, _, _, _), Changes0),
        length(Changes0, Changes)
    ;   Changes = 0
    ),
    format(atom(Text), 'version ~w (updated ~w by ~w), ~w session(s), ~w change(s)',
        [Version, Timestamp, HeadSession, Sessions, Changes]).

%% repl_meta_prompt(+SessionId, +Request, -PromptText)
%% Assembles the deterministic code-writing prompt: authoring contract, host
%% tool catalog, harness manifest, recent meta memory, the request, and the
%% output contract.
repl_meta_prompt(SessionId, Request, Prompt) :-
    (   session_meta_catalog(SessionId, Catalog) -> true ; Catalog = "" ),
    (   session_dml_reference(SessionId, Reference) -> true ; Reference = "" ),
    (   session_authoring_examples(SessionId, Authoring) -> true ; Authoring = "" ),
    (   session_harness_examples(SessionId, Examples) -> true ; Examples = "" ),
    (   session_prolog_snippets(SessionId, Snippets) -> true ; Snippets = "" ),
    repl_manifest(SessionId, Manifest),
    repl_meta_memory_text(SessionId, MemoryText),
    % The template is the bundled META_PROMPT.md, injected by the host via
    % repl_set_meta_template/2. The fallback keeps the prompt usable when no
    % template was set (e.g. a direct repl_meta_prompt/3 call).
    (   session_meta_template(SessionId, Template)
    ->  true
    ;   Template = "You are the DeepClause REPL harness author.~n~nHOST TOOL CATALOG~n{{CATALOG}}~n~nUSER REQUEST~n{{REQUEST}}~n"
    ),
    replace_all(Template, "{{CATALOG}}", Catalog, P1),
    replace_all(P1, "{{REFERENCE}}", Reference, P2),
    replace_all(P2, "{{AUTHORING}}", Authoring, P3),
    replace_all(P3, "{{EXAMPLES}}", Examples, P4),
    replace_all(P4, "{{SNIPPETS}}", Snippets, P5),
    replace_all(P5, "{{MANIFEST}}", Manifest, P6),
    replace_all(P6, "{{MEMORY}}", MemoryText, P7),
    replace_all(P7, "{{REQUEST}}", Request, Prompt).

%% replace_all(+Text, +From, +To, -Out)
%% Literal, all-occurrences substring replacement. Fills the meta-prompt
%% template's {{PLACEHOLDER}} sections.
replace_all(Text, From, To, Out) :-
    string_codes(Text, TextCodes),
    string_codes(From, FromCodes),
    string_codes(To, ToCodes),
    replace_all_codes(TextCodes, FromCodes, ToCodes, OutCodes),
    string_codes(Out, OutCodes).

replace_all_codes([], _, _, []) :- !.
replace_all_codes(Codes, From, To, Out) :-
    From \== [],
    (   append(From, Rest, Codes)
    ->  append(To, Tail, Out),
        replace_all_codes(Rest, From, To, Tail)
    ;   Codes = [C|Cs],
        Out = [C|Tail],
        replace_all_codes(Cs, From, To, Tail)
    ).

repl_meta_prompt(Request, Prompt) :-
    get_session_id(SessionId),
    repl_meta_prompt(SessionId, Request, Prompt).

%% repl_run_meta(+SessionId, +PromptText, -FrameId, -Error)
%% Creates the meta frame running the code-writing task.
repl_run_meta(SessionId, PromptText, FrameId, Error) :-
    catch(
        (   repl_initial_state(SessionId, meta, State),
            create_frame_raw(SessionId, meta, 0,
                deepclause_mi:repl_meta_solve(PromptText, SessionId, State),
                FrameId),
            Error = none
        ),
        CreateError,
        format(atom(Error), '~w', [CreateError])
    ).

repl_meta_solve(PromptText, SessionId, State) :-
    nb_setval(current_session_id, SessionId),
    catch(
        (   mi_call(
                task_named(PromptText, [DMLCode, Answer],
                    [typed_var{name:'DMLCode', type:string},
                     typed_var{name:'Answer', type:string}]),
                State, _StateOut),
            % The task's own memory (incl. the assembled prompt and tool results)
            % is ephemeral. The host records a clean user/assistant pair with
            % repl_record_meta/3 after the turn; that becomes the next turn's
            % conversation history (a normal messages array).
            engine_yield(meta_result(DMLCode, Answer))
        ),
        MetaError,
        (   format(atom(Msg), '~w', [MetaError]),
            engine_yield(error(Msg))
        )
    ).

%% repl_record_meta(+SessionId, +Request, +Summary)
%% Appends a short outcome note to meta memory (bounded).
repl_record_meta(SessionId, Request, Summary) :-
    (   session_meta_memory(SessionId, Memory)
    ->  true
    ;   Memory = []
    ),
    append(Memory,
        [message{role: user, content: Request},
         message{role: assistant, content: Summary}],
        Combined),
    % Keep every system message (compaction checkpoints) and the last 20
    % conversational messages; naive last_n/3 would evict old checkpoints.
    findall(M, (member(M, Combined), repl_system_message(M)), SystemMessages),
    findall(M, (member(M, Combined), \+ repl_system_message(M)), Conversational),
    last_n(Conversational, 20, Recent),
    append(SystemMessages, Recent, Bounded),
    retractall(session_meta_memory(SessionId, _)),
    assertz(session_meta_memory(SessionId, Bounded)).

%% repl_system_message(+Message)
repl_system_message(message{role: system, content: _}).

%% repl_get_memory(+SessionId, +Slot, -Messages)
%% Read a live memory slot as the message list stored in the session.
repl_get_memory(SessionId, Slot, Messages) :-
    (   Slot == meta
    ->  (   session_meta_memory(SessionId, Memory)
        ->  true
        ;   Memory = []
        )
    ;   (   session_repl_memory(SessionId, Memory)
        ->  true
        ;   Memory = []
        )
    ),
    Messages = Memory.

%% repl_set_memory(+SessionId, +Slot, +Messages)
%% Replace a live memory slot (used by host-side TypeScript compaction).
repl_set_memory(SessionId, Slot, Messages) :-
    (   Slot == meta
    ->  retractall(session_meta_memory(SessionId, _)),
        assertz(session_meta_memory(SessionId, Messages))
    ;   retractall(session_repl_memory(SessionId, _)),
        assertz(session_repl_memory(SessionId, Messages))
    ).

%% repl_note_resumed(+SessionId, +Text)
%% Record that the session was restored from a saved snapshot. Added to both
%% memory slots so the authoring agent and every task/N see it. Any earlier
%% note is replaced, so a session resumed many times carries one line, not a
%% growing stack.
repl_note_resumed(SessionId, Text) :-
    atom_string(TextAtom, Text),
    Note = message{role: system, content: TextAtom},
    forall(member(Slot, [harness, meta]), (
        repl_get_memory(SessionId, Slot, Messages),
        exclude(is_resume_note, Messages, Kept),
        append(Kept, [Note], Next),
        repl_set_memory(SessionId, Slot, Next)
    )).

%% is_resume_note(+Message)
%% True for a prior `repl_note_resumed/2` message, matched by its opening words.
%% The content may be an atom (as first written) or a string (after a task/N
%% round-trips the memory through the runner), so accept either.
is_resume_note(message{role: system, content: Content}) :-
    (   atom(Content)
    ->  sub_atom(Content, 0, _, _, 'This session was reloaded')
    ;   string(Content)
    ->  sub_string(Content, 0, _, _, "This session was reloaded")
    ;   fail
    ).

%% ---- Edit transactions ----

%% repl_snapshot_save(+SessionId)
%% Snapshots the living module, tool bookkeeping, directives, and harness
%% memory so a failed prompt leaves the harness untouched.
repl_snapshot_save(SessionId) :-
    retractall(repl_snapshot(SessionId, _)),
    findall(Clause,
        (   current_predicate(SessionId:Name/Arity),
            repl_user_predicate(SessionId, Name, Arity),
            functor(Head, Name, Arity),
            clause(SessionId:Head, Body),
            (   Body == true
            ->  Clause = Head
            ;   Clause = (Head :- Body)
            )
        ),
        Clauses),
    findall(Name, session_user_tools(SessionId, Name), Tools),
    findall(Name-Schema, session_user_tool_schema(SessionId, Name, Schema), Schemas),
    (   current_predicate(SessionId:tool_source/2)
    ->  findall(Name-Source, SessionId:tool_source(Name, Source), ToolSources)
    ;   ToolSources = []
    ),
    findall(Directive, session_directive(SessionId, Directive), Directives),
    findall(Name/Arity, session_harness_export(SessionId, Name, Arity), Exports),
    findall(import(Import, Target, TargetImport), session_harness_import(SessionId, Import, Target, TargetImport), Import0),
    (   session_repl_memory(SessionId, Memory) -> true ; Memory = [] ),
    assertz(repl_snapshot(SessionId, snapshot{
        clauses: Clauses,
        tools: Tools,
        schemas: Schemas,
        tool_sources: ToolSources,
        directives: Directives,
        exports: Exports,
        imports: Import0,
        memory: Memory
    })).

%% repl_snapshot_restore(+SessionId)
repl_snapshot_restore(SessionId) :-
    mi_clear_cut_classes(SessionId),
    (   repl_snapshot(SessionId, Snapshot)
    ->  retract(repl_snapshot(SessionId, Snapshot)),
        findall(Name/Arity,
            (   current_predicate(SessionId:Name/Arity),
                repl_user_predicate(SessionId, Name, Arity)
            ),
            Preds),
        forall(member(AbName/AbArity, Preds),
            catch(abolish(SessionId:AbName/AbArity), _, true)),
        forall(member(Clause, Snapshot.clauses), assertz(SessionId:Clause)),
        retractall(session_user_tools(SessionId, _)),
        forall(member(Tool, Snapshot.tools), assertz(session_user_tools(SessionId, Tool))),
        retractall(session_user_tool_schema(SessionId, _, _)),
        forall(member(SchemaName-Schema, Snapshot.schemas),
            assertz(session_user_tool_schema(SessionId, SchemaName, Schema))),
        (   current_predicate(SessionId:tool_source/2)
        ->  retractall(SessionId:tool_source(_, _))
        ;   true
        ),
        forall(member(SourceName-Source, Snapshot.tool_sources),
            assertz(SessionId:tool_source(SourceName, Source))),
        retractall(session_directive(SessionId, _)),
        forall(member(Directive, Snapshot.directives),
            assertz(session_directive(SessionId, Directive))),
        retractall(session_harness_export(SessionId, _, _)),
        (   get_dict(exports, Snapshot, SnapshotExports)
        ->  forall(member(ExportName/ExportArity, SnapshotExports),
                assertz(session_harness_export(SessionId, ExportName, ExportArity)))
        ;   true
        ),
        retractall(session_harness_import(SessionId, _, _, _)),
        (   get_dict(imports, Snapshot, SnapshotImports)
        ->  true
        ;   SnapshotImports = []
        ),
        forall(member(import(Import, Target, TargetImport), SnapshotImports),
            assertz(session_harness_import(SessionId, Import, Target, TargetImport))),
        retractall(session_repl_memory(SessionId, _)),
        assertz(session_repl_memory(SessionId, Snapshot.memory))
    ;   true
    ).

%% repl_parse_source(+SessionId, +Source, -Preds, -Error)
%% Validates generated DML and collects the predicates it defines.
repl_parse_source(SessionId, Source, Preds, Error) :-
    catch(
        (   open_string(Source, Stream),
            repl_collect_source_predicates(Stream, SessionId, Preds0),
            close(Stream),
            (   member(Name0/_, Preds0),
                repl_protected_name(Name0)
            ->  format(atom(Error), 'generated code defines reserved predicate ~w', [Name0])
            ;   sort(Preds0, Preds),
                Error = none
            )
        ),
        ParseError,
        format(atom(Error), '~w', [ParseError])
    ).

%% repl_collect_source_predicates(+Stream, +SessionId, -Preds)
%% Reads with the session's operator table and executes `:- use_module(...)`
%% directives as it goes, exactly like the load path. This is what lets library
%% operators (CLP(FD)'s #=/ins, etc.) be used in committed source: without it,
%% validation parsed the source with an empty operator table and rejected code
%% that loads fine.
repl_collect_source_predicates(Stream, SessionId, Preds) :-
    read_term(Stream, Term, [module(SessionId)]),
    (   Term == end_of_file
    ->  Preds = []
    ;   (   Term = (:- Directive)
        ->  catch(process_directive(Directive, SessionId), _, true),
            Preds = Rest
        ;   Term = repl_delete(_)
        ->  Preds = Rest
        ;   Term = (Head :- _)
        ->  functor(Head, Name, Arity),
            Preds = [Name/Arity|Rest]
        ;   functor(Term, Name, Arity),
            Preds = [Name/Arity|Rest]
        ),
        repl_collect_source_predicates(Stream, SessionId, Rest)
    ).

%% repl_commit(+SessionId, +Source, -Result)
%% Transactional commit: validate, replace-by-predicate, then load the returned
%% source. Result = ok | 'error(Message)'. Never throws; failures are reported
%% through Result so the caller can decide whether to repair.
repl_commit(SessionId, Source, Result) :-
    catch(
        repl_commit_unsafe(SessionId, Source, Result),
        CommitError,
        format(atom(Result), 'error(~w)', [CommitError])
    ).

repl_commit_unsafe(SessionId, Source, Result) :-
    guard_not_frozen(SessionId),
    repl_parse_source(SessionId, Source, Preds, ParseError),
    repl_commit_from_parse(SessionId, Source, Preds, ParseError, Result).

repl_commit_from_parse(_SessionId, _Source, _Preds, ParseError, Result) :-
    ParseError \== none,
    !,
    commit_error(ParseError, Result).
repl_commit_from_parse(SessionId, Source, Preds, none, Result) :-
    forall(member(Name/Arity, Preds),
        catch(abolish(SessionId:Name/Arity), _, true)),
    load_code(SessionId, Source, LoadError),
    (   LoadError == none
    ->  retractall(session_last_commit(SessionId, _)),
        assertz(session_last_commit(SessionId, Preds))
    ;   true
    ),
    repl_commit_from_load(LoadError, Result).

%% repl_last_commit_summary(+SessionId, -Text)
%% Rendered "name/arity, name/arity" of the predicates the last commit replaced.
repl_last_commit_summary(SessionId, Text) :-
    (   session_last_commit(SessionId, Preds), Preds \= []
    ->  with_output_to(string(Text), print_pred_list(Preds))
    ;   Text = ""
    ).

print_pred_list([]).
print_pred_list([Name/Arity]) :-
    !,
    format("~w/~w", [Name, Arity]).
print_pred_list([Name/Arity|Rest]) :-
    format("~w/~w, ", [Name, Arity]),
    print_pred_list(Rest).

repl_commit_from_load(LoadError, Result) :-
    LoadError \== none,
    !,
    commit_error(LoadError, Result).
repl_commit_from_load(none, ok).

commit_error(Message, Result) :-
    format(atom(Result), 'error(~w)', [Message]).

%% repl_execute_frame(+SessionId, +GoalText, -FrameId, -Error)
%% Creates a child frame for the meta `execute` tool.
repl_execute_frame(SessionId, GoalText, FrameId, Error) :-
    catch(
        (   read_repl_goal(SessionId, GoalText, Goal, Names),
            (   repl_reserved(Goal)
            ->  throw(error(permission_error(execute, reserved_predicate, Goal),
                        context(repl_execute_frame/4, 'cannot execute a reserved predicate')))
            ;   true
            ),
            repl_initial_state(SessionId, nested, State),
            create_frame_raw(SessionId, nested, 1,
                deepclause_mi:repl_solve(Goal, Names, SessionId, State),
                FrameId),
            Error = none
        ),
        ExecuteError,
        format(atom(Error), '~w', [ExecuteError])
    ).

%% A hook uses an owned frame: interpret its body once, then validate outputs
%% natively rather than exposing reserved host helpers to interpreted DML.
repl_hook_frame(SessionId, GoalText, FrameId, Error) :-
    catch((
        read_repl_goal(SessionId, GoalText, Goal, Names),
        memberchk('HookState'=HookState, Names), memberchk('HookDecision'=Decision, Names),
        repl_initial_state(SessionId, nested, State),
        create_frame_raw(SessionId, nested, 1,
            deepclause_mi:repl_hook_solve(SessionId, Goal, State, HookState, Decision), FrameId),
        Error = none
    ), E, format(atom(Error), '~w', [E])).

repl_hook_solve(SessionId, Goal, State, HookState, Decision) :-
    nb_setval(current_session_id, SessionId),
    once(mi_call(Goal, State, StateOut)),
    repl_hook_result(HookState, Decision, Json),
    store_memory_for_state(SessionId, StateOut),
    render_binding(Json, Text), engine_yield(solution(['HookJson'-Text], true)).

%% Work hook outputs are data, never serialized executable continuations.
repl_hook_state(Text, Canonical) :-
    string_length(Text, Length), Length =< 65536,
    read_term_from_atom(Text, State, [syntax_errors(error)]),
    repl_hook_state_value(State),
    with_output_to(string(Canonical), write_term(State, [quoted(true), ignore_ops(true), max_depth(0)])).

repl_hook_state_value(State) :-
    ( ground(State), acyclic_term(State), hook_data(State, 32)
    -> true
    ; throw(error(domain_error(hook_state, 'expected bounded ground data'), _))
    ).

hook_data(Value, Depth) :-
    Depth > 0,
    ( atom(Value) -> true
    ; string(Value) -> true
    ; integer(Value) -> abs(Value) =< 9007199254740991
    ; float(Value) -> float_class(Value, Class), memberchk(Class, [normal, subnormal, zero])
    ; Next is Depth - 1,
      ( is_list(Value) -> maplist(hook_data_at(Next), Value)
      ; is_dict(Value), dict_pairs(Value, Tag, Pairs), atom(Tag),
        maplist(hook_pair_at(Next), Pairs)
      )
    ).
hook_data_at(Depth, Value) :- hook_data(Value, Depth).
hook_pair_at(Depth, _-Value) :- hook_data(Value, Depth).

repl_hook_result(State, Decision, Json) :-
    repl_hook_state_value(State),
    ( ground(Decision),
      ( Decision == continue -> Action = continue, Text = ""
      ; Decision == consume -> Action = consume, Text = ""
      ; Decision = reply(Text), string(Text) -> Action = reply
      ; Decision = reject(Text), string(Text) -> Action = reject
      )
    -> true
    ; throw(error(domain_error(hook_decision, 'expected continue, reply(Text), or reject(Reason)'), _))
    ),
    with_output_to(string(StateText), write_term(State, [quoted(true), ignore_ops(true), max_depth(0)])),
    string_length(StateText, Size),
    ( Size =< 65536 -> true ; throw(error(resource_error(hook_state_size), _)) ),
    atom_json_dict(Atom, _{state:StateText, action:Action, text:Text}, []), atom_string(Atom, Json).

repl_hook_memory(SessionId, Json) :-
    repl_get_memory(SessionId, harness, Memory),
    maplist(hook_memory_entry, Memory, Entries),
    atom_json_dict(Atom, Entries, []), atom_string(Atom, Json).
hook_memory_entry(Message, Entry) :-
    get_dict(role, Message, Role), memberchk(Role, [system, user, assistant]),
    get_dict(content, Message, Content0), text_value(Content0, Content),
    Base = _{role:Role, content:Content},
    ( get_dict(hook_ref, Message, Ref) -> put_dict(ref, Base, Ref, WithRef) ; WithRef = Base ),
    ( get_dict(media, Message, Media) -> put_dict(media, WithRef, Media, Entry) ; Entry = WithRef ).

%% determine_agent_goal(+SessionId, +Args, -Goal)
%% Args is a list of positional arguments - passed directly to agent_main
%% Prefers arity that matches the number of arguments provided
determine_agent_goal(SessionId, [], SessionId:agent_main) :-
    current_predicate(SessionId:agent_main/0), !.
determine_agent_goal(SessionId, [Arg1], SessionId:agent_main(Arg1)) :-
    current_predicate(SessionId:agent_main/1), !.
determine_agent_goal(SessionId, [Arg1, Arg2], SessionId:agent_main(Arg1, Arg2)) :-
    current_predicate(SessionId:agent_main/2), !.
determine_agent_goal(SessionId, [Arg1, Arg2, Arg3], SessionId:agent_main(Arg1, Arg2, Arg3)) :-
    current_predicate(SessionId:agent_main/3), !.
% Fallback: if no exact arity match, try best fit
determine_agent_goal(SessionId, Args, Goal) :-
    current_predicate(SessionId:agent_main/1), !,
    (   Args = [Arg1|_]
    ->  Goal = SessionId:agent_main(Arg1)
    ;   Goal = SessionId:agent_main(_)
    ).
determine_agent_goal(SessionId, Args, Goal) :-
    current_predicate(SessionId:agent_main/2), !,
    (   Args = [Arg1, Arg2|_]
    ->  Goal = SessionId:agent_main(Arg1, Arg2)
    ;   Args = [Arg1|_]
    ->  Goal = SessionId:agent_main(Arg1, _)
    ;   Goal = SessionId:agent_main(_, _)
    ).
determine_agent_goal(SessionId, Args, Goal) :-
    current_predicate(SessionId:agent_main/3), !,
    (   Args = [Arg1, Arg2, Arg3|_]
    ->  Goal = SessionId:agent_main(Arg1, Arg2, Arg3)
    ;   Args = [Arg1, Arg2|_]
    ->  Goal = SessionId:agent_main(Arg1, Arg2, _)
    ;   Args = [Arg1|_]
    ->  Goal = SessionId:agent_main(Arg1, _, _)
    ;   Goal = SessionId:agent_main(_, _, _)
    ).
determine_agent_goal(SessionId, _Args, SessionId:agent_main).

%% step_engine(+SessionId, -Status, -Content, -Payload)
%% Legacy single-engine entry point: resolves the session's default frame and
%% delegates to step_frame/4. Kept as a thin wrapper so existing callers are
%% unaffected by the frame refactor.
step_engine(SessionId, Status, Content, Payload) :-
    (   session_default_frame(SessionId, FrameId)
    ->  step_frame(FrameId, Status, Content, Payload)
    ;   Status = error,
        Content = 'No engine found for session',
        Payload = none
    ).

%% process_engine_result(+Result, -Status, -Content, -Payload)
process_engine_result(output(Text), output, Text, none) :- !.
process_engine_result(media(Payload), media, '', Payload) :- is_dict(Payload), !.
process_engine_result(html(Payload), html, '', Payload) :- is_dict(Payload), !.
process_engine_result(download(Payload), download, '', Payload) :- is_dict(Payload), !.
process_engine_result(log(Text), log, Text, none) :- !.
process_engine_result(suspend(Continuation, Memory), suspend, '', payload{continuation: Continuation, memory: Memory}) :- !.
process_engine_result(answer(Text), answer, Text, none) :- !.
%% Current 8-arg format (with model spec from with_model/2)
%% Conversation: the same loop with `mode: chat` (no finish, ends when the model stops).
process_engine_result(request_agent_loop(Desc, Vars, Tools, Memory, ToolScope, ReasoningEffort, RecipeContext, ModelSpec, Mode), request_agent_loop, '',
    payload{taskDescription: Desc, outputVars: Vars, userTools: Tools, memory: Memory, toolScope: ToolScope, reasoningEffort: ReasoningEffort, recipeContext: RecipeContext, modelSpec: ModelSpec, mode: Mode}) :- !.
process_engine_result(request_agent_loop(Desc, Vars, Tools, Memory, ToolScope, ReasoningEffort, RecipeContext, ModelSpec), request_agent_loop, '',
    payload{taskDescription: Desc, outputVars: Vars, userTools: Tools, memory: Memory, toolScope: ToolScope, reasoningEffort: ReasoningEffort, recipeContext: RecipeContext, modelSpec: ModelSpec}) :- !.
%% Prompt-family 6-arg format (tool scope + model spec; no reasoning/recipe)
process_engine_result(request_agent_loop(Desc, Vars, Tools, Memory, ToolScope, ModelSpec), request_agent_loop, '',
    payload{taskDescription: Desc, outputVars: Vars, userTools: Tools, memory: Memory, toolScope: ToolScope, reasoningEffort: none, recipeContext: "", modelSpec: ModelSpec}) :- !.
%% Note: Memory and tool scope are now passed in the payload for the agent loop
process_engine_result(request_agent_loop(Desc, Vars, Tools, Memory, ToolScope, ReasoningEffort, RecipeContext), request_agent_loop, '',
    payload{taskDescription: Desc, outputVars: Vars, userTools: Tools, memory: Memory, toolScope: ToolScope, reasoningEffort: ReasoningEffort, recipeContext: RecipeContext}) :- !.
%% Legacy 5-arg format (no reasoning/recipe)
process_engine_result(request_agent_loop(Desc, Vars, Tools, Memory, ToolScope), request_agent_loop, '', 
    payload{taskDescription: Desc, outputVars: Vars, userTools: Tools, memory: Memory, toolScope: ToolScope, reasoningEffort: none, recipeContext: ""}) :- !.
%% Legacy 4-arg format (no tool scope)
process_engine_result(request_agent_loop(Desc, Vars, Tools, Memory), request_agent_loop, '', 
    payload{taskDescription: Desc, outputVars: Vars, userTools: Tools, memory: Memory, toolScope: none, reasoningEffort: none, recipeContext: ""}) :- !.
process_engine_result(request_exec(Tool, Args), request_exec, '',
    payload{toolName: Tool, args: Args}) :- !.
%% Process primitives (spawn/send/receive/...) are yielded to the host, which
%% owns identity, mailboxes, links, monitors, and naming.
process_engine_result(request_proc(Request), request_proc, '', Payload) :-
    proc_request_payload(Request, Payload).

%% Forms (docs/DML_FORMS.md). The host owns the registry; these carry the
%% operation and, for `wait_form`, the change to deliver.
%% Conversation inbox: the host answers with the next item (see wait_next_item/3).
process_engine_result(wait_next(Accept), wait_next, '', payload{accept: Accept}) :- !.
process_engine_result(request_form(Op, Spec), request_form, '', payload{op: Op, spec: Spec}) :- !.
process_engine_result(request_form(update, FormId, Patch), request_form, '',
    payload{op: update, formId: FormId, patch: Patch}) :- !.
process_engine_result(request_form(errors, FormId, Issues), request_form, '',
    payload{op: errors, formId: FormId, issues: Issues}) :- !.
process_engine_result(request_form(close, FormId), request_form, '',
    payload{op: close, formId: FormId}) :- !.
process_engine_result(wait_form(FormId, Since, Timeout), wait_form, '',
    payload{formId: FormId, since: Since, timeout: Timeout}) :- !.

%% proc_request_payload(+Request, -Payload)
proc_request_payload(agent_self, payload{op: agent_self}) :- !.
proc_request_payload(agent_post(To, Message), payload{op: agent_post, to: To, message: Message}) :- !.
proc_request_payload(self, payload{op: self}) :- !.
proc_request_payload(spawn(Goal), payload{op: spawn, goal: Goal}) :- !.
proc_request_payload(spawn(Goal, Options), payload{op: spawn, goal: Goal, options: Options}) :- !.
proc_request_payload(send(To, Message), payload{op: send, to: To, message: Message}) :- !.
proc_request_payload(receive(Timeout), payload{op: receive, timeout: Timeout}) :- !.
proc_request_payload(requeue(Message), payload{op: requeue, message: Message}) :- !.
proc_request_payload(wait(Pid), payload{op: wait, pid: Pid}) :- !.
proc_request_payload(exit(Reason), payload{op: exit, reason: Reason}) :- !.
proc_request_payload(exit(Pid, Reason), payload{op: exit, pid: Pid, reason: Reason}) :- !.
proc_request_payload(process_info(Pid), payload{op: process_info, pid: Pid}) :- !.
proc_request_payload(register(Name, Pid), payload{op: register, name: Name, pid: Pid}) :- !.
proc_request_payload(whereis(Name), payload{op: whereis, name: Name}) :- !.
proc_request_payload(sleep(Milliseconds), payload{op: sleep, ms: Milliseconds}) :- !.
process_engine_result(request_sample_token(Prompt, Allowed, ModelSpec), request_sample_token, '',
    payload{prompt: Prompt, allowedTokens: Allowed, modelSpec: ModelSpec}) :- !.
process_engine_result(request_sample_token(Prompt, Allowed), request_sample_token, '',
    payload{prompt: Prompt, allowedTokens: Allowed, modelSpec: none}) :- !.
process_engine_result(request_llm(Messages, ModelSpec), request_llm, '',
    payload{messages: Messages, modelSpec: ModelSpec}) :- !.
process_engine_result(request_llm(Messages), request_llm, '',
    payload{messages: Messages, modelSpec: none}) :- !.
process_engine_result(request_judgment(Payload), request_judgment, '', Payload) :- !.
%% Tool result from inline tool execution
process_engine_result(tool_result(Result), tool_result, '',
    payload{result: Result}) :- !.
%% Goal-mode solution: bindings is a list of Name-RenderedText pairs.
process_engine_result(solution(Bindings, Deterministic), solution, '',
    payload{bindings: Bindings, deterministic: Deterministic}) :- !.
%% Prompt-mode meta task result: generated DML source and an optional direct
%% answer for simple questions.
process_engine_result(meta_result(Code, Answer), meta_result, '',
    payload{code: Code, answer: Answer}) :- !.
process_engine_result(wait_input(Prompt), wait_input, Prompt, none) :- !.
process_engine_result(error(Msg), error, Msg, none) :- !.
process_engine_result(Other, error, Msg, none) :-
    format(atom(Msg), 'Unknown engine result: ~w', [Other]).

%% destroy_engine(+SessionId)
destroy_engine(SessionId) :-
    % Destroy every frame belonging to this session (the default query frame and
    % any nested frames still alive). end_frame/1 also clears the default pointer.
    (   findall(FrameId, session_frame(FrameId, SessionId, _, _), FrameIds)
    ->  forall(member(FrameId, FrameIds), end_frame(FrameId))
    ;   true
    ),
    (   session_engine(SessionId, Engine)
    ->  catch(engine_destroy(Engine), _, true)
    ;   true
    ),
    retractall(session_default_frame(SessionId, _)),
    retractall(session_engine(SessionId, _)),
    retractall(session_params(SessionId, _)),
    retractall(session_user_tools(SessionId, _)),
    retractall(session_user_tool_schema(SessionId, _, _)),
    retractall(session_source_view(SessionId, _, _)),
    retractall(session_pending_input(SessionId, _)),
    retractall(session_input_cancelled(SessionId)),
    retractall(session_agent_result(SessionId, _)),
    retractall(session_exec_result(SessionId, _)),
    retractall(session_sample_token_result(SessionId, _)),
    retractall(session_llm_result(SessionId, _)),
    retractall(session_judgment_result(SessionId, _)),
    reset_trace_store(SessionId),
    retractall(session_trace_enabled(SessionId, _)),
    (   current_module(SessionId)
    ->  catch(
            (   findall(Head, 
                    (current_predicate(SessionId:Name/Arity), 
                     functor(Head, Name, Arity), 
                     clause(SessionId:Head, _)),
                    Heads),
                forall(member(H, Heads), retractall(SessionId:H))
            ),
            _,
            true
        )
    ;   true
    ).

%% ============================================================
%% Result Posting (from JavaScript)
%% ============================================================

%% post_agent_result(+SessionId, +Success, +Variables, +Messages)
%% Legacy form without a full memory replacement snapshot.
post_agent_result(SessionId, Success, Variables, Messages) :-
    post_agent_result(SessionId, Success, Variables, Messages, none).

post_agent_result(SessionId, Success, Variables, Messages, FullMemory) :-
    post_agent_result(SessionId, Success, Variables, Messages, FullMemory, "").

%% post_agent_result(+SessionId, +Success, +Variables, +Messages, +FullMemory, +Error)
%% Messages is a list of message{role: Role, content: Content} dicts.
%% FullMemory optionally replaces the entire state memory, including compacted system summaries.
%% Error is non-empty when the turn failed before producing a result (a model
%% error), so a caller can say what went wrong instead of guessing.
post_agent_result(SessionId, Success, Variables, Messages, FullMemory, Error) :-
    retractall(session_agent_result(SessionId, _)),
    assertz(session_agent_result(SessionId, result{success: Success, variables: Variables, messages: Messages, full_memory: FullMemory, error: Error})),
    post_signal_to_engine(SessionId, agent_done).

%% post_exec_result(+SessionId, +Status, +Result)
post_exec_result(SessionId, Status, Result) :-
    retractall(session_exec_result(SessionId, _)),
    assertz(session_exec_result(SessionId, result{status: Status, result: Result})),
    post_signal_to_engine(SessionId, exec_done).

%% post_proc_result(+SessionId, +Key, +Value)
%% Reply to a process primitive (spawn/send/receive/...). Key names the result.
post_proc_result(SessionId, Key, Value) :-
    retractall(session_proc_result(SessionId, Key, _)),
    assertz(session_proc_result(SessionId, Key, Value)),
    post_signal_to_engine(SessionId, proc_done).

%% post_form_result(+SessionId, +Result)
%% Reply to a forms primitive (`form/2`, `form_update/2`, `form_errors/2`,
%% `await_form/2,3`, `close_form/1`). Result is `ok(...)` or `error(...)`.
%% post_next_result(+SessionId, +Item)
%% The host answers `wait_next` with `user("...")`, `message(Term)`, or `closed`
%% when there is nobody left to talk to.
post_next_result(SessionId, Item) :-
    retractall(session_next_result(SessionId, _)),
    assertz(session_next_result(SessionId, Item)),
    post_signal_to_engine(SessionId, next_done).

post_form_result(SessionId, Result) :-
    retractall(session_form_result(SessionId, _)),
    assertz(session_form_result(SessionId, Result)),
    post_signal_to_engine(SessionId, form_done).

%% post_sample_token_result(+SessionId, +Status, +TokenOrError)
post_sample_token_result(SessionId, Status, TokenOrError) :-
    retractall(session_sample_token_result(SessionId, _)),
    assertz(session_sample_token_result(SessionId, result{status: Status, token: TokenOrError})),
    post_signal_to_engine(SessionId, sample_token_done).

%% post_judgment_result(+SessionId, +Status, +ValuesOrError)
%% On success Values is the list of answer values in question order.
post_judgment_result(SessionId, success, Values) :-
    retractall(session_judgment_result(SessionId, _)),
    assertz(session_judgment_result(SessionId, result{status: success, values: Values})),
    post_signal_to_engine(SessionId, judgment_done).
post_judgment_result(SessionId, failure, Error) :-
    retractall(session_judgment_result(SessionId, _)),
    assertz(session_judgment_result(SessionId, result{status: failure, error: Error})),
    post_signal_to_engine(SessionId, judgment_done).

%% post_llm_result(+SessionId, +Status, +TextOrError)
post_llm_result(SessionId, Status, TextOrError) :-
    retractall(session_llm_result(SessionId, _)),
    assertz(session_llm_result(SessionId, result{status: Status, text: TextOrError})),
    post_signal_to_engine(SessionId, llm_done).

%% provide_input(+SessionId, +Input)
provide_input(SessionId, Input) :-
    assertz(session_pending_input(SessionId, Input)),
    post_signal_to_engine(SessionId, input_provided).

%% provide_input_cancelled(+SessionId)
%% Non-interactive runs have no human. Signal the waiting input/2 to fail
%% instead of blocking.
provide_input_cancelled(SessionId) :-
    assertz(session_input_cancelled(SessionId)),
    post_signal_to_engine(SessionId, input_provided).

%% post_signal_to_engine(+SessionId, +Signal)
%% Posts a signal via dynamic predicate (most reliable for WASM engines)
%% Falls back to engine_post only if dynamic assert fails
post_signal_to_engine(SessionId, Signal) :-
    % Always use dynamic predicate - more reliable than engine_post in WASM
    assertz(session_pending_signal(SessionId, Signal)).

%% ============================================================
%% Meta-Interpreter Core - STATE THREADED VERSION
%% ============================================================

%% mi(+Goal, +StateIn, +SessionId)
%% Main meta-interpreter entry point
%% State = state{memory: [...], params: {...}}
mi(Goal, StateIn, SessionId) :-
    nb_setval(current_session_id, SessionId),
    catch(
        mi_call(Goal, StateIn, _StateOut),
        Error,
        (   Error == '$answer_commit'
        ->  true  % answer/1 threw to commit - success, no backtracking
        ;   Error == '$suspend_commit'
        ->  true  % suspend/1 threw to stop here; the host holds the continuation
        ;   Error == gas_exhausted
        ->  engine_yield(error("Gas exhausted: execution exceeded iteration limit")),
            fail
        ;   format(atom(ErrMsg), 'Runtime error: ~w', [Error]),
            engine_yield(error(ErrMsg)),
            fail
        )
    ),
    !.  % Cut to prevent backtracking after goal completes

%% ============================================================
%% State Helpers
%% ============================================================

%% add_memory(+StateIn, +Role, +Content, -StateOut)
add_memory(StateIn, Role, Content, StateOut) :-
    Message = message{role: Role, content: Content},
    OldMemory = StateIn.memory,
    append(OldMemory, [Message], NewMemory),
    StateOut = StateIn.put(memory, NewMemory).

%% get_memory(+State, -Memory)
get_memory(State, Memory) :-
    Memory = State.memory.

%% get_params(+State, -Params)
get_params(State, Params) :-
    Params = State.params.

%% get_context_stack(+State, -Stack)
get_context_stack(State, Stack) :-
    (   get_dict(context_stack, State, Stack)
    ->  true
    ;   Stack = []
    ).

%% set_context_stack(+StateIn, +Stack, -StateOut)
set_context_stack(StateIn, Stack, StateOut) :-
    StateOut = StateIn.put(context_stack, Stack).

%% set_memory(+StateIn, +Memory, -StateOut)
set_memory(StateIn, Memory, StateOut) :-
    StateOut = StateIn.put(memory, Memory).

%% is_system_memory_message(+Message)
%% True if the memory message has role=system
is_system_memory_message(Message) :-
    is_dict(Message),
    get_dict(role, Message, system).

%% ============================================================
%% Tool Scope Helpers
%% ============================================================
%% Tool scoping allows manual control over which tools are available
%% in nested tasks. The scope is stored in state and passed through
%% the request_agent_loop payload.

%% get_tool_scope(+State, -Scope)
%% Returns the current tool scope, or 'none' if not set
get_tool_scope(State, Scope) :-
    (   get_dict(tool_scope, State, Scope)
    ->  true
    ;   Scope = none
    ).

%% set_tool_scope(+StateIn, +Scope, -StateOut)
set_tool_scope(StateIn, Scope, StateOut) :-
    StateOut = StateIn.put(tool_scope, Scope).

%% clear_tool_scope(+StateIn, -StateOut)
clear_tool_scope(StateIn, StateOut) :-
    (   get_dict(tool_scope, StateIn, _)
    ->  del_dict(tool_scope, StateIn, _, StateOut)
    ;   StateOut = StateIn
    ).

%% ============================================================
%% Reasoning Effort Helpers
%% ============================================================

%% set_reasoning_effort_state(+StateIn, +Effort, -StateOut)
set_reasoning_effort_state(StateIn, Effort, StateOut) :-
    StateOut = StateIn.put(reasoning_effort, Effort).

%% clear_reasoning_effort_state(+StateIn, -StateOut)
clear_reasoning_effort_state(StateIn, StateOut) :-
    (   get_dict(reasoning_effort, StateIn, _)
    ->  del_dict(reasoning_effort, StateIn, _, StateOut)
    ;   StateOut = StateIn
    ).

%% get_reasoning_effort(+State, -Effort)
get_reasoning_effort(State, Effort) :-
    (   get_dict(reasoning_effort, State, Effort)
    ->  true
    ;   Effort = none
    ).

%% set_model_state(+StateIn, +Spec, -StateOut)
set_model_state(StateIn, Spec, StateOut) :-
    StateOut = StateIn.put(model_spec, Spec).

%% clear_model_state(+StateIn, -StateOut)
clear_model_state(StateIn, StateOut) :-
    (   get_dict(model_spec, StateIn, _)
    ->  del_dict(model_spec, StateIn, _, StateOut)
    ;   StateOut = StateIn
    ).

%% get_model_spec(+State, -Spec)
%% `none` means "no override" (use the session model).
get_model_spec(State, Spec) :-
    (   get_dict(model_spec, State, Spec)
    ->  true
    ;   Spec = none
    ).

%% ============================================================
%% Recipe Context Helpers
%% ============================================================

%% load_recipe_content(+Query, +StateIn, -StateOut, -Content)
load_recipe_content(Query, StateIn, StateOut, RecipeContent) :-
    mi_call(exec(consult_recipes(query: Query, max_results: 1), Result), StateIn, StateOut),
    get_dict(matches, Result, Matches),
    (   Matches = [Match|_]
    ->  get_dict(content, Match, RecipeContent)
    ;   RecipeContent = ""
    ).

%% set_recipe_context(+StateIn, +Content, -StateOut)
set_recipe_context(StateIn, "", StateIn) :- !.
set_recipe_context(StateIn, Content, StateOut) :-
    StateOut = StateIn.put(recipe_context, Content).

%% clear_recipe_context(+StateIn, -StateOut)
clear_recipe_context(StateIn, StateOut) :-
    (   get_dict(recipe_context, StateIn, _)
    ->  del_dict(recipe_context, StateIn, _, StateOut)
    ;   StateOut = StateIn
    ).

%% get_recipe_context(+State, -Context)
get_recipe_context(State, Context) :-
    (   get_dict(recipe_context, State, Context)
    ->  true
    ;   Context = ""
    ).

%% ============================================================
%% Trace Helpers
%% ============================================================

%% get_depth(+State, -Depth)
get_depth(State, Depth) :-
    (   get_dict(depth, State, Depth)
    ->  true
    ;   Depth = 0
    ).

%% set_depth(+StateIn, +Depth, -StateOut)
set_depth(StateIn, Depth, StateOut) :-
    StateOut = StateIn.put(depth, Depth).

%% get_harness_context(+State, -Module)
%% The module whose local predicates are currently being resolved. `session`
%% means the caller's live harness module.
get_harness_context(State, Module) :-
    (   is_dict(State), get_dict(harness_module, State, Module)
    ->  true
    ;   get_session_id(SessionId),
        Module = SessionId
    ).

set_harness_context(StateIn, Module, StateOut) :-
    StateOut = StateIn.put(harness_module, Module).

harness_module_loaded(Module) :-
    harness_module_owner(Module, _, _, _).

import_target(Owner, Name, Arity, TargetModule, TargetName) :-
    (   harness_module_loaded(Owner)
    ->  harness_module_import(Owner, Name/Arity, TargetModule, TargetName/Arity)
    ;   session_harness_import(Owner, Name/Arity, TargetModule, TargetName/Arity)
    ).

module_local_predicate(Module, Name, Arity) :-
    functor(Head, Name, Arity),
    predicate_property(Module:Head, defined),
    \+ predicate_property(Module:Head, imported_from(_)),
    \+ predicate_property(Module:Head, built_in),
    \+ predicate_property(Module:Head, foreign).

is_harness_module(Module) :-
    harness_module_owner(Module, _, _, _).

retarget_goal(Goal, Name, TargetGoal) :-
    Goal =.. [_|Args],
    TargetGoal =.. [Name|Args].

mi_call_harness_goal(Module, Goal, StateIn, StateOut) :-
    get_session_id(SessionId),
    get_harness_context(StateIn, Previous),
    (   Previous == Module
    ->  true
    ;   functor(Goal, Name, Arity),
        (   harness_module_export(Module, Name, Arity)
        ->  true
        ;   throw(error(permission_error(access, private_predicate, Module:Goal),
                    context(use_harness/2, 'only exported predicates are callable from another harness')))
        )
    ),
    get_depth(StateIn, Depth),
    NextDepth is Depth + 1,
    State1 = StateIn.put(depth, NextDepth),
    set_harness_context(State1, Module, State2),
    trace_goal_call(SessionId, Goal, Depth),
    (   clause(Module:Goal, Body)
    *-> (   Body == true
        ->  trace_goal_exit(SessionId, Goal, Depth),
            State3 = State2
        ;   mi_call(Body, State2, State3),
            trace_goal_exit(SessionId, Goal, Depth)
        ),
        State4 = State3.put(depth, Depth),
        set_harness_context(State4, Previous, StateOut)
    ;   trace_goal_fail(SessionId, Goal, Depth),
        fail
    ).

%% mi_call_dispatch for an unqualified goal inside a harness module. Local
%% predicates win; otherwise resolve that module's imports. Never fall through
%% to the caller's session module, which would leak private caller predicates.
mi_call_dispatch(Goal, StateIn, StateOut) :-
    get_session_id(SessionId),
    get_harness_context(StateIn, Current),
    Current \== SessionId,
    callable(Goal),
    \+ predicate_property(Goal, built_in),
    functor(Goal, Name, Arity),
    !,
    (   module_local_predicate(Current, Name, Arity)
    ->  mi_call_harness_goal(Current, Goal, StateIn, StateOut)
    ;   import_target(Current, Name, Arity, TargetModule, TargetName)
    ->  retarget_goal(Goal, TargetName, TargetGoal),
        mi_call_harness_goal(TargetModule, TargetGoal, StateIn, StateOut)
    ;   predicate_property(Current:Goal, defined)
    ->  get_depth(StateIn, Depth),
        trace_goal_call(SessionId, Goal, Depth),
        (   catch(call(Current:Goal), _, fail)
        ->  trace_goal_exit(SessionId, Goal, Depth), StateOut = StateIn
        ;   trace_goal_fail(SessionId, Goal, Depth), fail
        )
    ;   fail
    ).

%% add_trace_entry(+SessionId, +Type, +Predicate, +Args, +Depth)
%% Add a trace entry if tracing is enabled
add_trace_entry(SessionId, Type, Predicate, Args, Depth) :-
    add_trace_entry_result(SessionId, Type, Predicate, Args, none, Depth).

%% add_trace_entry_result(+SessionId, +Type, +Predicate, +Args, +ResultOrNone, +Depth)
%% Indexed, constant-time append with a hard cap. The list-backed log was
%% quadratic for long loops; this keeps a bounded store and can still be
%% serialized in order.
add_trace_entry_result(SessionId, Type, Predicate, Args, ResultOpt, Depth) :-
    (   session_trace_enabled(SessionId, true)
    ->  get_time(Now),
        Timestamp is round(Now * 1000),
        (   ResultOpt = none
        ->  Entry0 = trace{timestamp: Timestamp, type: Type, predicate: Predicate, args: Args, depth: Depth}
        ;   ResultOpt = some(Result),
            Entry0 = trace{timestamp: Timestamp, type: Type, predicate: Predicate, args: Args, result: Result, depth: Depth}
        ),
        add_trace_scope(Entry0, Entry),
        append_trace_entry(SessionId, Entry)
    ;   true
    ).

%% add_trace_scope(+EntryIn, -EntryOut)
%% Attach the current tool/workflow scope, so the UI can nest MI calls under
%% the host tool invocation that produced them.
add_trace_scope(Entry, EntryOut) :-
    get_session_id(SessionId),
    (   session_trace_scope(SessionId, [Scope|_])
    ->  put_dict(scope, Entry, Scope, EntryOut)
    ;   EntryOut = Entry
    ).

%% append_trace_entry(+SessionId, +Entry)
%% Bounded, indexed append used by normal MI entries and host tool roots.
append_trace_entry(SessionId, Entry) :-
    (   session_trace_count(SessionId, Count)
    ->  true
    ;   Count = 0,
        assertz(session_trace_count(SessionId, 0))
    ),
    Max = 50000,
    (   Count < Max
    ->  assertz(session_trace_entry(SessionId, Count, Entry)),
        Next is Count + 1,
        retractall(session_trace_count(SessionId, _)),
        assertz(session_trace_count(SessionId, Next))
    ;   true
    ).

%% repl_trace_tool_start(+SessionId, +Id, +Name, +ArgsJson)
repl_trace_tool_start(SessionId, Id, Name, ArgsJson) :-
    (   session_trace_enabled(SessionId, true)
    ->  get_time(Now),
        Timestamp is round(Now * 1000),
        (   session_trace_scope(SessionId, [Parent|_])
        ->  put_dict(scope, trace{timestamp: Timestamp, type: tool, predicate: Name,
                                  args: [ArgsJson], depth: 0, id: Id, scope: Parent}, Entry)
        ;   Entry = trace{timestamp: Timestamp, type: tool, predicate: Name,
                          args: [ArgsJson], depth: 0, id: Id}
        ),
        append_trace_entry(SessionId, Entry),
        (   session_trace_scope(SessionId, Stack)
        ->  retractall(session_trace_scope(SessionId, _)),
            assertz(session_trace_scope(SessionId, [Id|Stack]))
        ;   assertz(session_trace_scope(SessionId, [Id]))
        )
    ;   true
    ).

%% repl_trace_tool_end(+SessionId, +Id, +ResultJson)
repl_trace_tool_end(SessionId, Id, ResultJson) :-
    (   session_trace_enabled(SessionId, true)
    ->  (   session_trace_scope(SessionId, Stack),
            select(Id, Stack, Rest)
        ->  retractall(session_trace_scope(SessionId, _)),
            (   Rest = [] -> true ; assertz(session_trace_scope(SessionId, Rest)) )
        ;   true
        ),
        get_time(Now),
        Timestamp is round(Now * 1000),
        Entry = trace{timestamp: Timestamp, type: exit, predicate: tool,
                      args: [], result: ResultJson, depth: 0, scope: Id},
        append_trace_entry(SessionId, Entry)
    ;   true
    ).

%% reset_trace_store(+SessionId)
reset_trace_store(SessionId) :-
    retractall(session_trace_entry(SessionId, _, _)),
    retractall(session_trace_count(SessionId, _)),
    retractall(session_trace_scope(SessionId, _)),
    retractall(session_trace_log(SessionId, _)).

%% session_trace_list(+SessionId, -Entries)
session_trace_list(SessionId, Entries) :-
    findall(Entry, session_trace_entry(SessionId, _, Entry), Entries).

%% add_trace_with_result(+SessionId, +Type, +Predicate, +Args, +Result, +Depth)
%% Add a trace entry with a result field
add_trace_with_result(SessionId, Type, Predicate, Args, Result, Depth) :-
    add_trace_entry_result(SessionId, Type, Predicate, Args, some(Result), Depth).

%% goal_trace_parts(+Goal, -Predicate, -Args)
goal_trace_parts(Goal, Predicate, Args) :-
    (   compound(Goal)
    ->  Goal =.. [Predicate|Args]
    ;   Predicate = Goal, Args = []
    ).

trace_goal_call(SessionId, Goal, Depth) :-
    goal_trace_parts(Goal, Predicate, Args),
    add_trace_entry(SessionId, call, Predicate, Args, Depth).

trace_goal_exit(SessionId, Goal, Depth) :-
    goal_trace_parts(Goal, Predicate, Args),
    copy_term(Goal, GoalOut),
    add_trace_with_result(SessionId, exit, Predicate, Args, GoalOut, Depth).

trace_goal_fail(SessionId, Goal, Depth) :-
    goal_trace_parts(Goal, Predicate, Args),
    add_trace_entry(SessionId, fail, Predicate, Args, Depth).

%% repl_trace_clear(+SessionId)
repl_trace_clear(SessionId) :-
    reset_trace_store(SessionId).

%% JSON-safe trace. Terms are rendered as text; arbitrary DML terms/variables
%% are not JSON values.
repl_trace_json(SessionId, Json) :-
    session_trace_list(SessionId, Log),
    maplist(trace_entry_json, Log, Entries),
    atom_json_dict(Json, Entries, []).

trace_entry_json(Trace, Dict) :-
    is_dict(Trace),
    get_dict(timestamp, Trace, Timestamp),
    get_dict(type, Trace, Type),
    get_dict(predicate, Trace, Predicate),
    get_dict(args, Trace, Args),
    get_dict(depth, Trace, Depth),
    term_string(Args, ArgsText),
    Base = _{timestamp: Timestamp, type: Type, predicate: Predicate, depth: Depth, argsText: ArgsText},
    (   get_dict(result, Trace, Result)
    ->  term_string(Result, ResultText),
        put_dict(resultText, Base, ResultText, WithResult)
    ;   WithResult = Base
    ),
    (   get_dict(id, Trace, Id0)
    ->  put_dict(id, WithResult, Id0, WithId)
    ;   WithId = WithResult
    ),
    (   get_dict(scope, Trace, Scope)
    ->  put_dict(scope, WithId, Scope, Dict)
    ;   Dict = WithId
    ).

%% ============================================================
%% Agent Signal Loop - SIMPLIFIED
%% ============================================================
%%
%% With isolated tool execution, the agent signal loop is much simpler.
%% It only needs to wait for agent_done from the host after a task() completes.
%% Tool calls are handled separately via execute_tool_isolated/4.

%% handle_agent_signals(+SessionId, +StateIn, -StateOut)
%% Wait for agent_done signal from host after task() request.
%% State passes through unchanged (tool results don't modify task state).
handle_agent_signals(SessionId, StateIn, StateOut) :-
    get_next_signal(SessionId, Signal),
    handle_signal(SessionId, Signal, StateIn, StateOut).

%% get_next_signal(+SessionId, -Signal)
%% Retrieves the next signal, preferring dynamic predicate over engine_fetch.
get_next_signal(SessionId, Signal) :-
    (   retract(session_pending_signal(SessionId, Signal))
    ->  true
    ;   catch(
            engine_fetch(Signal),
            _FetchError,
            (   retract(session_pending_signal(SessionId, Signal))
            ->  true
            ;   Signal = error_signal(no_signal_available)
            )
        )
    ).

%% handle_signal(+SessionId, +Signal, +StateIn, -StateOut)
handle_signal(_SessionId, agent_done, State, State) :- !.

handle_signal(_SessionId, error_signal(Error), State, State) :-
    !,
    format(atom(ErrMsg), 'Engine fetch error: ~w', [Error]),
    engine_yield(error(ErrMsg)).

handle_signal(SessionId, exec_done, StateIn, StateOut) :-
    % Stale signal - ignore and continue waiting
    !,
    handle_agent_signals(SessionId, StateIn, StateOut).

handle_signal(SessionId, llm_done, StateIn, StateOut) :-
    % Stale signal - ignore and continue waiting
    !,
    handle_agent_signals(SessionId, StateIn, StateOut).

handle_signal(SessionId, _Unknown, StateIn, StateOut) :-
    % Unknown signal - ignore and continue waiting
    !,
    handle_agent_signals(SessionId, StateIn, StateOut).

%% call_tool_inline/6 is DEPRECATED - kept for backwards compatibility only
%% New code should use execute_tool_isolated/4 instead.
%% call_tool_inline(+SessionId, +ToolName, +Args, +StateIn, -StateOut, -Result)
%% Executes a DML-defined tool inline in the current engine.
%% The tool body runs through the meta-interpreter, sharing state.
%% Args is a list of input argument values from the tool call.
%% The tool may have additional output arguments which become unbound variables.
call_tool_inline(SessionId, ToolName, Args, StateIn, StateOut, Result) :-
    % Convert tool name to atom
    atom_string(ToolNameAtom, ToolName),
    % Find the tool clause to determine its actual arity
    % Tools are stored as: SessionId:(tool(Head) :- Body)
    (   clause(SessionId:tool(ToolPattern), Body),
        ToolPattern =.. [ToolNameAtom|PatternArgs]
    ->  % Found the tool - create head args with inputs filled in
        length(PatternArgs, TotalArity),
        length(Args, InputArity),
        % Create the head with input args + unbound output variables
        length(HeadArgs, TotalArity),
        % Fill in the input args
        fill_args(HeadArgs, Args, InputArity),
        ToolHead =.. [ToolNameAtom|HeadArgs],
        % Unify with the pattern to bind variables in Body
        ToolHead = ToolPattern,
        % Execute the tool body through MI
        % Wrap in catch to handle answer() commits - answer() yields and then throws
        mi_lower_cut_body(Body, LoweredBody),
        catch(
            (   mi_call(LoweredBody, StateIn, StateOut)
            ->  % Collect result from result/1 facts or output args
                % Use catch to handle case where result/2 doesn't exist
                (   catch(SessionId:result(ToolNameAtom, R), _, fail)
                ->  Result = R,
                    catch(retract(SessionId:result(ToolNameAtom, R)), _, true)
                ;   % No explicit result - return the last output arg if bound
                    (   TotalArity > InputArity,
                        last(HeadArgs, LastArg),
                        nonvar(LastArg)
                    ->  Result = LastArg
                    ;   Result = true
                    )
                )
            ;   % Tool body failed
                StateOut = StateIn,
                Result = false
            ),
            '$answer_commit',
            % answer() was called - it already yielded the answer text
            % Just set success result and state
            (StateOut = StateIn, Result = answered)
        )
    ;   % No DML body - should not happen if host checked
        StateOut = StateIn,
        format(atom(Result), 'Tool ~w not found', [ToolName])
    ).

%% ============================================================
%% ISOLATED Tool Execution (Engine-based for exec() support)
%% ============================================================
%%
%% Tools run in their own engine to support exec() calls.
%% TypeScript creates the engine, steps it, handles request_exec,
%% and collects the result when the engine finishes.
%% exec() results are posted via the SESSION's exec_result mechanism.

%% Tool engine dynamic predicates
:- dynamic tool_engine/2.        % tool_engine(ToolEngineId, Engine)

%% create_tool_engine(+SessionId, +ToolName, +Args, -ToolEngineId)
%% Creates an engine to execute a DML tool. Returns a unique engine ID.
create_tool_engine(SessionId, ToolName, Args, ToolEngineId) :-
    atom_string(ToolNameAtom, ToolName),
    % Generate unique tool engine ID
    gensym(tool_engine_, ToolEngineId),
    (   clause(SessionId:tool(ToolPattern), Body),
        ToolPattern =.. [ToolNameAtom|PatternArgs]
    ->  length(PatternArgs, TotalArity),
        length(Args, InputArity),
        length(HeadArgs, TotalArity),
        fill_args(HeadArgs, Args, InputArity),
        ToolHead =.. [ToolNameAtom|HeadArgs],
        ToolHead = ToolPattern,
        (session_params(SessionId, Params) -> true ; Params = params{}),
        InitialState = state{memory: [], params: Params, context_stack: [], depth: 0},
        % Create goal that will yield the result
        % A tool body is interpreted (it may call exec/exec-free host code); lower
        % any cut so it commits the body's prefix instead of doing nothing.
        mi_lower_cut_body(Body, LoweredBody),
        Goal = (
            nb_setval(current_session_id, SessionId),
            catch(
                (   mi_call(LoweredBody, InitialState, _FinalState),
                    % A tool that declares an output but leaves it unbound has no
                    % result. `extract_tool_result_simple/4` maps that to `true`, which
                    % is how a `tool(fs_write(Path, Content), …)` (content taken for the
                    % output) reported success while writing nothing.
                    (   TotalArity > InputArity,
                        last(HeadArgs, LastArg),
                        var(LastArg)
                    ->  format(atom(NoResult),
                            'tool ~w returned no result: the last argument of the tool head is its output. To pass another input, give the predicate a result argument (e.g. fs_write(Path, Content, ok)) and declare its types with tool/3.',
                            [ToolNameAtom]),
                        engine_yield(tool_no_result(NoResult))
                    ;   extract_tool_result_simple(TotalArity, InputArity, HeadArgs, ToolResult),
                        engine_yield(tool_finished(ToolResult))
                    )
                ),
                Error,
                (handle_tool_engine_error(Error, ErrResult),
                 engine_yield(tool_finished(ErrResult)))
            )
        ),
        engine_create(_, Goal, Engine),
        assertz(tool_engine(ToolEngineId, Engine))
    ;   % Tool not found - create engine that just yields error
        engine_create(_, engine_yield(tool_finished(error{message: "Tool not found"})), Engine),
        assertz(tool_engine(ToolEngineId, Engine))
    ).

%% handle_tool_engine_error(+Error, -Result)
handle_tool_engine_error('$answer_commit', true) :- !.
%% A tool body that suspends has already handed its continuation to the host; the
%% tool engine stops with it rather than turning it into a tool failure.
handle_tool_engine_error('$suspend_commit', suspended) :- !.
handle_tool_engine_error(Error, error{message: ErrMsg}) :-
    format(atom(ErrMsg), '~w', [Error]).

%% step_tool_engine(+ToolEngineId, -Status, -Content, -Payload)
%% Steps the tool engine, similar to step_engine but for tools.
step_tool_engine(ToolEngineId, Status, Content, Payload) :-
    (   tool_engine(ToolEngineId, Engine)
    ->  catch(
            (   engine_next(Engine, Result)
            ->  process_tool_engine_result(Result, Status, Content, Payload)
            ;   % Engine exhausted without yielding - treat as failure
                Status = finished,
                Content = '',
                Payload = payload{result: false}
            ),
            Error,
            (   format(atom(ErrMsg), 'Tool engine error: ~w', [Error]),
                Status = error,
                Content = ErrMsg,
                Payload = none
            )
        )
    ;   Status = error,
        Content = 'No tool engine found',
        Payload = none
    ).

%% process_tool_engine_result(+Result, -Status, -Content, -Payload)
process_tool_engine_result(tool_finished(ToolResult), finished, '', payload{result: ToolResult}) :- !.
%% A tool whose output argument was never bound: surface it as an error, not a
%% silent success (see create_tool_engine/4).
process_tool_engine_result(tool_no_result(Message), error, Message, none) :- !.
process_tool_engine_result(request_exec(Tool, Args), request_exec, '',
    payload{toolName: Tool, args: Args}) :- !.
process_tool_engine_result(request_sample_token(Prompt, Allowed), request_sample_token, '',
    payload{prompt: Prompt, allowedTokens: Allowed}) :- !.
process_tool_engine_result(request_llm(Messages), request_llm, '',
    payload{messages: Messages}) :- !.
process_tool_engine_result(request_judgment(Payload), request_judgment, '', Payload) :- !.
process_tool_engine_result(request_agent_loop(Desc, Vars, Tools, Memory, ToolScope, ReasoningEffort, RecipeContext, ModelSpec, Mode), request_agent_loop, '',
    payload{taskDescription: Desc, outputVars: Vars, userTools: Tools, memory: Memory, toolScope: ToolScope, reasoningEffort: ReasoningEffort, recipeContext: RecipeContext, modelSpec: ModelSpec, mode: Mode}) :- !.
%% task/N from inside a tool: includes the model spec.
process_tool_engine_result(request_agent_loop(Desc, Vars, Tools, Memory, ToolScope, ReasoningEffort, RecipeContext, ModelSpec), request_agent_loop, '',
    payload{taskDescription: Desc, outputVars: Vars, userTools: Tools, memory: Memory, toolScope: ToolScope, reasoningEffort: ReasoningEffort, recipeContext: RecipeContext, modelSpec: ModelSpec}) :- !.
%% prompt/N from inside a tool: no tools and no memory, but carries the model spec.
process_tool_engine_result(request_agent_loop(Desc, Vars, Tools, Memory, ToolScope, ModelSpec), request_agent_loop, '',
    payload{taskDescription: Desc, outputVars: Vars, userTools: Tools, memory: Memory, toolScope: ToolScope, reasoningEffort: none, recipeContext: "", modelSpec: ModelSpec}) :- !.
process_tool_engine_result(request_agent_loop(Desc, Vars, Tools, Memory, ToolScope, ReasoningEffort, RecipeContext), request_agent_loop, '',
    payload{taskDescription: Desc, outputVars: Vars, userTools: Tools, memory: Memory, toolScope: ToolScope, reasoningEffort: ReasoningEffort, recipeContext: RecipeContext}) :- !.
%% Legacy 5-arg format (no reasoning/recipe)
process_tool_engine_result(request_agent_loop(Desc, Vars, Tools, Memory, ToolScope), request_agent_loop, '',
    payload{taskDescription: Desc, outputVars: Vars, userTools: Tools, memory: Memory, toolScope: ToolScope, reasoningEffort: none, recipeContext: ""}) :- !.
%% Legacy 4-arg format (no tool scope)
process_tool_engine_result(request_agent_loop(Desc, Vars, Tools, Memory), request_agent_loop, '',
    payload{taskDescription: Desc, outputVars: Vars, userTools: Tools, memory: Memory, toolScope: none, reasoningEffort: none, recipeContext: ""}) :- !.
%% Process primitives (self/send/receive/spawn/...) reached inside a DML tool
%% are yielded to the host exactly as in the main engine.
process_tool_engine_result(request_proc(Request), request_proc, '', Payload) :-
    proc_request_payload(Request, Payload).
%% Form primitives reached inside a DML tool (docs/DML_FORMS.md).
process_tool_engine_result(wait_next(Accept), wait_next, '', payload{accept: Accept}) :- !.
process_tool_engine_result(request_form(Op, Spec), request_form, '', payload{op: Op, spec: Spec}) :- !.
process_tool_engine_result(request_form(update, FormId, Patch), request_form, '',
    payload{op: update, formId: FormId, patch: Patch}) :- !.
process_tool_engine_result(request_form(errors, FormId, Issues), request_form, '',
    payload{op: errors, formId: FormId, issues: Issues}) :- !.
process_tool_engine_result(request_form(close, FormId), request_form, '',
    payload{op: close, formId: FormId}) :- !.
process_tool_engine_result(wait_form(FormId, Since, Timeout), wait_form, '',
    payload{formId: FormId, since: Since, timeout: Timeout}) :- !.
process_tool_engine_result(output(Text), output, Text, none) :- !.
process_tool_engine_result(log(Text), log, Text, none) :- !.
process_tool_engine_result(Other, error, Msg, none) :-
    format(atom(Msg), 'Unknown tool engine result: ~w', [Other]).

%% destroy_tool_engine(+ToolEngineId)
destroy_tool_engine(ToolEngineId) :-
    (   tool_engine(ToolEngineId, Engine)
    ->  catch(engine_destroy(Engine), _, true)
    ;   true
    ),
    retractall(tool_engine(ToolEngineId, _)).

%% post_tool_agent_result(+SessionId, +ToolEngineId, +Success, +Variables, +Messages)
%% Legacy form without a full memory replacement snapshot.
post_tool_agent_result(SessionId, ToolEngineId, Success, Variables, Messages) :-
    post_tool_agent_result(SessionId, ToolEngineId, Success, Variables, Messages, none).

%% post_tool_agent_result(+SessionId, +ToolEngineId, +Success, +Variables, +Messages, +FullMemory)
%% Posts the result of a nested agent loop back to the tool engine.
%% Also stores in session_agent_result so the meta-interpreter can retrieve it.
:- dynamic tool_engine_agent_result/2.  % tool_engine_agent_result(ToolEngineId, Result)

post_tool_agent_result(SessionId, ToolEngineId, Success, Variables, Messages, FullMemory) :-
    Result = result{success: Success, variables: Variables, messages: Messages, full_memory: FullMemory},
    % Store in tool_engine_agent_result (for future use)
    retractall(tool_engine_agent_result(ToolEngineId, _)),
    assertz(tool_engine_agent_result(ToolEngineId, Result)),
    % Also store in session_agent_result so task() in the meta-interpreter can read it
    retractall(session_agent_result(SessionId, _)),
    assertz(session_agent_result(SessionId, Result)),
    % Signal the tool engine that agent result is ready
    (   tool_engine(ToolEngineId, Engine)
    ->  catch(engine_post(Engine, agent_done), _, true)
    ;   true
    ).

%% Helper predicates (shared with old isolated execution)

%% extract_tool_result_simple(+TotalArity, +InputArity, +HeadArgs, -Result)
extract_tool_result_simple(TotalArity, InputArity, HeadArgs, Result) :-
    (   TotalArity > InputArity,
        last(HeadArgs, LastArg),
        nonvar(LastArg)
    ->  Result = LastArg
    ;   Result = true
    ).

%% fill_args(+HeadArgs, +InputArgs, +Count)
%% Fill the first Count elements of HeadArgs with InputArgs
fill_args(_, [], 0) :- !.
fill_args([H|T], [A|As], N) :-
    N > 0,
    H = A,
    N1 is N - 1,
    fill_args(T, As, N1).

%% bind_tool_params(+ParamsList, +ArgsDict)
%% Binds tool parameters from the arguments dictionary
bind_tool_params([], _) :- !.
bind_tool_params([Param|Rest], Args) :-
    (   atom(Param)
    ->  ParamName = Param, ParamVar = Param
    ;   Param = (ParamName = ParamVar)
    ),
    (   get_dict(ParamName, Args, Value)
    ->  ParamVar = Value
    ;   true  % Leave unbound if not provided
    ),
    bind_tool_params(Rest, Args).

%% ============================================================
%% Task Handling
%% ============================================================

%% collect_user_tools(+SessionId, -ToolSchemas)
collect_user_tools(SessionId, ToolSchemas) :-
    findall(
        tool_info{name: Name, schema: Schema, source: Source},
        (
            session_user_tool_schema(SessionId, Name, Schema),
            (SessionId:tool_source(Name, Source) -> true ; Source = "")
        ),
        ToolSchemas
    ).

%% mi_call(task(Desc), +StateIn, -StateOut)
mi_call(task(Desc), StateIn, StateOut) :-
    !,
    consume_gas(StateIn, State0),
    get_params(State0, Params),
    interpolate_desc(Desc, Params, InterpDesc),
    get_session_id(SessionId),
    get_depth(StateIn, Depth),
    add_trace_entry(SessionId, call, task, [InterpDesc], Depth),
    add_trace_entry(SessionId, llm_call, task, [InterpDesc], Depth),
    collect_user_tools(SessionId, UserTools),
    get_memory(StateIn, Memory),
    get_tool_scope(StateIn, ToolScope),
    get_reasoning_effort(StateIn, ReasoningEffort),
    get_recipe_context(StateIn, RecipeContext),
    get_model_spec(StateIn, ModelSpec),
    % Yield request with current memory and tool scope
    engine_yield(request_agent_loop(InterpDesc, [], UserTools, Memory, ToolScope, ReasoningEffort, RecipeContext, ModelSpec)),
    % Handle signals (tool calls) until agent_done
    handle_agent_signals(SessionId, StateIn, StateAfterAgent),
    session_agent_result(SessionId, Result),
    retract(session_agent_result(SessionId, _)),
    % Check success and warn on failure
    (   Result.success == true
    ->  true
    ;   (   get_dict(error, Result, ErrorMsg), ErrorMsg \= ""
        ->  format(atom(WarnMsg), 'Warning: task/1 failed: ~w', [ErrorMsg])
        ;   format(atom(WarnMsg), 'Warning: task/1 failed (success=false)', [])
        ),
        add_trace_entry(SessionId, fail, task, [InterpDesc], Depth),
        engine_yield(output(WarnMsg)),
        fail
    ),
    % Use full memory from agent loop result when available
    (   get_dict(full_memory, Result, FullMemory), is_list(FullMemory)
    ->  set_memory(StateAfterAgent, FullMemory, StateOut),
        add_trace_entry(SessionId, exit, task, [InterpDesc], Depth)
    ;   get_dict(messages, Result, Messages), Messages \= []
    ->  % Preserve system messages from current memory (agent only returns user/assistant)
        get_memory(StateAfterAgent, OldMemory),
        include(is_system_memory_message, OldMemory, SystemMessages),
        append(SystemMessages, Messages, NewMemory),
        set_memory(StateAfterAgent, NewMemory, StateOut),
        % Add exit trace for task/1
        add_trace_entry(SessionId, exit, task, [InterpDesc], Depth)
    ;   % Fallback: just add task description and response (old behavior)
        add_memory(StateAfterAgent, user, InterpDesc, State1),
        (   get_dict(response, Result, Response), Response \= ""
        ->  add_trace_with_result(SessionId, exit, task, [InterpDesc], Response, Depth),
            add_memory(State1, assistant, Response, StateOut)
        ;   add_trace_entry(SessionId, exit, task, [InterpDesc], Depth),
            StateOut = State1
        )
    ).

%% mi_call(task_named(Desc, Vars, VarNames), +StateIn, -StateOut)
%% New unified handler for task/N with embedded variable names
mi_call(task_named(Desc, Vars, VarNames), StateIn, StateOut) :-
    !,
    consume_gas(StateIn, State1),
    mi_call_task_n(Desc, Vars, VarNames, State1, StateOut).

%% ============================================================
%% Prompt Handling - Fresh LLM call without existing memory
%% ============================================================

%% mi_call(sample_token(Desc, Token), +StateIn, -StateOut)
%% Ask the host runtime for exactly one token via the provider.
mi_call(sample_token(Desc, Token), StateIn, StateOut) :-
    !,
    mi_call_sample_token(Desc, none, Token, StateIn, StateOut).

%% mi_call(sample_token(Desc, Allowed, Token), +StateIn, -StateOut)
%% Same as sample_token/2, but provides an allowed token list to runtime.
mi_call(sample_token(Desc, Allowed, Token), StateIn, StateOut) :-
    !,
    mi_call_sample_token(Desc, Allowed, Token, StateIn, StateOut).

%% mi_call(prompt(Desc), +StateIn, -StateOut)
%% Simple LLM call with empty memory and NO tools (pure text completion)
mi_call(prompt(Desc), StateIn, StateOut) :-
    !,
    get_params(StateIn, Params),
    interpolate_desc(Desc, Params, InterpDesc),
    get_session_id(SessionId),
    get_depth(StateIn, Depth),
    add_trace_entry(SessionId, call, prompt, [InterpDesc], Depth),
    add_trace_entry(SessionId, llm_call, prompt, [InterpDesc], Depth),
    % prompt/N is a simple LLM call - no tools, no tool scope
    get_model_spec(StateIn, ModelSpec),
    engine_yield(request_agent_loop(InterpDesc, [], [], [], none, ModelSpec)),
    % Wait for agent_done (no tool calls expected since no tools provided)
    handle_agent_signals(SessionId, StateIn, StateOut),
    session_agent_result(SessionId, Result),
    retract(session_agent_result(SessionId, _)),
    % Check success and warn on failure
    (   Result.success == true
    ->  add_trace_entry(SessionId, exit, prompt, [InterpDesc], Depth)
    ;   (   get_dict(error, Result, ErrorMsg), ErrorMsg \= ""
        ->  format(atom(WarnMsg), 'Warning: prompt/1 failed: ~w', [ErrorMsg])
        ;   format(atom(WarnMsg), 'Warning: prompt/1 failed (success=false)', [])
        ),
        add_trace_entry(SessionId, fail, prompt, [InterpDesc], Depth),
        engine_yield(output(WarnMsg)),
        fail
    ).
    % Don't modify memory - but state may have changed from tool calls

%% mi_call(prompt_named(Desc, Vars, VarNames), +StateIn, -StateOut)
%% New unified handler for prompt/N with embedded variable names
mi_call(prompt_named(Desc, Vars, VarNames), StateIn, StateOut) :-
    !,
    consume_gas(StateIn, State1),
    mi_call_prompt_n(Desc, Vars, VarNames, State1, StateOut).

%% ============================================================
%% Conversation (docs/DML_CONVERSATION.md)
%% ============================================================

%% mi_call(input(-Message), +StateIn, -StateOut)
%% Wait for the person's next message. No prompt: the embedding UI is a chat
%% interface and is already asking. This is `next/1` restricted to the person —
%% a worker's message that arrives first stays queued for `next/1`. FAILS when
%% there is nobody to talk to, which is what ends
%% `loop :- input(A), chat(A).`
mi_call(input(Message), StateIn, StateIn) :-
    !,
    get_session_id(SessionId),
    get_depth(StateIn, Depth),
    wait_next_item(SessionId, user, Item),
    (   Item = user(Message)
    ->  add_trace_with_result(SessionId, exit, input, [""], Message, Depth)
    ;   fail
    ).

%% mi_call(next(-Item), +StateIn, -StateOut)
%% The next item from the conversation inbox: `user(Text)` from the person, or a
%% message a worker sent to this session. Fails when nothing is left, so
%% `loop :- next(Item), handle(Item), loop.` ends cleanly.
mi_call(next(Item), StateIn, StateIn) :-
    !,
    get_session_id(SessionId),
    wait_next_item(SessionId, any, Item),
    Item \== closed.

%% wait_next_item(+SessionId, +Accept, -Item)
%% One host round trip: the runner owns the inbox (it is the only place that can
%% see both the person and the mailbox), and answers with the next item.
wait_next_item(SessionId, Accept, Item) :-
    engine_yield(wait_next(Accept)),
    get_next_signal(SessionId, _),
    session_next_result(SessionId, Item),
    retractall(session_next_result(SessionId, _)).

%% mi_call(chat(+Message), +StateIn, -StateOut) / chat(+Message, -Reply)
%%
%% One conversational turn: `Message` is the person's message, the agent loop runs
%% with the harness's tools, and the turn ends when the model stops calling tools.
%% No `finish`, no `set_result` and no nudging — the reply *is* the answer
%% (agent.ts `conversational`). Memory carries the conversation forward, so
%% `loop :- input(A), chat(A).` is a conversation in one run.
mi_call(chat(Message), StateIn, StateOut) :-
    !,
    mi_call(chat(Message, _Reply), StateIn, StateOut).

mi_call(chat(Message, Reply), StateIn, StateOut) :-
    !,
    consume_gas(StateIn, State0),
    get_params(State0, Params),
    interpolate_desc(Message, Params, InterpMessage),
    get_session_id(SessionId),
    get_depth(StateIn, Depth),
    add_trace_entry(SessionId, call, chat, [InterpMessage], Depth),
    add_trace_entry(SessionId, llm_call, chat, [InterpMessage], Depth),
    collect_user_tools(SessionId, UserTools),
    % The message is NOT added to memory here: the loop appends it as the turn's
    % user message, and returns the whole conversation as `full_memory`.
    get_memory(State0, Memory0),
    get_tool_scope(State0, ToolScope),
    get_reasoning_effort(State0, ReasoningEffort),
    get_recipe_context(State0, RecipeContext),
    get_model_spec(State0, ModelSpec),
    engine_yield(request_agent_loop(InterpMessage, [], UserTools, Memory0, ToolScope,
                                   ReasoningEffort, RecipeContext, ModelSpec, chat)),
    handle_agent_signals(SessionId, State0, StateAfterAgent),
    session_agent_result(SessionId, Result),
    retract(session_agent_result(SessionId, _)),
    % A conversation must survive a failed turn: say so, leave the memory as it
    % was (the failed turn is not part of the conversation), and let the person
    % type again. Failing here would end `loop :- input(A), chat(A), loop.` and
    % drop them out of the chat.
    (   get_dict(success, Result, true)
    ->  (   get_dict(full_memory, Result, FullMemory), is_list(FullMemory)
        ->  set_memory(StateAfterAgent, FullMemory, StateOut)
        ;   set_memory(StateAfterAgent, Memory0, StateOut)
        ),
        last_assistant_message(Result, Reply),
        add_trace_with_result(SessionId, exit, chat, [InterpMessage], Reply, Depth)
    ;   (   get_dict(error, Result, ErrorMsg), ErrorMsg \= ""
        ->  format(string(WarnMsg),
                   'The model call failed (~w). Your message was not answered — try again.', [ErrorMsg])
        ;   WarnMsg = 'The model call failed. Your message was not answered — try again.'
        ),
        engine_yield(output(WarnMsg)),
        Reply = "",
        set_memory(StateAfterAgent, Memory0, StateOut),
        add_trace_entry(SessionId, fail, chat, [InterpMessage], Depth)
    ).

%% last_assistant_message(+AgentResult, -Text)
%% The reply is also streamed to the UI; this binds it for a harness that wants it.
last_assistant_message(Result, Text) :-
    (   get_dict(full_memory, Result, Messages), is_list(Messages)
    ->  true
    ;   Messages = []
    ),
    findall(Content, member(message{role: assistant, content: Content}, Messages), Texts),
    (   last(Texts, Text)
    ->  true
    ;   Text = ""
    ).

%% mi_call_prompt_n(+Desc, +Vars, +VarNames, +StateIn, -StateOut)
%% Simple LLM call with empty memory and NO tools (pure text completion with variable binding)
mi_call_prompt_n(Desc, Vars, VarNames, StateIn, StateOut) :-
    !,  % Cut to make this predicate deterministic - no backtracking once started
    get_params(StateIn, Params),
    interpolate_desc(Desc, Params, InterpDesc),
    get_session_id(SessionId),
    get_depth(StateIn, Depth),
    add_trace_entry(SessionId, llm_call, prompt, [InterpDesc], Depth),
    % prompt/N is a simple LLM call - no tools, no tool scope
    get_model_spec(StateIn, ModelSpec),
    resolve_schema_fields(SessionId, VarNames, ResolvedVarNames),
    engine_yield(request_agent_loop(InterpDesc, ResolvedVarNames, [], [], none, ModelSpec)),
    % Wait for agent_done (no tool calls expected since no tools provided)
    handle_agent_signals(SessionId, StateIn, StateOut),
    session_agent_result(SessionId, Result),
    retract(session_agent_result(SessionId, _)),
    % Check success and warn on failure
    (   Result.success == true
    ->  add_trace_entry(SessionId, exit, prompt, [InterpDesc], Depth)
    ;   length(VarNames, Arity),
        ActualArity is Arity + 1,
        (   get_dict(error, Result, ErrorMsg), ErrorMsg \= ""
        ->  format(atom(WarnMsg), 'Warning: prompt/~w failed: ~w', [ActualArity, ErrorMsg])
        ;   format(atom(WarnMsg), 'Warning: prompt/~w failed (success=false)', [ActualArity])
        ),
        add_trace_entry(SessionId, fail, prompt, [InterpDesc], Depth),
        engine_yield(output(WarnMsg)),
        fail
    ),
    bind_task_variables(SessionId, Result.variables, VarNames, Vars).
    % Don't modify memory - but state may have changed from tool calls

mi_call_sample_token(Desc, Allowed, Token, StateIn, StateOut) :-
    get_params(StateIn, Params),
    interpolate_desc(Desc, Params, InterpDesc),
    get_session_id(SessionId),
    get_depth(StateIn, Depth),
    add_trace_entry(SessionId, llm_call, sample_token, [InterpDesc, Allowed], Depth),
    get_model_spec(StateIn, ModelSpec),
    engine_yield(request_sample_token(InterpDesc, Allowed, ModelSpec)),
    wait_sample_token_signal(SessionId),
    (   session_sample_token_result(SessionId, Result)
    ->  retract(session_sample_token_result(SessionId, _)),
        (   Result.status == success
        ->  Token = Result.token,
            add_trace_with_result(SessionId, exit, sample_token, [InterpDesc, Allowed], Token, Depth),
            StateOut = StateIn
        ;   (   get_dict(token, Result, ErrorMsg), ErrorMsg \= ""
            ->  format(atom(WarnMsg), 'Warning: sample_token failed: ~w', [ErrorMsg])
            ;   format(atom(WarnMsg), 'Warning: sample_token failed (status=~w)', [Result.status])
            ),
            add_trace_entry(SessionId, fail, sample_token, [InterpDesc, Allowed], Depth),
            engine_yield(output(WarnMsg)),
            fail
        )
    ;   add_trace_entry(SessionId, fail, sample_token, [InterpDesc, Allowed], Depth),
        engine_yield(output('Warning: sample_token failed (no result returned)')),
        fail
    ).

wait_sample_token_signal(SessionId) :-
    get_next_signal(SessionId, Signal),
    (   Signal == sample_token_done
    ->  true
    ;   Signal = error_signal(_)
    ->  true
    ;   wait_sample_token_signal(SessionId)
    ).

%% ============================================================
%% Semantic Judgment Predicates
%% ============================================================
%% judge/2 asks one batch of typed questions about an explicit state and binds
%% the answers into output variables carried by the spec terms. The one-off
%% predicates are sugar over the same request.
%%
%%   judge(Message, [
%%       choose("Which team?", [billing, orders, account]) - Team,
%%       rate("How frustrated?", [calm, frustrated, angry]) - Frustration,
%%       verify("Does it ask for a refund?") - Refund
%%   ]).
%%
%% Backends (llm, jev, mock) are selected with with_judgment/2, the workspace
%% configuration, or a per-run override. require_judgment/2 gates a goal on a
%% backend capability such as calibrated.

mi_call(judge(State, Specs), StateIn, StateOut) :-
    !,
    mi_call_judgment(State, Specs, StateIn, StateOut).

mi_call(choose(State, Question, Options, Choice), StateIn, StateOut) :-
    !,
    mi_call_judgment(State, [choose(Question, Options) - Choice], StateIn, StateOut).

mi_call(rate(State, Question, Levels, Level), StateIn, StateOut) :-
    !,
    mi_call_judgment(State, [rate(Question, Levels) - Level], StateIn, StateOut).

mi_call(verify(State, Question, Truth), StateIn, StateOut) :-
    !,
    mi_call_judgment(State, [verify(Question) - Truth], StateIn, StateOut).

mi_call(probability(State, Question, Probability), StateIn, StateOut) :-
    !,
    mi_call_judgment(State, [probability(Question) - Probability], StateIn, StateOut).

mi_call(holds(State, Question), StateIn, StateOut) :-
    !,
    mi_call_judgment(State, [verify(Question) - Truth], StateIn, StateOut),
    (   Truth == yes
    ->  true
    ;   fail
    ).

mi_call(holds(State, Question, Threshold), StateIn, StateOut) :-
    !,
    mi_call_judgment(State, [probability(Question) - Probability], StateIn, StateOut),
    (   number(Probability), Probability >= Threshold
    ->  true
    ;   fail
    ).

mi_call(with_judgment(Backend, Goal), StateIn, StateOut) :-
    !,
    set_judge_backend(StateIn, Backend, ScopedState),
    mi_call(Goal, ScopedState, StateWithScope),
    clear_judge_backend(StateWithScope, StateOut).

mi_call(require_judgment(Capability, Goal), StateIn, StateOut) :-
    !,
    push_required_judgment(StateIn, Capability, ScopedState),
    mi_call(Goal, ScopedState, StateWithScope),
    pop_required_judgment(StateWithScope, StateOut).

%% mi_call_judgment(+State, +Specs, +StateIn, -StateOut)
mi_call_judgment(State, Specs, StateIn, StateOut) :-
    consume_gas(StateIn, State1),
    get_session_id(SessionId),
    get_depth(State1, Depth),
    split_specs(Specs, Questions, Outputs),
    length(Questions, Count),
    add_trace_entry(SessionId, llm_call, judgment, [Count], Depth),
    get_judge_backend(State1, Backend),
    get_required_judgments(State1, Requires),
    get_model_spec(State1, ModelSpec),
    engine_yield(request_judgment(payload{
        state: State,
        questions: Questions,
        backend: Backend,
        requires: Requires,
        modelSpec: ModelSpec
    })),
    wait_judgment_signal(SessionId),
    (   session_judgment_result(SessionId, Result)
    ->  retract(session_judgment_result(SessionId, _)),
        (   Result.status == success
        ->  add_trace_with_result(SessionId, exit, judgment, [Count], Result.values, Depth),
            bind_judgment_outputs(Outputs, Result.values),
            StateOut = State1
        ;   (   get_dict(error, Result, ErrorMsg), ErrorMsg \= ""
            ->  format(atom(WarnMsg), 'Warning: judgment failed: ~w', [ErrorMsg])
            ;   format(atom(WarnMsg), 'Warning: judgment failed (status=~w)', [Result.status])
            ),
            add_trace_entry(SessionId, fail, judgment, [Count], Depth),
            engine_yield(output(WarnMsg)),
            fail
        )
    ;   add_trace_entry(SessionId, fail, judgment, [Count], Depth),
        engine_yield(output('Warning: judgment failed (no result returned)')),
        fail
    ).

wait_judgment_signal(SessionId) :-
    get_next_signal(SessionId, Signal),
    (   Signal == judgment_done
    ->  true
    ;   Signal = error_signal(_)
    ->  true
    ;   wait_judgment_signal(SessionId)
    ).

%% split_specs(+Specs, -Questions, -Outputs)
%% Each spec is `Question - Output`. Outputs are bound after the batch.
split_specs([], [], []).
split_specs([Spec-Output|Rest], [Question|Questions], [Output|Outputs]) :-
    spec_question(Spec, Question),
    split_specs(Rest, Questions, Outputs).

spec_question(choose(Instruction, Options),
    question{kind: choose, instruction: Instruction, options: Options}).
spec_question(rate(Instruction, Levels),
    question{kind: rate, instruction: Instruction, levels: Levels}).
spec_question(verify(Instruction),
    question{kind: verify, instruction: Instruction}).
spec_question(verify(Instruction, Criteria),
    question{kind: verify, instruction: Instruction, criteria: Criteria}).
spec_question(probability(Instruction),
    question{kind: probability, instruction: Instruction}).

bind_judgment_outputs([], []).
bind_judgment_outputs([Output|Outputs], [Value|Values]) :-
    Output = Value,
    bind_judgment_outputs(Outputs, Values).

%% get_judge_backend(+State, -Backend)
get_judge_backend(State, Backend) :-
    (   get_dict(judge_backend, State, Scoped)
    ->  Backend = Scoped
    ;   Backend = default
    ).

set_judge_backend(StateIn, Backend, StateOut) :-
    StateOut = StateIn.put(judge_backend, Backend).

clear_judge_backend(StateIn, StateOut) :-
    (   get_dict(judge_backend, StateIn, _)
    ->  del_dict(judge_backend, StateIn, _, StateOut)
    ;   StateOut = StateIn
    ).

get_required_judgments(State, Requires) :-
    (   get_dict(judgment_requires, State, Requires)
    ->  true
    ;   Requires = []
    ).

push_required_judgment(StateIn, Capability, StateOut) :-
    get_required_judgments(StateIn, Existing),
    (   member(Capability, Existing)
    ->  StateOut = StateIn
    ;   append(Existing, [Capability], Updated),
        StateOut = StateIn.put(judgment_requires, Updated)
    ).

pop_required_judgment(StateIn, StateOut) :-
    (   get_dict(judgment_requires, StateIn, _)
    ->  del_dict(judgment_requires, StateIn, _, StateOut)
    ;   StateOut = StateIn
    ).

mi_call(llm(Messages, Reply), StateIn, StateOut) :-
    !,
    consume_gas(StateIn, State1),
    mi_call_llm(Messages, Reply, State1, StateOut).

mi_call_llm(Messages, Reply, StateIn, StateOut) :-
    get_session_id(SessionId),
    get_depth(StateIn, Depth),
    add_trace_entry(SessionId, llm_call, llm, [Messages], Depth),
    get_model_spec(StateIn, ModelSpec),
    engine_yield(request_llm(Messages, ModelSpec)),
    wait_llm_signal(SessionId),
    (   session_llm_result(SessionId, Result)
    ->  retract(session_llm_result(SessionId, _)),
        (   Result.status == success
        ->  Reply = Result.text,
            add_trace_with_result(SessionId, exit, llm, [Messages], Reply, Depth),
            StateOut = StateIn
        ;   (   get_dict(text, Result, ErrorMsg), ErrorMsg \= ""
            ->  format(atom(WarnMsg), 'Warning: llm/2 failed: ~w', [ErrorMsg])
            ;   format(atom(WarnMsg), 'Warning: llm/2 failed (status=~w)', [Result.status])
            ),
            add_trace_entry(SessionId, fail, llm, [Messages], Depth),
            engine_yield(output(WarnMsg)),
            fail
        )
    ;   add_trace_entry(SessionId, fail, llm, [Messages], Depth),
        engine_yield(output('Warning: llm/2 failed (no result returned)')),
        fail
    ).

wait_llm_signal(SessionId) :-
    get_next_signal(SessionId, Signal),
    (   Signal == llm_done
    ->  true
    ;   Signal = error_signal(_)
    ->  true
    ;   wait_llm_signal(SessionId)
    ).

%% mi_call_task_n(+Desc, +Vars, +VarNames, +StateIn, -StateOut)
mi_call_task_n(Desc, Vars, VarNames, StateIn, StateOut) :-
    !,  % Cut to make this predicate deterministic - no backtracking once started
    get_params(StateIn, Params),
    interpolate_desc(Desc, Params, InterpDesc),
    get_session_id(SessionId),
    get_depth(StateIn, Depth),
    add_trace_entry(SessionId, call, task, [InterpDesc], Depth),
    add_trace_entry(SessionId, llm_call, task, [InterpDesc], Depth),
    collect_user_tools(SessionId, UserTools),
    get_memory(StateIn, Memory),
    get_tool_scope(StateIn, ToolScope),
    get_reasoning_effort(StateIn, ReasoningEffort),
    get_recipe_context(StateIn, RecipeContext),
    get_model_spec(StateIn, ModelSpec),
    resolve_schema_fields(SessionId, VarNames, ResolvedVarNames),
    engine_yield(request_agent_loop(InterpDesc, ResolvedVarNames, UserTools, Memory, ToolScope, ReasoningEffort, RecipeContext, ModelSpec)),
    % Handle signals (tool calls) until agent_done
    handle_agent_signals(SessionId, StateIn, StateAfterAgent),
    session_agent_result(SessionId, Result),
    retract(session_agent_result(SessionId, _)),
    % Check success and warn on failure
    (   Result.success == true
    ->  true
    ;   length(VarNames, Arity),
        ActualArity is Arity + 1,
        (   get_dict(error, Result, ErrorMsg), ErrorMsg \= ""
        ->  format(atom(WarnMsg), 'Warning: task/~w failed: ~w', [ActualArity, ErrorMsg])
        ;   format(atom(WarnMsg), 'Warning: task/~w failed (success=false)', [ActualArity])
        ),
        add_trace_entry(SessionId, fail, task, [InterpDesc], Depth),
        engine_yield(output(WarnMsg)),
        fail
    ),
    bind_task_variables(SessionId, Result.variables, VarNames, Vars),
    % Use full memory from agent loop result when available
    (   get_dict(full_memory, Result, FullMemory), is_list(FullMemory)
    ->  set_memory(StateAfterAgent, FullMemory, StateOut),
        % Add exit trace for task_n
        add_trace_entry(SessionId, exit, task, [InterpDesc], Depth)
    ;   get_dict(messages, Result, Messages), Messages \= []
    ->  % Preserve system messages from current memory (agent only returns user/assistant)
        get_memory(StateAfterAgent, OldMemory),
        include(is_system_memory_message, OldMemory, SystemMessages),
        append(SystemMessages, Messages, NewMemory),
        set_memory(StateAfterAgent, NewMemory, StateOut),
        % Add exit trace for task_n
        add_trace_entry(SessionId, exit, task, [InterpDesc], Depth)
    ;   % Fallback: just add task description and response (old behavior)
        add_memory(StateAfterAgent, user, InterpDesc, State1),
        (   get_dict(response, Result, Response), Response \= ""
        ->  add_memory(State1, assistant, Response, StateOut)
        ;   StateOut = State1
        )
    ).

%% ---------------------------------------------------------------
%% Output schemas: schema(Name, [field(Field, Type, Option), ...])
%%
%% `list(object(B))` says "a list of dicts" but not what is in them, so every
%% harness re-derives defaults and tolerates missing fields by hand. A schema
%% declares the shape once, and `schema_fill/3` makes the value match it: absent
%% fields with a default are filled, unknown fields are kept (so a model mistake
%% stays visible rather than disappearing), and a `required` field that is absent
%% or a field of the wrong type **fails the step** rather than yielding an empty
%% result.
%%
%%   schema(author, [
%%       field(name,        string, required),
%%       field(affiliation, string, default("not stated")),
%%       field(email,       string, default(""))
%%   ]).
%%
%%   task("From the front matter extract every author: {Text}",
%%        list(schema(author, Authors))).
%% schema_fill(+Fields, +Value, -Filled): the pure part (primitive field types),
%% so it is testable and usable without a session. The session predicate
%% schema_fill/3 looks the fields up from `schema/2`.
schema_fill_fields(Fields, Value, Filled) :-
    schema_fill_fields(none, Fields, Value, Filled).

%% schema_fill_fields(+SessionOrNone, +Fields, +Value, -Filled)
%%
%% Field types: a primitive (`string`, `integer`, `number`, `boolean`, `object`,
%% `array`), `list(Type)`, or `schema(Name)` / `schema(Name, _)` for a nested
%% object. Nested schemas are filled and validated recursively; before this,
%% `list(schema(part, _))` was an unknown type and every value was rejected —
%% including `[]`.
schema_fill_fields(Session, Fields, Value, Filled) :-
    is_dict(Value),
    (   member(field(Field, _Type, required), Fields),
        \+ dict_field(Value, Field, _),
        !,
        format(atom(Msg), 'schema: required field "~w" is missing', [Field]),
        throw(error(schema_error(Msg), schema_fill/3))
    ;   true
    ),
    (   member(field(Field, Type, _), Fields),
        dict_field(Value, Field, Found),
        \+ schema_value_ok(Session, Type, Found),
        !,
        format(atom(Msg), 'schema: field "~w" is not ~w (~w)', [Field, Type, Found]),
        throw(error(schema_error(Msg), schema_fill/3))
    ;   true
    ),
    dict_pairs(Value, _, Pairs),
    findall(Key-NewValue,
        (   member(Key-Old, Pairs),
            (   member(field(Key, Type, Option), Fields)
            ->  (   Option = default(Default), Old == "" -> Base = Default ; Base = Old ),
                schema_fill_value(Session, Type, Base, NewValue)
            ;   NewValue = Old          % undeclared: kept, so it stays visible
            )
        ),
        Updated),
    findall(Field-Default,
        (   member(field(Field, _, default(Default)), Fields),
            \+ dict_field(Value, Field, _)
        ),
        Missing),
    append(Updated, Missing, All),
    dict_pairs(Filled, _, All).

%% schema_fill_value(+SessionOrNone, +Type, +Value, -Filled)
schema_fill_value(Session, list(Inner), Value, Filled) :-
    !,
    (   is_list(Value)
    ->  maplist(schema_fill_value(Session, Inner), Value, Filled)
    ;   Filled = Value
    ).
schema_fill_value(Session, schema(Name), Value, Filled) :-
    !,
    schema_fill_nested(Session, Name, Value, Filled).
schema_fill_value(Session, schema(Name, _), Value, Filled) :-
    !,
    schema_fill_nested(Session, Name, Value, Filled).
schema_fill_value(_, _, Value, Value).

schema_fill_nested(none, _, Value, Value) :- !.
schema_fill_nested(Session, Name, Value, Filled) :-
    (   is_dict(Value)
    ->  schema_fields_of(Session, Name, Fields),
        schema_fill_fields(Session, Fields, Value, Filled)
    ;   Filled = Value
    ).

%% A declared type accepts its own shape; anything coarser (a number for a string
%% field, for instance) fails, because silently coercing hides the model's error.
schema_value_ok(_, string, V) :- ( string(V) ; atom(V) ), !.
schema_value_ok(_, integer, V) :- integer(V), !.
schema_value_ok(_, number, V) :- number(V), !.
schema_value_ok(_, boolean, V) :- ( V == true ; V == false ; V == yes ; V == no ), !.
schema_value_ok(_, object, V) :- is_dict(V), !.
schema_value_ok(_, array, V) :- is_list(V), !.
schema_value_ok(Session, list(Inner), V) :-
    !,
    is_list(V),
    maplist(schema_value_ok(Session, Inner), V).
schema_value_ok(Session, schema(Name), V) :-
    !,
    schema_value_ok_nested(Session, Name, V).
schema_value_ok(Session, schema(Name, _), V) :-
    !,
    schema_value_ok_nested(Session, Name, V).
schema_value_ok(none, list(_), V) :- is_list(V), !.
schema_value_ok(none, schema(_), V) :- is_dict(V), !.
schema_value_ok(none, schema(_, _), V) :- is_dict(V), !.
schema_value_ok(_, _, _) :- fail.

schema_value_ok_nested(none, _, V) :- is_dict(V), !.
schema_value_ok_nested(Session, Name, V) :-
    is_dict(V),
    schema_fields_of(Session, Name, Fields),
    catch((schema_fill_fields(Session, Fields, V, _), true), _, fail).

%% bind_task_variables(+VarsDict, +Names, -Values)
bind_task_variables(_, _, [], []) :- !.
bind_task_variables(SessionId, VarsDict, [N|Names], [Value|Values]) :-
    (   is_dict(N)
    ->  Key = N.name
    ;   Key = N
    ),
    (   get_dict(Key, VarsDict, Raw)
    ->  true
    ;   Raw = _Missing
    ),
    (   is_dict(N), get_dict(schema, N, SchemaName), nonvar(Raw)
    ->  schema_fields_of(SessionId, SchemaName, Fields),
        (   is_list(Raw)
        ->  schema_fill_list(SessionId, Fields, Raw, Value)
        ;   schema_fill_fields(SessionId, Fields, Raw, Value)
        )
    ;   Value = Raw
    ),
    bind_task_variables(SessionId, VarsDict, Names, Values).

schema_fields_of(SessionId, Name, Fields) :-
    (   catch(clause(SessionId:schema(Name, Fields), true), _, fail)
    ->  true
    ;   format(atom(Msg), 'schema "~w" is not declared', [Name]),
        throw(error(schema_error(Msg), schema_fields_of/3))
    ).

%% resolve_schema_fields(+SessionId, +VarNames, -Resolved)
%%
%% Attach a schema's field list to the descriptor for each output variable that
%% names one, so the agent building the prompt can tell the model the shape to
%% produce. Done here rather than in extract_var_info/4 (which runs at load time)
%% because the `schema/2` fact is only certainly present once everything is loaded.
resolve_schema_fields(SessionId, VarNames, Resolved) :-
    maplist(resolve_schema_field(SessionId), VarNames, Resolved).

resolve_schema_field(SessionId, VarName, Resolved) :-
    (   is_dict(VarName), get_dict(schema, VarName, SchemaName)
    ->  (   schema_field_dicts(SessionId, SchemaName, Fields)
        ->  put_dict(fields, VarName, Fields, Resolved)
        ;   Resolved = VarName
        )
    ;   Resolved = VarName
    ).

%% Field descriptors as dicts, so they cross the bridge without a decoder.
%% `required` is 1/0 rather than an atom: the atom `false` arrives as the string
%% "false", which is truthy in JavaScript. A nested schema carries its own
%% `fields`, so the description the nested agent reads includes them.
schema_field_dicts(SessionId, SchemaName, Dicts) :-
    catch(clause(SessionId:schema(SchemaName, Fields), true), _, fail),
    findall(x{name: Field, type: Type, itemType: ItemType, required: Required,
              default: Default, fields: Nested},
        (   member(field(Field, TypeTerm, Option), Fields),
            field_type_dict(SessionId, TypeTerm, Type, ItemType, Nested),
            (   Option == required -> Required = 1 ; Required = 0 ),
            (   Option = default(D) -> Default = D ; Default = no_default )
        ),
        Dicts).

%% field_type_dict(+Session, +TypeTerm, -Type, -ItemType, -Fields)
field_type_dict(Session, list(Inner), array, ItemType, Nested) :-
    !,
    field_type_dict(Session, Inner, ItemType, _, Nested).
field_type_dict(Session, schema(Name), object, none, Nested) :-
    !,
    schema_field_dicts(Session, Name, Nested).
field_type_dict(Session, schema(Name, _), object, none, Nested) :-
    !,
    schema_field_dicts(Session, Name, Nested).
field_type_dict(_, Type, Type, none, []).

%% schema_fill_list(+Session, +Fields, +Values, -Filled)
schema_fill_list(_, _, [], []).
schema_fill_list(Session, Fields, [Raw|Raws], [Value|Values]) :-
    schema_fill_fields(Session, Fields, Raw, Value),
    schema_fill_list(Session, Fields, Raws, Values).

%% ============================================================
%% Exec Handling
%% ============================================================

%% mi_call(exec(ToolCall, Output), +StateIn, -StateOut)
mi_call(exec(ToolCall, Output), StateIn, StateOut) :-
    !,
    consume_gas(StateIn, State0),
    ToolCall =.. [ToolName|Args],
    get_session_id(SessionId),
    get_depth(State0, Depth),
    add_trace_entry(SessionId, exec, ToolName, Args, Depth),
    engine_yield(request_exec(ToolName, Args)),
    % Use get_next_signal helper which handles both dynamic predicate and engine_fetch
    get_next_signal(SessionId, _Signal),
    session_exec_result(SessionId, Result),
    retract(session_exec_result(SessionId, _)),
    (   Result.status == success
    ->  Output = Result.result,
        add_trace_with_result(SessionId, exit, ToolName, Args, Output, Depth),
        StateOut = State0
    ;   add_trace_entry(SessionId, fail, ToolName, Args, Depth),
        % A failed host call used to be a plain failure. `exec(bash(...))` in the
        % browser therefore produced no bindings and no message at all: the goal
        % just failed, which reads like "the predicate did not match" instead of
        % "there is no such host tool". Surface the host's reason as an error.
        % post_exec_result/3 stores the reason under `result`, not `error`.
        % Only a *missing* tool becomes an error: that is the case that used to
        % fail with no explanation at all (`exec(bash(...))` in the browser).
        % A tool that ran and failed stays a plain failure, so `catch/3` and
        % `\+` around `exec` keep working.
        (   catch(get_dict(result, Result, Reason0), _, fail),
            format(string(Reason), '~w', [Reason0]),
            ( memberchk(ToolName, [agent_send,agent_recipients,agent_broadcast,run_workflow]) ; sub_string(Reason, _, _, _, "Tool not found") )
        ->  throw(error(tool_error(ToolName, Reason), context(exec/2, Reason)))
        ;   fail
        )
    ).

%% ============================================================
%% Scripts: one helper instead of five goals of glue
%% ============================================================
%%
%% run_script(+ScriptName, +Args, -Value)
%%
%% Resolve a `script_file(Name, Path)` link, convert the arguments to the strings
%% `argv` takes, run it, check `exitCode`, and parse stdout as JSON when it is
%% JSON. Every Python-backed skill otherwise repeats `script_file`, a numeric
%% conversion, `exec`, `get_dict(exitCode)`, `get_dict(stdout)` and
%% `atom_json_dict` — and the version that forgets the exit-code check is the one
%% that reports fabricated results.
mi_call(run_script(Name, Args, Value), StateIn, StateOut) :-
    !,
    get_session_id(SessionId),
    (   atom(Name),
        current_predicate(SessionId:script_file/2),
        SessionId:script_file(Name, Path)
    ->  true
    ;   atom(Name)
    ->  throw(error(existence_error(script, Name),
                context(run_script/3,
                    'no script_file(Name, Path) links that name; declare script_file/2 and create the file first')))
    ;   throw(error(type_error(atom, Name), context(run_script/3, 'the script name must be an atom')))
    ),
    (   is_list(Args)
    ->  maplist(script_arg_string, Args, Argv)
    ;   throw(error(type_error(list, Args),
                context(run_script/3, 'pass the script arguments as a list'))) 
    ),
    script_exec(Path, Argv, Result, StateIn, State1),
    (   catch(get_dict(exitCode, Result, 0), _, fail)
    ->  get_dict(stdout, Result, Out),
        (   catch(atom_json_dict(Out, Parsed, []), _, fail)
        ->  Value = Parsed
        ;   Value = Out
        ),
        StateOut = State1
    ;   ( catch(get_dict(stderr, Result, Err), _, fail) -> true ; Err = "script failed" ),
        throw(error(script_failed(Name, Err), context(run_script/3, Err)))
    ).

%% script_exec(+Path, +Argv, -Result, +StateIn, -StateOut)
%% The capability tool differs by embedding: the browser registers `python`, the
%% CLI has a shell. Try Python first and fall back to running the file, so one
%% `run_script/3` works in both places. A missing tool is the catchable
%% `tool_error` raised by `exec/2`; anything else is the script's own failure.
script_exec(Path, Argv, Result, StateIn, State1) :-
    (   catch(mi_call(exec(python(script: Path, argv: Argv), Result), StateIn, State1),
              error(tool_error(_, _), _), fail)
    ->  true
    ;   script_shell_command(Path, Argv, Command),
        mi_call(exec(bash(argv: Command), Result), StateIn, State1)
    ).

%% script_shell_command(+Path, +Argv, -Command): execute a .py with python3,
%% anything else directly (it needs a shebang or to be a shell script).
script_shell_command(Path, Argv, [python3, Path|Argv]) :-
    sub_atom(Path, _, _, 0, '.py'),
    !.
script_shell_command(Path, Argv, [Path|Argv]).

%% script_arg_string(+Value, -String): argv entries are strings.
script_arg_string(Value, String) :-
    (   string(Value) -> String = Value
    ;   atom(Value) -> atom_string(Value, String)
    ;   number(Value) -> number_string(Value, String)
    ;   throw(error(type_error(atomic, Value),
                context(run_script/3, 'script arguments must be atoms, strings or numbers')))
    ).

%% ============================================================
%% Process Primitives (session-scoped subagents)
%% ============================================================
%% These yield to the TypeScript host, which owns process identity, mailboxes,
%% links, monitors, and naming. See docs/DML_REPL_PROCESSES_SPEC.md.
%% Goals and messages cross the boundary as canonical term strings, so a
%% process never shares a variable with its spawner (invariant A).

%% Work conversation references are distinct from process pids/mailboxes.
mi_call(agent_self(Agent), StateIn, StateIn) :-
    !, get_session_id(SessionId), engine_yield(request_proc(agent_self)),
    get_next_signal(SessionId, _),
    retract(session_proc_result(SessionId, agent_self, Result)),
    ( Result = ok(Agent) -> true ; throw(error(agent_inbox(Result), agent_self/1)) ).

mi_call(agent_post(Agent, Message, Id), StateIn, StateIn) :-
    !,
    ( nonvar(Agent), Agent = agent_ref(Token), string(Token),
      acyclic_term(Message), is_dict(Message), repl_inbox_data(Message, 32)
    -> true ; throw(error(domain_error(agent_message, 'expected agent reference and data dict'), agent_post/3)) ),
    term_string(Agent, To),
    atom_json_dict(JsonAtom, Message, []), atom_string(JsonAtom, Json),
    get_session_id(SessionId), engine_yield(request_proc(agent_post(To, Json))),
    get_next_signal(SessionId, _),
    retract(session_proc_result(SessionId, agent_post, Result)),
    ( Result = ok(Id) -> true ; throw(error(agent_inbox(Result), agent_post/3)) ).

%% Anonymous dict tags are harmless; values/keys must still be data, never goals.
repl_inbox_data(Value, Depth) :-
    Depth > 0,
    ( nonvar(Value), atomic(Value) -> hook_data(Value, Depth)
    ; nonvar(Value), Next is Depth - 1,
      ( is_list(Value) -> maplist(repl_inbox_data_at(Next), Value)
      ; is_dict(Value), dict_pairs(Value, _, Pairs), maplist(repl_inbox_pair(Next), Pairs) )
    ).
repl_inbox_data_at(Depth, Value) :- repl_inbox_data(Value, Depth).
repl_inbox_pair(Depth, Key-Value) :- atom(Key), repl_inbox_data(Value, Depth).

%% mi_call(self(?Pid), +StateIn, -StateOut)
mi_call(self(Pid), StateIn, StateIn) :-
    !,
    get_session_id(SessionId),
    engine_yield(request_proc(self)),
    get_next_signal(SessionId, _),
    session_proc_result(SessionId, self, Pid),
    retract(session_proc_result(SessionId, self, _)).

%% mi_call(spawn(+Goal, -Pid), +StateIn, -StateOut)
mi_call(spawn(Goal, Pid), StateIn, StateIn) :-
    !,
    get_session_id(SessionId),
    copy_term(Goal, GoalCopy),
    term_string(GoalCopy, GoalText),
    engine_yield(request_proc(spawn(GoalText))),
    get_next_signal(SessionId, _),
    session_proc_result(SessionId, spawn, SpawnResult),
    retract(session_proc_result(SessionId, spawn, _)),
    (   SpawnResult = ok(Pid)
    ->  true
    ;   throw(error(process_spawn_failed(SpawnResult), spawn/2))
    ).

%% mi_call(spawn_opt(+Goal, -Pid, +Options), +StateIn, -StateOut)
mi_call(spawn_opt(Goal, Pid, Options), StateIn, StateIn) :-
    !,
    get_session_id(SessionId),
    copy_term(Goal, GoalCopy),
    term_string(GoalCopy, GoalText),
    spawn_options_text(Options, OptionsText),
    engine_yield(request_proc(spawn(GoalText, OptionsText))),
    get_next_signal(SessionId, _),
    session_proc_result(SessionId, spawn, SpawnResult),
    retract(session_proc_result(SessionId, spawn, _)),
    (   SpawnResult = ok(Pid)
    ->  true
    ;   throw(error(process_spawn_failed(SpawnResult), spawn_opt/3))
    ).

%% spawn_options_text(+Options, -Text)
%% `spawn_opt/3` takes an options **dict** (`_{name: worker}`), but the obvious
%% Prolog spelling is a list (`[name(worker)]`) or a single option
%% (`name(worker)`). A non-dict used to be silently ignored, so the process kept
%% its default label and nothing said so — the agent's `name(tstsvc)` did nothing,
%% and two of this repo's own tests pass a list and believe they named a worker.
spawn_options_text(Options, Text) :-
    (   Options == []
    ->  Text = "{}"
    ;   is_dict(Options)
    ->  term_string(Options, Text)
    ;   (   is_list(Options) -> List = Options ; List = [Options] ),
        spawn_option_pairs(List, Pairs),
        dict_pairs(Dict, _, Pairs),
        term_string(Dict, Text)
    ).

spawn_option_pairs([], []).
spawn_option_pairs([Option|Rest], [Key-Value|Pairs]) :-
    spawn_option(Option, Key, Value),
    spawn_option_pairs(Rest, Pairs).

spawn_option(name(V), name, V) :- !.
spawn_option(priority(V), priority, V) :- !.
spawn_option(timeout(V), timeout, V) :- !.
spawn_option(code(V), code, V) :- !.
spawn_option(Key-V, Key, V) :- atom(Key), !.
spawn_option(Option, _, _) :-
    format(atom(Message),
        'spawn_opt/3 does not understand the option ~w (use name(...), priority(...), timeout(...), code(...), or a dict)',
        [Option]),
    throw(error(domain_error(spawn_option, Option), Message)).

%% mi_call(send(+Target, +Message), +StateIn, -StateOut)
mi_call(send(To, Message), StateIn, StateIn) :-
    !,
    get_session_id(SessionId),
    term_string(To, ToText),
    term_string(Message, MessageText),
    engine_yield(request_proc(send(ToText, MessageText))),
    get_next_signal(SessionId, _),
    session_proc_result(SessionId, send, SendResult),
    retract(session_proc_result(SessionId, send, _)),
    (   SendResult == ok
    ->  true
    ;   throw(error(process_send_failed(SendResult), send/2))
    ).

%% mi_call(receive(?Message), +StateIn, -StateOut)
mi_call(receive(Message), StateIn, StateIn) :-
    !,
    mi_call(receive(Message, 0), StateIn, StateIn).

%% mi_call(receive(?Message, +TimeoutMs), +StateIn, -StateOut)
%% Fails on timeout, so a caller can branch on it.
mi_call(receive(Message, TimeoutMs), StateIn, StateIn) :-
    !,
    get_session_id(SessionId),
    engine_yield(request_proc(receive(TimeoutMs))),
    get_next_signal(SessionId, _),
    session_proc_result(SessionId, receive, ReceiveResult),
    retract(session_proc_result(SessionId, receive, _)),
    ReceiveResult = ok(Message).

%% mi_call(receive_match(+Template, ?Message, +TimeoutMs), +StateIn, -StateOut)
%% Selective receive: skip messages that do not unify with Template, requeue
%% them in order, and fail on timeout. The template unifies in this process.
mi_call(receive_match(Template, Message, TimeoutMs), StateIn, StateIn) :-
    !,
    get_session_id(SessionId),
    proc_now_ms(Start),
    receive_match_loop(Template, Message, TimeoutMs, Start, SessionId, []).

%% A plain monotonic clock for helpers (now_ms/1 is a mi_call special predicate).
proc_now_ms(Milliseconds) :-
    get_time(Seconds),
    Milliseconds is round(Seconds * 1000).

receive_match_loop(Template, Message, TimeoutMs, Start, SessionId, Skipped) :-
    proc_now_ms(Now),
    (   TimeoutMs > 0
    ->  Left is TimeoutMs - (Now - Start)
    ;   Left = 0
    ),
    (   TimeoutMs > 0, Left =< 0
    ->  requeue_skipped(Skipped, SessionId),
        fail
    ;   engine_yield(request_proc(receive(Left))),
        get_next_signal(SessionId, _),
        session_proc_result(SessionId, receive, Result),
        retract(session_proc_result(SessionId, receive, _)),
        (   Result = ok(Term),
            (   copy_term(Template, Copy), Copy = Term
            ->  requeue_skipped(Skipped, SessionId),
                Template = Term,
                Message = Term
            ;   receive_match_loop(Template, Message, TimeoutMs, Start, SessionId, [Term|Skipped])
            )
        ;   requeue_skipped(Skipped, SessionId),
            fail
        )
    ).

requeue_skipped(Skipped, SessionId) :-
    requeue_reversed(Skipped, [], Reversed),
    requeue_all(Reversed, SessionId).

%% Build the reversed list without library(lists) (deepclause_mi may not have it).
requeue_reversed([], Acc, Acc).
requeue_reversed([X|Xs], Acc, Out) :- requeue_reversed(Xs, [X|Acc], Out).

requeue_all([], _).
requeue_all([Message|Messages], SessionId) :-
    term_string(Message, Text),
    engine_yield(request_proc(requeue(Text))),
    get_next_signal(SessionId, _),
    session_proc_result(SessionId, requeue, _),
    retract(session_proc_result(SessionId, requeue, _)),
    requeue_all(Messages, SessionId).

%% mi_call(exit(+Reason), +StateIn, -StateOut)
%% Terminate this process. The host marks it killed; the frame is stopped by
%% the throw below, which the runner maps to a clean termination.
mi_call(exit(Reason), StateIn, StateIn) :-
    !,
    get_session_id(SessionId),
    term_string(Reason, ReasonText),
    engine_yield(request_proc(exit(ReasonText))),
    get_next_signal(SessionId, _),
    session_proc_result(SessionId, exit, _),
    retract(session_proc_result(SessionId, exit, _)),
    throw(process_exit(Reason)).

%% mi_call(exit(+Pid, +Reason), +StateIn, -StateOut)
%% Terminate another process. Unlike exit/1 this returns; the target is killed.
mi_call(exit(Pid, Reason), StateIn, StateIn) :-
    !,
    get_session_id(SessionId),
    term_string(Pid, PidText),
    term_string(Reason, ReasonText),
    engine_yield(request_proc(exit(PidText, ReasonText))),
    get_next_signal(SessionId, _),
    session_proc_result(SessionId, exit, ExitResult),
    retract(session_proc_result(SessionId, exit, _)),
    (   ExitResult == ok
    ->  true
    ;   throw(error(process_exit_failed(ExitResult), exit/2))
    ).

%% mi_call(process_info(+Pid, -Info), +StateIn, -StateOut)
mi_call(process_info(Pid, Info), StateIn, StateIn) :-
    !,
    get_session_id(SessionId),
    term_string(Pid, PidText),
    engine_yield(request_proc(process_info(PidText))),
    get_next_signal(SessionId, _),
    session_proc_result(SessionId, process_info, Info),
    retract(session_proc_result(SessionId, process_info, _)).

%% mi_call(register(+Name, +Pid), +StateIn, -StateOut)
mi_call(register(Name, Pid), StateIn, StateIn) :-
    !,
    get_session_id(SessionId),
    term_string(Name, NameText),
    term_string(Pid, PidText),
    engine_yield(request_proc(register(NameText, PidText))),
    get_next_signal(SessionId, _),
    session_proc_result(SessionId, register, RegisterResult),
    retract(session_proc_result(SessionId, register, _)),
    (   RegisterResult == ok
    ->  true
    ;   throw(error(process_register_failed(RegisterResult), register/2))
    ).

%% mi_call(whereis(+Name, ?Pid), +StateIn, -StateOut)
mi_call(whereis(Name, Pid), StateIn, StateIn) :-
    !,
    get_session_id(SessionId),
    term_string(Name, NameText),
    engine_yield(request_proc(whereis(NameText))),
    get_next_signal(SessionId, _),
    session_proc_result(SessionId, whereis, WhereResult),
    retract(session_proc_result(SessionId, whereis, _)),
    WhereResult = ok(Pid).

%% mi_call(sleep(+Milliseconds), +StateIn, -StateOut)
mi_call(sleep(Milliseconds), StateIn, StateIn) :-
    !,
    get_session_id(SessionId),
    engine_yield(request_proc(sleep(Milliseconds))),
    get_next_signal(SessionId, _),
    session_proc_result(SessionId, sleep, _),
    retract(session_proc_result(SessionId, sleep, _)).

%% mi_call(make_ref(-Ref), +StateIn, -StateOut)
mi_call(make_ref(Ref), StateIn, StateIn) :-
    !,
    gensym(ref_, Ref).

%% mi_call(now_ms(-Milliseconds), +StateIn, -StateOut)
mi_call(now_ms(Milliseconds), StateIn, StateIn) :-
    !,
    get_time(Seconds),
    Milliseconds is round(Seconds * 1000).

%% ============================================================
%% Time zones
%% ============================================================
%%
%% This engine is WebAssembly without tzdata: `stamp_date_time/3` understands
%% 'UTC' and explicit integer offsets, but not IANA zone names (and not a
%% 'Local' pseudo-zone). The host does have that database, so these predicates
%% resolve a zone to the DST-correct integer offset for one instant and then
%% reuse the ordinary date/time term. Nothing here reads the filesystem,
%% network or a model, and no host permission is involved.
%%
%%   get_time(Stamp), zone_date_time(Stamp, 'Asia/Shanghai', DT)
%%   get_time(Stamp), zone_date_time(Stamp, 'America/New_York', DT)
%%   get_time(Stamp), local_date_time(Stamp, DT)
%%
%% `stamp_date_time/3` remains the primitive: these predicates only supply the
%% offset it is missing. Use an explicit zone for reports whose audience is in
%% that market; 'Local' follows the server's own zone and can move with DST.

%% mi_call(zone_offset(+Zone, +Stamp, -OffsetSeconds), +StateIn, -StateOut)
mi_call(zone_offset(Zone, _Stamp, 0), StateIn, StateIn) :-
    Zone == 'UTC',
    !.
mi_call(zone_offset(Zone, _Stamp, Zone), StateIn, StateIn) :-
    integer(Zone),
    !.
mi_call(zone_offset(Zone, Stamp, Offset), StateIn, StateOut) :-
    !,
    (   atom(Zone)
    ->  true
    ;   throw(error(type_error(atom, Zone),
                context(zone_offset/3, 'pass an IANA zone atom such as Asia/Shanghai, America/New_York or Local')))
    ),
    (   number(Stamp)
    ->  true
    ;   throw(error(type_error(number, Stamp),
                context(zone_offset/3, 'pass an epoch timestamp in seconds, normally from get_time/1')))
    ),
    mi_call(exec(dc_timezone(zone: Zone, stamp: Stamp), Result), StateIn, StateOut),
    (   is_dict(Result),
        get_dict(offset, Result, Found),
        integer(Found)
    ->  Offset = Found
    ;   (   get_dict(error, Result, Why)
        ->  true
        ;   Why = 'the host could not resolve that time zone'
        ),
        throw(error(domain_error(timezone, Zone), context(zone_offset/3, Why)))
    ).

%% mi_call(zone_date_time(+Stamp, +Zone, -DateTime), +StateIn, -StateOut)
%%
%% `zone_offset/3` reports seconds east of UTC (the IANA convention), while
%% `stamp_date_time/3` takes its integer zone as seconds *west* of UTC, so the
%% sign is flipped here. Callers never see that difference.
mi_call(zone_date_time(Stamp, Zone, DateTime), StateIn, StateOut) :-
    !,
    mi_call(zone_offset(Zone, Stamp, East), StateIn, StateOut),
    West is -East,
    stamp_date_time(Stamp, DateTime, West).

%% mi_call(local_date_time(+Stamp, -DateTime), +StateIn, -StateOut)
mi_call(local_date_time(Stamp, DateTime), StateIn, StateOut) :-
    !,
    mi_call(zone_date_time(Stamp, 'Local', DateTime), StateIn, StateOut).

%% mi_call(serve(+Name, +Goal), +StateIn, -StateOut)
%% Spawn a session-scoped process and register it under Name. Sugar over
%% spawn/2 + register/2; the goal decides the process's shape.
%%
%% The process is *labelled* with the service name. A spawn labels a process with
%% its goal functor, so `serve(test_service, test_service_loop)` used to appear in
%% `ps` as "test_service_loop" — the label of an anonymous loop — and a live
%% service looked like something nobody could talk to. `process_info/2` keeps the
%% goal, so nothing is lost.
mi_call(serve(Name, Goal), StateIn, StateIn) :-
    !,
    get_session_id(SessionId),
    copy_term(Goal, GoalCopy),
    term_string(GoalCopy, GoalText),
    (   atom(Name)
    ->  Label = Name
    ;   atom_string(Label, Name)                 % a string name -> atom
    ),
    % Spawn options are read as a dict (`parseSpawnOptions`), so `name:` not `name(...)`.
    format(string(OptionsText), "{name: ~q}", [Label]),
    engine_yield(request_proc(spawn(GoalText, OptionsText))),
    get_next_signal(SessionId, _),
    session_proc_result(SessionId, spawn, SpawnResult),
    retract(session_proc_result(SessionId, spawn, _)),
    % A failed spawn must be an error, not a silent failure: unifying with ok/1
    % used to fail, so `serve/2` looked like a predicate with no solutions.
    (   SpawnResult = ok(Pid)
    ->  true
    ;   throw(error(process_spawn_failed(SpawnResult), serve/2))
    ),
    term_string(Name, NameText),
    term_string(Pid, PidText),
    engine_yield(request_proc(register(NameText, PidText))),
    get_next_signal(SessionId, _),
    session_proc_result(SessionId, register, RegisterResult),
    retract(session_proc_result(SessionId, register, _)),
    (   RegisterResult == ok
    ->  true
    ;   throw(error(process_register_failed(RegisterResult), serve/2))
    ).

%% mi_call(serve(+Name, +Goal, -Pid), +StateIn, -StateOut)
%% `serve/2` registers and binds nothing; the pid is what a caller needs next (to
%% `wait`, `stop` or link it), and `spawn/2` already binds one. So this is the same
%% call with the pid out — not a third "options" argument (`serve/3` did not exist,
%% which is a guess the argument shapes invite).
mi_call(serve(Name, Goal, Pid), StateIn, StateOut) :-
    !,
    mi_call(serve(Name, Goal), StateIn, State1),
    mi_call(whereis(Name, Pid), State1, StateOut).

%% mi_call(service_cast(+Target, +Message), +StateIn, -StateOut)
mi_call(service_cast(Target, Message), StateIn, StateIn) :-
    !,
    get_session_id(SessionId),
    term_string(Target, TargetText),
    term_string(Message, MessageText),
    engine_yield(request_proc(send(TargetText, MessageText))),
    get_next_signal(SessionId, _),
    session_proc_result(SessionId, send, _),
    retract(session_proc_result(SessionId, send, _)).

%% mi_call(service_call(+Target, +Request, -Reply), +StateIn, -StateOut)
mi_call(service_call(Target, Request, Reply), StateIn, StateOut) :-
    !,
    mi_call(service_call(Target, Request, Reply, 300000), StateIn, StateOut).

%% mi_call(service_call(+Target, +Request, -Reply, +TimeoutMs), ...)
%% Request/reply against a process using the request(From, Ref, Request) /
%% reply(Ref, Value) protocol. Unrelated messages are ignored while waiting.
mi_call(service_call(Target, Request, Reply, Timeout), StateIn, StateIn) :-
    !,
    get_session_id(SessionId),
    gensym(reply_ref_, Ref),
    engine_yield(request_proc(self)),
    get_next_signal(SessionId, _),
    session_proc_result(SessionId, self, Me),
    retract(session_proc_result(SessionId, self, _)),
    term_string(Target, TargetText),
    term_string(request(Me, Ref, Request), RequestText),
    engine_yield(request_proc(send(TargetText, RequestText))),
    get_next_signal(SessionId, _),
    session_proc_result(SessionId, send, _),
    retract(session_proc_result(SessionId, send, _)),
    service_await_reply(Ref, Reply, Timeout).

%% service_await_reply(+Ref, -Reply, +TimeoutMs)
service_await_reply(Ref, Reply, Timeout) :-
    get_session_id(SessionId),
    engine_yield(request_proc(receive(Timeout))),
    get_next_signal(SessionId, _),
    session_proc_result(SessionId, receive, Result),
    retract(session_proc_result(SessionId, receive, _)),
    (   Result = ok(reply(Ref, Reply))
    ->  true
    ;   Result = ok(_)
    ->  service_await_reply(Ref, Reply, Timeout)
    ;   fail
    ).

%% mi_call(wait(+Pid[, -Outcome]), +StateIn, -StateOut)
%% Block until a process terminates. Outcome is ok(Result), failed(Error), or
%% killed(Reason); Result is the process's terminal text as a Prolog string.
%% `wait/1` is semidet: it succeeds only on a successful finish.
mi_call(wait(Pid), StateIn, StateIn) :-
    !,
    mi_call(wait(Pid, Outcome), StateIn, _),
    Outcome = ok(_).

mi_call(wait(Pid, Outcome), StateIn, StateIn) :-
    !,
    get_session_id(SessionId),
    term_string(Pid, PidText),
    engine_yield(request_proc(wait(PidText))),
    get_next_signal(SessionId, _),
    session_proc_result(SessionId, wait, Outcome),
    retract(session_proc_result(SessionId, wait, _)).

%% ============================================================
%% Swarm / pmap: fan a worker over a list concurrently
%% ============================================================
%% Each item runs in its own process (spawned through the host), calling
%% call(Worker, Item, Value). Results preserve input order. `Concurrency` is
%% accepted for compatibility and not yet enforced (the host's process limit is).

proc_self(SessionId, Me) :-
    engine_yield(request_proc(self)),
    get_next_signal(SessionId, _),
    session_proc_result(SessionId, self, Me),
    retract(session_proc_result(SessionId, self, _)).

%% mi_call(swarm(+Worker, +Items, -Results), ...)
mi_call(swarm(Worker, Items, Results), StateIn, StateOut) :-
    !,
    mi_call(swarm(Worker, Items, Results, 4), StateIn, StateOut).

%% mi_call(swarm(+Worker, +Items, -Results, +Concurrency), ...)
%% Windowed fan-out: at most Concurrency items run at once.
mi_call(swarm(Worker, Items, Results, Concurrency), StateIn, StateIn) :-
    !,
    get_session_id(SessionId),
    proc_self(SessionId, Me),
    (   integer(Concurrency), Concurrency > 0 -> Conc = Concurrency ; Conc = 4 ),
    swarm_loop(Items, 1, [], Conc, Worker, Me, SessionId, [], Pairs),
    keysort(Pairs, Sorted),
    swarm_values(Sorted, Results).

%% Accumulate `Acc`, bind the collected pairs to `Pairs` at the base.
swarm_loop(Pending, NextIndex, InFlight, Conc, Worker, Me, SessionId, Acc, Pairs) :-
    (   Pending = [Item|Rest],
        length(InFlight, K), K < Conc
    ->  swarm_spawn_one(Item, NextIndex, Worker, Me, SessionId, SpawnResult),
        Next is NextIndex + 1,
        (   SpawnResult = ok(_Pid)
        ->  swarm_loop(Rest, Next, [NextIndex|InFlight], Conc, Worker, Me, SessionId, Acc, Pairs)
        ;   % The host refused the spawn (e.g. the live-process limit): fail only
            % this item, so the swarm still completes and the reason is visible
            % instead of the whole call failing silently.
            swarm_loop(Rest, Next, InFlight, Conc, Worker, Me, SessionId,
                       [NextIndex-failed(SpawnResult)|Acc], Pairs)
        )
    ;   InFlight = [_|_]
    ->  swarm_receive(Index, Value, SessionId),
        selectchk(Index, InFlight, Rest),
        swarm_loop(Pending, NextIndex, Rest, Conc, Worker, Me, SessionId, [Index-Value|Acc], Pairs)
    ;   Pairs = Acc
    ).

swarm_spawn_one(Item, Index, Worker, Me, SessionId, SpawnResult) :-
    term_string(deepclause_mi:dc_swarm_item(Worker, Item, Me, Index), GoalText),
    engine_yield(request_proc(spawn(GoalText))),
    get_next_signal(SessionId, _),
    session_proc_result(SessionId, spawn, SpawnResult),
    retract(session_proc_result(SessionId, spawn, _)).

swarm_receive(Index, Value, SessionId) :-
    engine_yield(request_proc(receive(0))),
    get_next_signal(SessionId, _),
    session_proc_result(SessionId, receive, R),
    retract(session_proc_result(SessionId, receive, _)),
    R = ok(swarm_result(Index, Value)).

swarm_values([], []).
swarm_values([_-Value|Rest], [Value|Values]) :- swarm_values(Rest, Values).

%% dc_swarm_item(+Worker, +Item, +Parent, +Index) — the child goal.
%% Catch a thrown error (an undefined worker, a budget, a tool failure) and
%% report it as `failed(Error)`. Without the catch the child process crashes and
%% never sends a result, so the parent's `swarm_receive` waits forever.
%%
%% The `call` must stay inline in this clause: a helper predicate defined in
%% `deepclause_mi` is reached via the meta-interpreter's raw-Prolog fallback, and
%% then `call(Worker, ...)` resolves in `deepclause_mi` instead of the session
%% module (so every worker looked undefined).
dc_swarm_item(Worker, Item, Parent, Index) :-
    catch(
        (   call(Worker, Item, Result)
        ->  Outcome = ok(Result)
        ;   Outcome = failed
        ),
        Error,
        Outcome = failed(Error)
    ),
    send(Parent, swarm_result(Index, Outcome)).

%% mi_call(pmap(+Worker, +Items, -Values), ...)
%% Like swarm/3, but fails if any item failed.
mi_call(pmap(Worker, Items, Values), StateIn, StateIn) :-
    !,
    mi_call(swarm(Worker, Items, Results), StateIn, _),
    pmap_ok(Results, Values).

pmap_ok([], []).
pmap_ok([ok(Value)|Rest], [Value|Values]) :- pmap_ok(Rest, Values).

%% ============================================================
%% Tool Scoping Predicates
%% ============================================================
%% These predicates allow manual control over which tools are available
%% to nested task() calls. They set a scope in the state which is passed
%% to the TypeScript runner and used to filter available tools.
%%
%% Example:
%%   tool(smart_format(Items, Output)) :-
%%       with_tools([summarize, calculate], (
%%           task("Format this nicely", Output)
%%       )).

%% mi_call(with_tools(ToolList, Goal), +StateIn, -StateOut)
%% Run Goal with only the specified tools available to nested tasks
mi_call(with_tools(ToolList, Goal), StateIn, StateOut) :-
    !,
    set_tool_scope(StateIn, whitelist(ToolList), ScopedState),
    mi_call(Goal, ScopedState, StateWithScope),
    clear_tool_scope(StateWithScope, StateOut).

%% mi_call(with_fresh_memory(Goal), +StateIn, -StateOut)
%% Run Goal with an empty memory, and discard whatever it accumulates. The steps
%% inside see nothing from the caller, and the caller sees nothing from them.
%% Use it to scope a group of task/N calls that must not be influenced by the
%% conversation so far, or to keep a long history from growing through a
%% sub-computation. `prompt/N` is the single-call equivalent.
mi_call(with_fresh_memory(Goal), StateIn, StateOut) :-
    !,
    get_memory(StateIn, SavedMemory),
    set_memory(StateIn, [], FreshState),
    mi_call(Goal, FreshState, AfterGoal),
    set_memory(AfterGoal, SavedMemory, StateOut).

%% mi_call(without_tools(ToolList, Goal), +StateIn, -StateOut)
%% Run Goal with the specified tools excluded from nested tasks
mi_call(without_tools(ToolList, Goal), StateIn, StateOut) :-
    !,
    set_tool_scope(StateIn, blacklist(ToolList), ScopedState),
    mi_call(Goal, ScopedState, StateWithScope),
    clear_tool_scope(StateWithScope, StateOut).

%% mi_call(with_reasoning(Goal, Effort), +StateIn, -StateOut)
%% Run Goal with a specific reasoning effort level (none/low/medium/high).
%% The effort is passed to the TypeScript runner via request_agent_loop.
mi_call(with_reasoning(Goal, Effort), StateIn, StateOut) :-
    !,
    set_reasoning_effort_state(StateIn, Effort, ScopedState),
    mi_call(Goal, ScopedState, StateWithScope),
    clear_reasoning_effort_state(StateWithScope, StateOut).

%% mi_call(with_model(Spec, Goal), +StateIn, -StateOut)
%% Run Goal with a specific model, and optionally a reasoning level. `Spec` is a
%% string — "provider:model", "provider:model#reasoning", "model",
%% "model#reasoning" — or a model{provider, id, temperature, maxTokens, reasoning}
%% dict. It applies to task/N, prompt/N, sample_token/N and LLM-backed judgments.
%% A judge backend with its own fixed model (for example Jev) keeps that model.
mi_call(with_model(Spec, Goal), StateIn, StateOut) :-
    !,
    set_model_state(StateIn, Spec, ScopedState),
    mi_call(Goal, ScopedState, StateWithScope),
    clear_model_state(StateWithScope, StateOut).

%% mi_call(with_recipe(Goal, Query), +StateIn, -StateOut)
%% Run Goal with a recipe loaded as transient context (not persisted to memory).
mi_call(with_recipe(Goal, Query), StateIn, StateOut) :-
    !,
    load_recipe_content(Query, StateIn, StateAfterRecipeLoad, RecipeContent),
    set_recipe_context(StateAfterRecipeLoad, RecipeContent, ScopedState),
    mi_call(Goal, ScopedState, StateWithRecipe),
    clear_recipe_context(StateWithRecipe, StateOut).

%% ============================================================
%% Memory Predicates - NOW BACKTRACKABLE VIA STATE!
%% ============================================================

%% mi_call(system(Text), +StateIn, -StateOut)
mi_call(system(Text), StateIn, StateOut) :-
    !,
    get_params(StateIn, Params),
    interpolate_desc(Text, Params, InterpText),
    add_memory(StateIn, system, InterpText, StateOut).

%% mi_call(user(Text), +StateIn, -StateOut)
mi_call(user(Text), StateIn, StateOut) :-
    !,
    get_params(StateIn, Params),
    interpolate_desc(Text, Params, InterpText),
    add_memory(StateIn, user, InterpText, StateOut).

%% mi_call(get_memory(Messages), +StateIn, -StateOut)
mi_call(get_memory(Messages), StateIn, StateIn) :-
    !,
    get_memory(StateIn, Messages).

%% ============================================================
%% Media (see docs/DML_MEDIA.md)
%% ============================================================

%% mi_call(read_media(+Path, -Media), +StateIn, -StateOut)
%% Binds Media = media(Path, Mime) for a workspace-relative image. The bytes
%% stay on disk; only the reference enters memory.
mi_call(read_media(Path, Media), StateIn, StateIn) :-
    !,
    get_params(StateIn, Params),
    interpolate_desc(Path, Params, P),
    media_mime(P, Mime),
    Media = media(P, Mime).

%% mi_call(attach_media(+Media), +StateIn, -StateOut)
%% Appends a user memory message carrying a reference-only media entry, so the
%% next task/N can see the image.
mi_call(attach_media(Media), StateIn, StateOut) :-
    !,
    media_dict(Media, media{path: Path, mime: Mime}),
    format(atom(Note), '[attached ~w: ~w]', [Mime, Path]),
    Message = message{role: user, content: Note, media: [media{path: Path, mime: Mime}]},
    get_memory(StateIn, Memory),
    append(Memory, [Message], NewMemory),
    set_memory(StateIn, NewMemory, StateOut).

%% mi_call(save_image(+Media, +OutPath), +StateIn, -StateOut)
%% Write a media reference to a workspace file: `save_image(media(Path, Mime), "out.png")`,
%% `save_image(media{svg: Svg}, "out.svg")`. Parent directories must exist.
mi_call(save_image(Media, Out), StateIn, StateIn) :-
    !,
    media_dict(Media, Dict),
    (   get_dict(kind, Dict, inline_svg),
        get_dict(data, Dict, Svg)
    ->  open(Out, write, Stream),
        write(Stream, Svg),
        close(Stream)
    ;   get_dict(path, Dict, Path),
        Path \== ""
    ->  copy_file(Path, Out)
    ;   throw(error(domain_error(save_image, Media), save_image/2))
    ).

%% media_dict(+Media, -Dict)
%% Normalizes an image reference for display/attachment:
%%   media(Path, Mime) | media(Path) | a bare Path string
%%   media{path: Path} | media{path: Path, mime: Mime}
%%   media{svg: SvgString}                 (inline SVG)
%%   media{data: Base64} | media{data: Base64, mime: Mime}   (inline bytes)
media_dict(media(Path, Mime), media{path: Path, mime: Mime}) :- !.
media_dict(media(Path), media{path: Path, mime: Mime}) :- !, media_mime(Path, Mime).
media_dict(media{path: Path, mime: Mime, caption: Caption}, media{path: Path, mime: Mime, caption: Caption}) :- !.
media_dict(media{path: Path, caption: Caption}, media{path: Path, mime: Mime, caption: Caption}) :- !, media_mime(Path, Mime).
media_dict(media{path: Path, mime: Mime}, media{path: Path, mime: Mime}) :- !.
media_dict(media{path: Path}, media{path: Path, mime: Mime}) :- !, media_mime(Path, Mime).
media_dict(media{svg: Svg}, media{path: "", mime: "image/svg+xml", kind: inline_svg, data: Svg}) :- !.
media_dict(media{data: Data, mime: Mime}, media{path: "", mime: Mime, kind: inline_data, data: Data}) :- !.
media_dict(media{data: Data}, media{path: "", mime: "image/png", kind: inline_data, data: Data}) :- !.
media_dict(Path, media{path: Path, mime: Mime}) :- media_mime(Path, Mime).

%% media_mime(+Path, -Mime)
%% Allowed media types, matching pi image content blocks.
media_mime(Path, Mime) :-
    (   string(Path) -> atom_string(Atom, Path) ; Atom = Path ),
    (   sub_atom(Atom, _, _, 0, '.png')  -> Mime = "image/png"
    ;   sub_atom(Atom, _, _, 0, '.svg')  -> Mime = "image/svg+xml"
    ;   sub_atom(Atom, _, _, 0, '.jpg')  -> Mime = "image/jpeg"
    ;   sub_atom(Atom, _, _, 0, '.jpeg') -> Mime = "image/jpeg"
    ;   sub_atom(Atom, _, _, 0, '.gif')  -> Mime = "image/gif"
    ;   sub_atom(Atom, _, _, 0, '.webp') -> Mime = "image/webp"
    ;   fail
    ).

%% ============================================================
%% Output Predicates
%% ============================================================

%% mi_call(answer(Text), +StateIn, -StateOut)
%% answer/1 commits by throwing - prevents backtracking to other clauses
mi_call(answer(Text), StateIn, StateIn) :-
    get_params(StateIn, Params),
    interpolate_desc(Text, Params, InterpText),
    engine_yield(answer(InterpText)),
    throw('$answer_commit').

%% mi_call(suspend(+Continuation), +StateIn, -StateOut)
%% Stop the turn at a **safe point** and let the host persist a resumable
%% continuation (docs/DML_REPL_SUSPEND_RESUME.md).
%%
%% `Continuation` is the goal that resumes where this left off — the entry point
%% of the loop whose state is the argument, e.g.
%%
%%     loop(State) :- ..., checkpoint(State), suspend(loop(State)).
%%
%% A turn is suspended *between* host calls, never inside one: a model call, a
%% shell command or a form wait has already handed control to the host by the time
%% this runs. Non-serializable state it did not hand over — an open stream, an open
%% form — makes it refuse, so a resumed session can never inherit a half-written
%% file.
mi_call(suspend(Continuation), StateIn, StateIn) :-
    !,
    get_session_id(SessionId),
    (   session_resource(SessionId, Resource)
    ->  format(atom(Message),
            'cannot suspend while holding ~w: close it first', [Resource]),
        throw(error(suspend_refused(Resource), Message))
    ;   true
    ),
    term_string(Continuation, ContinuationText),
    get_memory(StateIn, Memory),
    engine_yield(suspend(ContinuationText, Memory)),
    throw('$suspend_commit').

%% release_stale_resources(+SessionId)
%% A turn that was aborted while holding a stream leaves the handle open and the
%% ledger non-empty, which would block every later `suspend/1`. Runs start clean:
%% close whatever the previous turn left open and forget it. (A suspension is a
%% clean stop, so it never leaves anything behind — `suspend/1` refuses while the
%% ledger is non-empty.)
release_stale_resources(SessionId) :-
    forall(session_resource(SessionId, Resource),
        (   Resource = file(_, Stream)
        ->  catch(close(Stream), _, true)
        ;   true
        )),
    retractall(session_resource(SessionId, _)).

%% acquire_resource(+Resource) / release_resources(+Pattern)
%% What a turn holds that a snapshot cannot: a stream or an open form.
acquire_resource(Resource) :-
    get_session_id(SessionId),
    (   session_resource(SessionId, Resource)
    ->  true
    ;   assertz(session_resource(SessionId, Resource))
    ).

release_resources(Pattern) :-
    get_session_id(SessionId),
    retractall(session_resource(SessionId, Pattern)).

%% mi_call(output(Media), +StateIn, -StateOut)
%% Present an image or video instead of text: `output(media(Path, Mime))`,
%% `output(media(Path))`, or a dict form (`media{svg: Svg}`,
%% `media{data: Base64, mime: Mime}`, `media{path: Path, caption: Text}`). The
%% host validates the file and renders it inline.
%% This clause must come before the generic `output(Text)` clause; it fails
%% through for anything that is not a media reference.
mi_call(output(Media), StateIn, StateIn) :-
    nonvar(Media),
    (   Media = media(_, _)
    ;   Media = media(_)
    ;   is_dict(Media), media_dict_keys(Media)
    ),
    media_dict(Media, Dict),
    !,
    get_dict(mime, Dict, Mime),
    get_dict(path, Dict, Path),
    (   get_dict(data, Dict, Data) -> true ; Data = "" ),
    (   get_dict(kind, Dict, Kind) -> true ; Kind = file ),
    (   get_dict(caption, Dict, Caption) -> true ; Caption = "" ),
    get_session_id(SessionId),
    get_depth(StateIn, Depth),
    add_trace_entry(SessionId, media, media, [Path], Depth),
    engine_yield(media(media{path: Path, mimeType: Mime, kind: Kind, data: Data, caption: Caption})).

%% media_dict_keys(+Dict): a dict shaped like a media reference.
media_dict_keys(Dict) :-
    ( get_dict(mime, Dict, _) ; get_dict(svg, Dict, _) ; get_dict(path, Dict, _) ; get_dict(data, Dict, _) ).

%% A file reference, not executable HTML or inline bytes. The host validates access.
mi_call(output(file(Path)), StateIn, StateIn) :-
    !,
    ( string(Path) -> File=Path ; atom(Path) -> atom_string(Path,File)
    ; throw(error(type_error(file_path,Path),output/1)) ),
    engine_yield(download(download{path:File})).

%% Named workflow composition is a host capability. The host pins the catalog,
%% validates types and applies depth/call/cancellation limits; drafts cannot call it.
mi_call(run_workflow(Name, Inputs, Result), StateIn, StateOut) :-
    !,
    ( (string(Name);atom(Name)),is_dict(Inputs),dict_pairs(Inputs,_,Pairs),ground(Pairs) -> true
    ; throw(error(domain_error(workflow_call,Name-Inputs),run_workflow/3)) ),
    dict_pairs(Plain,_,Pairs),
    mi_call(exec(run_workflow(name:Name,inputs:Plain),Result),StateIn,StateOut).

%% Cross-Agent delivery is a host capability, separate from delegated process inbox refs.
mi_call(agent_recipients(Agents), StateIn, StateOut) :-
    !, mi_call(exec(agent_recipients,Agents),StateIn,StateOut).
mi_call(agent_broadcast(Message, Report), StateIn, StateOut) :-
    !,
    ( ground(Message),is_dict(Message) -> true ; throw(error(domain_error(agent_message,Message),agent_broadcast/2)) ),
    dict_pairs(Message,_,Pairs),dict_pairs(Plain,_,Pairs),
    mi_call(exec(agent_broadcast(message:Plain),Report),StateIn,StateOut).
mi_call(agent_send(Target, Message, Receipt), StateIn, StateOut) :-
    !,
    ( Target == recipient -> To=_{kind:"recipient"}
    ; nonvar(Target), Target=existing(Id), (string(Id);atom(Id)) -> To=_{kind:"existing",id:Id}
    ; nonvar(Target), Target=new(Options), is_dict(Options) -> To=Options.put(kind,"new")
    ; throw(error(domain_error(agent_target,Target),agent_send/3)) ),
    ( ground(Message), is_dict(Message) -> true
    ; throw(error(domain_error(agent_message,Message),agent_send/3)) ),
    dict_pairs(Message,_,Pairs), dict_pairs(Plain,_,Pairs),
    mi_call(exec(agent_send(target:To,message:Plain),Receipt),StateIn,StateOut).

%% mi_call(output(html(Path, Caption)), +StateIn, -StateOut)
%% Present a workspace HTML file as an interactive miniapp with a caption.
mi_call(output(html(Path, Caption)), StateIn, StateIn) :-
    nonvar(Path),
    (   string(Path) -> HtmlPath = Path
    ;   atom(Path) -> atom_string(Path, HtmlPath)
    ;   fail
    ),
    (   var(Caption) -> HtmlCaption = ""
    ;   string(Caption) -> HtmlCaption = Caption
    ;   atom(Caption) -> atom_string(Caption, HtmlCaption)
    ;   HtmlCaption = ""
    ),
    get_session_id(SessionId),
    get_depth(StateIn, Depth),
    add_trace_entry(SessionId, html, html, [HtmlPath], Depth),
    !,
    engine_yield(html(html{path: HtmlPath, caption: HtmlCaption})).

%% mi_call(display_media(Path, Caption), +StateIn, -StateOut)
%% Named alias for presenting an image/video inline; the host validates it.
mi_call(display_media(Path, Caption), StateIn, StateOut) :-
    !,
    mi_call(output(media{path: Path, caption: Caption}), StateIn, StateOut).

%% mi_call(display_html(Path, Caption), +StateIn, -StateOut)
%% Named alias for presenting a workspace HTML miniapp inline.
mi_call(display_html(Path, Caption), StateIn, StateOut) :-
    !,
    mi_call(output(html(Path, Caption)), StateIn, StateOut).

%% mi_call(output(html(Path)), +StateIn, -StateOut)
%% Present a workspace HTML file as an interactive miniapp.
mi_call(output(html(Path)), StateIn, StateIn) :-
    nonvar(Path),
    (   string(Path)
    ->  HtmlPath = Path
    ;   atom(Path)
    ->  atom_string(Path, HtmlPath)
    ;   fail
    ),
    get_session_id(SessionId),
    get_depth(StateIn, Depth),
    add_trace_entry(SessionId, html, html, [HtmlPath], Depth),
    !,
    engine_yield(html(html{path: HtmlPath})).

%% A plain dict is not text. `output(R)` on an exec result used to reach the media
%% path and fail inside sub_atom with `type_error(atom, dict{...})`.
mi_call(output(Value), _StateIn, _StateOut) :-
    is_dict(Value),
    !,
    throw(error(type_error(text, Value), context(output/1,
        'output/1 expects text or media; read a field first, e.g. get_dict(stdout, R, Text), output(Text)'))).

%% mi_call(output(Text), +StateIn, -StateOut)
mi_call(output(Text), StateIn, StateIn) :-
    get_params(StateIn, Params),
    interpolate_desc(Text, Params, InterpText),
    get_session_id(SessionId),
    get_depth(StateIn, Depth),
    add_trace_entry(SessionId, output, output, [InterpText], Depth),
    engine_yield(output(InterpText)).

%% mi_call(input(Prompt, Input), +StateIn, -StateOut)
%% Request input from the user with a prompt
mi_call(input(Prompt, Input), StateIn, StateIn) :-
    get_params(StateIn, Params),
    interpolate_desc(Prompt, Params, InterpPrompt),
    get_session_id(SessionId),
    get_depth(StateIn, Depth),
    add_trace_entry(SessionId, input, input, [InterpPrompt], Depth),
    engine_yield(wait_input(InterpPrompt)),
    % Use get_next_signal helper which handles both dynamic predicate and engine_fetch
    get_next_signal(SessionId, _Signal),
    % A cancelled input request fails the goal (non-interactive policy).
    (   session_input_cancelled(SessionId)
    ->  retractall(session_input_cancelled(SessionId)),
        fail
    ;   session_pending_input(SessionId, Input)
    ->  retract(session_pending_input(SessionId, Input)),
        add_trace_with_result(SessionId, exit, input, [InterpPrompt], Input, Depth)
    ;   Input = "",  % Default to empty if no input provided
        add_trace_with_result(SessionId, exit, input, [InterpPrompt], "", Depth)
    ).

%% ============================================================
%% Forms (docs/DML_FORMS.md)
%% ============================================================

%% mi_call(form(+Spec, -FormId), +StateIn, -StateOut)
mi_call(form(Spec, FormId), StateIn, StateIn) :-
    !,
    get_session_id(SessionId),
    engine_yield(request_form(open, Spec)),
    get_next_signal(SessionId, _),
    session_form_result(SessionId, Result),
    retract(session_form_result(SessionId, _)),
    (   Result = ok(Dict)
    ->  get_dict(formId, Dict, FormId),
        % An open form is host state a snapshot cannot carry, so `suspend/1`
        % refuses until it is closed (docs/DML_REPL_SUSPEND_RESUME.md).
        acquire_resource(form(FormId))
    ;   throw(error(form_open_failed(Result), form/2))
    ).

%% mi_call(form_update(+FormId, +Patch), +StateIn, -StateOut)
mi_call(form_update(FormId, Patch), StateIn, StateIn) :-
    !,
    get_session_id(SessionId),
    engine_yield(request_form(update, FormId, Patch)),
    get_next_signal(SessionId, _),
    session_form_result(SessionId, _), retract(session_form_result(SessionId, _)).

%% mi_call(form_errors(+FormId, +Issues), +StateIn, -StateOut)
%% Issues are `error(Path, Message)` / `warning(Path, Message)` terms.
mi_call(form_errors(FormId, Issues), StateIn, StateIn) :-
    !,
    form_issue_dicts(Issues, Dicts),
    get_session_id(SessionId),
    engine_yield(request_form(errors, FormId, Dicts)),
    get_next_signal(SessionId, _),
    session_form_result(SessionId, _), retract(session_form_result(SessionId, _)).

%% mi_call(close_form(+FormId), +StateIn, -StateOut)
mi_call(close_form(FormId), StateIn, StateIn) :-
    !,
    release_resources(form(FormId)),
    get_session_id(SessionId),
    engine_yield(request_form(close, FormId)),
    get_next_signal(SessionId, _),
    session_form_result(SessionId, _), retract(session_form_result(SessionId, _)).

%% mi_call(await_form(+FormId, -Change) / await_form(+FormId, +Since, -Change))
%% The 2-arity form waits for the next change (the registry's cursor).
%%
%% A submit the host's rules reject never reaches the caller: the host returns
%% `action: invalid` with the errors, and this loops — attaching them to the form
%% so the user sees what is wrong, then waiting for the next attempt. So a harness
%% (or a model's `wait_for_form_change`) only ever sees an action the rules
%% accepted, and neither has to write the reject-and-re-show loop.
mi_call(await_form(FormId, Change), StateIn, StateIn) :-
    !,
    mi_call(await_form(FormId, -1, Change), StateIn, StateIn).
mi_call(await_form(FormId, Since, Change), StateIn, StateIn) :-
    !,
    get_session_id(SessionId),
    await_form_loop(SessionId, FormId, Since, StateIn, Change).

await_form_loop(SessionId, FormId, Since, StateIn, Change) :-
    engine_yield(wait_form(FormId, Since, 0)),
    get_next_signal(SessionId, _),
    session_form_result(SessionId, Result),
    retract(session_form_result(SessionId, _)),
    (   Result = ok(Dict0)
    ->  form_change_atom_action(Dict0, Dict),
        (   get_dict(action, Dict, invalid)
        ->  (   get_dict(errors, Dict, Errors)
            ->  mi_call(form_errors(FormId, Errors), StateIn, _)
            ;   true
            ),
            % Follow the registry's cursor, not the caller's original `Since`,
            % so the retry waits for a new attempt instead of re-reading the
            % submit that was just refused.
            await_form_loop(SessionId, FormId, -1, StateIn, Change)
        ;   Change = Dict
        )
    ;   throw(error(form_wait_failed(Result), await_form/3))
    ).

%% form_change_atom_action(+Change0, -Change)
%% The host builds the change from JSON, so `action` arrives as a *string*. DML
%% compares it to an atom — `Change.action == submit` (docs/DML_FORMS.md §3) — and
%% `"submit" == submit` is false, which silently skipped every action branch.
%% Convert here: the atom is the structural tag, and the model-facing tools
%% re-serialize the dict to JSON, where an atom is a string again.
form_change_atom_action(Change0, Change) :-
    (   get_dict(action, Change0, Action0), string(Action0)
    ->  atom_string(Action, Action0),
        put_dict(action, Change0, Action, Change)
    ;   Change = Change0
    ).

%% form_issue_dicts(+Issues, -Dicts)
form_issue_dicts([], []).
form_issue_dicts([Issue|Rest], [Dict|Dicts]) :-
    issue_dict(Issue, Dict),
    form_issue_dicts(Rest, Dicts).

issue_dict(error(Path, Message), issue{path: Path, level: error, message: Message}) :- !.
issue_dict(warning(Path, Message), issue{path: Path, level: warning, message: Message}) :- !.
issue_dict(issue{path: Path, level: Level, message: Message}, issue{path: Path, level: Level, message: Message}) :- !.
%% A dict already shaped like an issue (e.g. parsed from JSON) passes through.
issue_dict(Issue, Issue) :- is_dict(Issue), !.

%% mi_call(yield(Text), +StateIn, -StateOut)
mi_call(yield(Text), StateIn, StateIn) :-
    get_params(StateIn, Params),
    interpolate_desc(Text, Params, InterpText),
    get_session_id(SessionId),
    get_depth(StateIn, Depth),
    add_trace_entry(SessionId, output, yield, [InterpText], Depth),
    engine_yield(output(InterpText)).

%% mi_call(log(Text), +StateIn, -StateOut)
mi_call(log(Text), StateIn, StateIn) :-
    get_params(StateIn, Params),
    interpolate_desc(Text, Params, InterpText),
    engine_yield(log(InterpText)).

%% mi_call(format(Format, Args), +StateIn, -StateOut)
%% In REPL mode, capture format/2 output as an output event rather than
%% writing to the process stdout. Outside the REPL (runDML), keep normal
%% behavior so existing traces/prompts are unaffected.
mi_call(format(Format, Args), StateIn, StateIn) :-
    get_session_id(SessionId),
    (   session_repl_mode(SessionId, true)
    ->  with_output_to(string(Text), format(Format, Args)),
        mi_call(output(Text), StateIn, StateIn)
    ;   format(Format, Args)
    ).

%% mi_call(write(Value), +StateIn, -StateOut)
%% `write/1` had no handler, so it fell through to SWI's current_output and its
%% text vanished in the REPL — only `format/2` and `writeln/1` were captured. A
%% debugging `write(step)` then looks exactly like a goal that produced nothing,
%% which is the worst possible signal.
mi_call(write(Value), StateIn, StateIn) :-
    get_session_id(SessionId),
    (   session_repl_mode(SessionId, true)
    ->  with_output_to(string(Text), write(Value)),
        (   Text == ""
        ->  true
        ;   mi_call(output(Text), StateIn, StateIn)
        )
    ;   write(Value)
    ).

%% mi_call(writeln(Value), +StateIn, -StateOut)
mi_call(writeln(Value), StateIn, StateIn) :-
    get_session_id(SessionId),
    (   session_repl_mode(SessionId, true)
    ->  with_output_to(string(Text), writeln(Value)),
        mi_call(output(Text), StateIn, StateIn)
    ;   writeln(Value)
    ).

%% ============================================================
%% Context Stack Management - for memory save/restore
%% ============================================================

%% mi_call(push_context, +StateIn, -StateOut)
%% Save current memory to stack, keep memory active
mi_call(push_context, StateIn, StateOut) :-
    !,
    get_memory(StateIn, Memory),
    get_context_stack(StateIn, Stack),
    set_context_stack(StateIn, [Memory|Stack], StateOut).

%% mi_call(push_context(clear), +StateIn, -StateOut)
%% Save current memory to stack AND clear memory
mi_call(push_context(clear), StateIn, StateOut) :-
    !,
    get_memory(StateIn, Memory),
    get_context_stack(StateIn, Stack),
    set_context_stack(StateIn, [Memory|Stack], State1),
    set_memory(State1, [], StateOut).

%% mi_call(pop_context, +StateIn, -StateOut)
%% Restore memory from stack
mi_call(pop_context, StateIn, StateOut) :-
    !,
    get_context_stack(StateIn, Stack),
    (   Stack = [SavedMemory|RestStack]
    ->  set_memory(StateIn, SavedMemory, State1),
        set_context_stack(State1, RestStack, StateOut)
    ;   % Empty stack - do nothing
        StateOut = StateIn
    ).

%% mi_call(clear_memory, +StateIn, -StateOut)
%% Clear current memory without saving
mi_call(clear_memory, StateIn, StateOut) :-
    !,
    set_memory(StateIn, [], StateOut).

%% ============================================================
%% Parameter Handling
%% ============================================================

%% mi_call(param(Key, Value), +StateIn, -StateOut)
%% Simple param/2 lookup from session module (asserted facts)
mi_call(param(Key, Value), StateIn, StateIn) :-
    !,
    get_session_id(SessionId),
    (   atom(Key)
    ->  KeyAtom = Key
    ;   atom_string(KeyAtom, Key)
    ),
    SessionId:param(KeyAtom, Value).

%% mi_call(param(Key, Desc, Value), +StateIn, -StateOut)
%% Legacy param/3 - still queries from state params dict
mi_call(param(Key, _Desc, Value), StateIn, StateIn) :-
    !,
    get_params(StateIn, Params),
    (   atom(Key)
    ->  KeyAtom = Key
    ;   atom_string(KeyAtom, Key)
    ),
    get_dict(KeyAtom, Params, Value).

%% ============================================================
%% Control Flow - STATE THREADED
%% No cuts - rely on is_mi_special_predicate guard in catch-all
%% ============================================================

%% mi_call((A, B), +StateIn, -StateOut)
mi_call((A, B), StateIn, StateOut) :-
    mi_call(A, StateIn, State1),
    mi_call(B, State1, StateOut).

%% mi_call((Cond -> Then ; Else), +StateIn, -StateOut)
%% MUST come before disjunction clause - if-then-else is syntactically a disjunction!
mi_call((Cond -> Then ; Else), StateIn, StateOut) :-
    !,  % Commit to this clause for if-then-else patterns
    (   mi_call(Cond, StateIn, State1)
    ->  mi_call(Then, State1, StateOut)
    ;   mi_call(Else, StateIn, StateOut)
    ).

%% mi_call((Cond -> Then), +StateIn, -StateOut)
%% Soft cut without else branch
mi_call((Cond -> Then), StateIn, StateOut) :-
    !,  % Commit to this clause
    (   mi_call(Cond, StateIn, State1)
    ->  mi_call(Then, State1, StateOut)
    ).

%% mi_call((A ; B), +StateIn, -StateOut)
%% Disjunction - BACKTRACKABLE! On failure, StateIn is restored
%% NOTE: This clause must come AFTER if-then-else clauses
mi_call((A ; B), StateIn, StateOut) :-
    (   mi_call(A, StateIn, StateOut)
    ;   mi_call(B, StateIn, StateOut)
    ).

%% mi_call(\+(Goal), +StateIn, -StateOut)
mi_call(\+(Goal), StateIn, StateIn) :-
    \+ mi_call(Goal, StateIn, _).

%% mi_call(!, +StateIn, -StateOut)
%% Cut DOES need to actually cut
mi_call(!, StateIn, StateIn) :-
    !.

%% mi_call('$dc_cut_flag', +StateIn, -StateOut)
%% A cut whose only remaining effect is committing the clause.
mi_call('$dc_cut_flag', StateIn, StateOut) :- !,
    mi_cut_mark(StateIn),
    StateOut = StateIn.

%% mi_call('$dc_cut_commit'(Goal), +StateIn, -StateOut)
%% Commit the goals to the left of a cut, then the clause. once/1 is
%% interpreter-aware, so bindings and state are kept.
mi_call('$dc_cut_commit'(Goal), StateIn, StateOut) :- !,
    once(mi_call(Goal, StateIn, State1)),
    mi_cut_mark(State1),
    StateOut = State1.

%% mi_call('$dc_cut_guard'(Goal), +StateIn, -StateOut)
%% The right branch of a disjunction whose left branch was cut.
mi_call('$dc_cut_guard'(Goal), StateIn, StateOut) :- !,
    (   mi_cut_committed(StateIn)
    ->  fail
    ;   mi_call(Goal, StateIn, StateOut)
    ).

%% mi_call('$dc_cut_scope'(Goal), +StateIn, -StateOut)
%% A nested cut scope: call/1, \+/1, findall/3, an if-then-else condition.
mi_call('$dc_cut_scope'(Goal), StateIn, StateOut) :- !,
    (   get_dict(call_id, StateIn, Outer) -> true ; Outer = none ),
    mi_fresh_call_id(CallId),
    call_cleanup(
        mi_call(Goal, StateIn.put(call_id, CallId), StateOut0),
        mi_clear_cut_mark(CallId)
    ),
    StateOut = StateOut0.put(call_id, Outer).

%% mi_call(true, +StateIn, -StateOut)
mi_call(true, StateIn, StateIn).

%% mi_call(fail, +StateIn, -StateOut)
mi_call(fail, _StateIn, _StateOut) :-
    fail.

%% mi_call(false, +StateIn, -StateOut)
mi_call(false, _StateIn, _StateOut) :-
    fail.

%% mi_call(assertz(Head), +StateIn, -StateOut)
%% mi_call(asserta(Head), +StateIn, -StateOut)
%% mi_call(retract(Head), +StateIn, -StateOut)
%% mi_call(retractall(Head), +StateIn, -StateOut)
%% Database predicates must operate on the session module so DML-side facts
%% (draft/4, claim/3, ...) are asserted/retracted in the right module.
%% repl_reserved_clause(+Term)
%% True when Term defines a reserved predicate. directives and the legitimate
%% repl_delete harness form are exempt.
repl_reserved_clause((:- _)) :-
    !,
    fail.
repl_reserved_clause(repl_delete(_)) :-
    !,
    fail.
repl_reserved_clause((tool(ToolHead, _) :- _)) :-
    !,
    functor(ToolHead, Name, _),
    repl_reserved_name(Name).
repl_reserved_clause((tool(ToolHead, _, _) :- _)) :-
    !,
    functor(ToolHead, Name, _),
    repl_reserved_name(Name).
repl_reserved_clause((tool(ToolHead) :- _)) :-
    !,
    functor(ToolHead, Name, _),
    repl_reserved_name(Name).
repl_reserved_clause((Head :- _)) :-
    functor(Head, Name, _),
    repl_protected_name(Name).
repl_reserved_clause(Head) :-
    functor(Head, Name, _),
    repl_protected_name(Name).

guard_harness_mutation(StateIn, What) :-
    get_session_id(SessionId),
    get_harness_context(StateIn, Module),
    (   Module == SessionId
    ->  true
    ;   throw(error(permission_error(modify, imported_module, What),
                context(mi_call/3, 'imported harness modules are read-only')))
    ).

mi_call(assertz(Head), StateIn, StateIn) :-
    get_session_id(SessionId),
    guard_harness_mutation(StateIn, Head),
    guard_not_frozen(SessionId),
    guard_reserved_clause(Head),
    assertz(SessionId:Head),
    mi_clear_cut_classes(SessionId).

mi_call(asserta(Head), StateIn, StateIn) :-
    get_session_id(SessionId),
    guard_harness_mutation(StateIn, Head),
    guard_not_frozen(SessionId),
    guard_reserved_clause(Head),
    asserta(SessionId:Head),
    mi_clear_cut_classes(SessionId).

guard_reserved_clause(Head) :-
    (   repl_reserved_clause(Head)
    ->  throw(error(permission_error(modify, reserved_name, Head),
                context(mi_call/3, 'cannot define a reserved predicate')))
    ;   true
    ).

mi_call(retract(Head), StateIn, StateIn) :-
    get_session_id(SessionId),
    guard_harness_mutation(StateIn, Head),
    guard_not_frozen(SessionId),
    retract(SessionId:Head),
    mi_clear_cut_classes(SessionId).

mi_call(retractall(Head), StateIn, StateIn) :-
    get_session_id(SessionId),
    guard_harness_mutation(StateIn, Head),
    guard_not_frozen(SessionId),
    retractall(SessionId:Head),
    mi_clear_cut_classes(SessionId).

%% ============================================================
%% List Predicates - Interpreted for proper state threading
%% ============================================================

%% mi_call(member(X, List), +StateIn, -StateOut)
%% List membership - allows backtracking through list elements
mi_call(member(X, List), StateIn, StateIn) :-
    member(X, List).

%% mi_call(append(A, B, C), +StateIn, -StateOut)
mi_call(append(A, B, C), StateIn, StateIn) :-
    append(A, B, C).

%% mi_call(length(List, Len), +StateIn, -StateOut)
mi_call(length(List, Len), StateIn, StateIn) :-
    length(List, Len).

%% mi_call(nth0(Index, List, Elem), +StateIn, -StateOut)
mi_call(nth0(Index, List, Elem), StateIn, StateIn) :-
    nth0(Index, List, Elem).

%% mi_call(nth1(Index, List, Elem), +StateIn, -StateOut)
mi_call(nth1(Index, List, Elem), StateIn, StateIn) :-
    nth1(Index, List, Elem).

%% mi_call(last(List, Elem), +StateIn, -StateOut)
mi_call(last(List, Elem), StateIn, StateIn) :-
    last(List, Elem).

%% mi_call(reverse(List, Reversed), +StateIn, -StateOut)
mi_call(reverse(List, Reversed), StateIn, StateIn) :-
    reverse(List, Reversed).

%% mi_call(sort(List, Sorted), +StateIn, -StateOut)
mi_call(sort(List, Sorted), StateIn, StateIn) :-
    sort(List, Sorted).

%% mi_call(msort(List, Sorted), +StateIn, -StateOut)
mi_call(msort(List, Sorted), StateIn, StateIn) :-
    msort(List, Sorted).

%% ============================================================
%% Meta-Predicates - Interpreted with proper state threading
%% ============================================================

%% mi_call(include(Goal, List, Included), +StateIn, -StateOut)
%% Filter list keeping elements where Goal succeeds
mi_call(include(Goal, List, Included), StateIn, StateOut) :-
    mi_include(Goal, List, Included, StateIn, StateOut).

mi_include(_, [], [], State, State).
mi_include(Goal, [H|T], Result, StateIn, StateOut) :-
    copy_term(Goal, GoalCopy),
    GoalCopy =.. GoalList,
    append(GoalList, [H], GoalWithArg),
    TestGoal =.. GoalWithArg,
    (   mi_call(TestGoal, StateIn, State1)
    ->  Result = [H|Rest],
        mi_include(Goal, T, Rest, State1, StateOut)
    ;   mi_include(Goal, T, Result, StateIn, StateOut)
    ).

%% mi_call(exclude(Goal, List, Excluded), +StateIn, -StateOut)
%% Filter list removing elements where Goal succeeds
mi_call(exclude(Goal, List, Excluded), StateIn, StateOut) :-
    mi_exclude(Goal, List, Excluded, StateIn, StateOut).

mi_exclude(_, [], [], State, State).
mi_exclude(Goal, [H|T], Result, StateIn, StateOut) :-
    copy_term(Goal, GoalCopy),
    GoalCopy =.. GoalList,
    append(GoalList, [H], GoalWithArg),
    TestGoal =.. GoalWithArg,
    (   mi_call(TestGoal, StateIn, State1)
    ->  mi_exclude(Goal, T, Result, State1, StateOut)
    ;   Result = [H|Rest],
        mi_exclude(Goal, T, Rest, StateIn, StateOut)
    ).

%% mi_call(partition(Goal, List, Included, Excluded), +StateIn, -StateOut)
%% Partition list into elements where Goal succeeds and fails
mi_call(partition(Goal, List, Included, Excluded), StateIn, StateOut) :-
    mi_partition(Goal, List, Included, Excluded, StateIn, StateOut).

mi_partition(_, [], [], [], State, State).
mi_partition(Goal, [H|T], Inc, Exc, StateIn, StateOut) :-
    copy_term(Goal, GoalCopy),
    GoalCopy =.. GoalList,
    append(GoalList, [H], GoalWithArg),
    TestGoal =.. GoalWithArg,
    (   mi_call(TestGoal, StateIn, State1)
    ->  Inc = [H|IncRest],
        mi_partition(Goal, T, IncRest, Exc, State1, StateOut)
    ;   Exc = [H|ExcRest],
        mi_partition(Goal, T, Inc, ExcRest, StateIn, StateOut)
    ).

%% mi_call(forall(Cond, Action), +StateIn, -StateOut)
%% Succeed if for all solutions of Cond, Action succeeds
%% Note: State changes in Action are NOT preserved (bagof semantics)
mi_call(forall(Cond, Action), StateIn, StateIn) :-
    \+ (mi_call(Cond, StateIn, State1), \+ mi_call(Action, State1, _)).

%% mi_call(findall(Template, Goal, List), +StateIn, -StateOut)
%% Collect all solutions - state changes are NOT preserved
mi_call(findall(Template, Goal, List), StateIn, StateIn) :-
    findall(Template, mi_call(Goal, StateIn, _), List).

%% mi_call(bagof(Template, Goal, List), +StateIn, -StateOut)
mi_call(bagof(Template, Goal, List), StateIn, StateIn) :-
    bagof(Template, mi_call(Goal, StateIn, _), List).

%% mi_call(setof(Template, Goal, List), +StateIn, -StateOut)
mi_call(setof(Template, Goal, List), StateIn, StateIn) :-
    setof(Template, mi_call(Goal, StateIn, _), List).

%% mi_call(aggregate_all(Template, Goal, Result), +StateIn, -StateOut)
mi_call(aggregate_all(Template, Goal, Result), StateIn, StateIn) :-
    aggregate_all(Template, mi_call(Goal, StateIn, _), Result).

%% mi_call(maplist(Goal, List), +StateIn, -StateOut)
%% Apply Goal to each element (Goal/1)
mi_call(maplist(Goal, List), StateIn, StateOut) :-
    mi_maplist1(Goal, List, StateIn, StateOut).

mi_maplist1(_, [], State, State).
mi_maplist1(Goal, [H|T], StateIn, StateOut) :-
    copy_term(Goal, GoalCopy),
    GoalCopy =.. GoalList,
    append(GoalList, [H], GoalWithArg),
    CallGoal =.. GoalWithArg,
    mi_call(CallGoal, StateIn, State1),
    mi_maplist1(Goal, T, State1, StateOut).

%% mi_call(maplist(Goal, List1, List2), +StateIn, -StateOut)
%% Apply Goal to pairs of elements (Goal/2)
mi_call(maplist(Goal, List1, List2), StateIn, StateOut) :-
    mi_maplist2(Goal, List1, List2, StateIn, StateOut).

mi_maplist2(_, [], [], State, State).
mi_maplist2(Goal, [H1|T1], [H2|T2], StateIn, StateOut) :-
    copy_term(Goal, GoalCopy),
    GoalCopy =.. GoalList,
    append(GoalList, [H1, H2], GoalWithArgs),
    CallGoal =.. GoalWithArgs,
    mi_call(CallGoal, StateIn, State1),
    mi_maplist2(Goal, T1, T2, State1, StateOut).

%% mi_call(maplist(Goal, L1, L2, L3), +StateIn, -StateOut)
%% Apply Goal to triples of elements (Goal/3)
mi_call(maplist(Goal, L1, L2, L3), StateIn, StateOut) :-
    mi_maplist3(Goal, L1, L2, L3, StateIn, StateOut).

mi_maplist3(_, [], [], [], State, State).
mi_maplist3(Goal, [H1|T1], [H2|T2], [H3|T3], StateIn, StateOut) :-
    copy_term(Goal, GoalCopy),
    GoalCopy =.. GoalList,
    append(GoalList, [H1, H2, H3], GoalWithArgs),
    CallGoal =.. GoalWithArgs,
    mi_call(CallGoal, StateIn, State1),
    mi_maplist3(Goal, T1, T2, T3, State1, StateOut).

%% mi_call(foldl(Goal, List, V0, V), +StateIn, -StateOut)
%% Left fold over list
mi_call(foldl(Goal, List, V0, V), StateIn, StateOut) :-
    mi_foldl(Goal, List, V0, V, StateIn, StateOut).

mi_foldl(_, [], V, V, State, State).
mi_foldl(Goal, [H|T], V0, V, StateIn, StateOut) :-
    copy_term(Goal, GoalCopy),
    GoalCopy =.. GoalList,
    append(GoalList, [H, V0, V1], GoalWithArgs),
    CallGoal =.. GoalWithArgs,
    mi_call(CallGoal, StateIn, State1),
    mi_foldl(Goal, T, V1, V, State1, StateOut).

%% ============================================================
%% Workspace predicates (one definition, every surface)
%% ============================================================
%%
%% These are **real clauses in the session module**, not only meta-interpreter
%% handlers. `read_file/2` in particular has no other definition in this build:
%% without these clauses it exists only as an `mi_call/3` body, so it works from
%% DML but fails from a host query. Installing them makes a host query, `execute`,
%% `/goal` and a nested `task/N` resolve the same predicate.
%%
%% The file-stream primitives live in `system:` (NOT `readutil`, which has no
%% `read_file_to_string/3`). They are module-qualified so a wrapper cannot
%% recurse into itself.
%%
%% Deliberately not here: `open/3`, `close/1`, `read_string/3`, `write/2`. They
%% are imported builtins in the session module and SWI refuses to shadow an
%% imported private predicate, so a workspace-resolving version cannot be
%% installed. `read_file/2` and `write_file/2` are the whole-file API instead.
%%
%% `workspace_predicate_name/1` is the single source of truth; it also keeps the
%% set out of `listing` / `export` / history.

workspace_predicate_name(read_file).
workspace_predicate_name(read_file_to_string).
workspace_predicate_name(write_file).
workspace_predicate_name(append_file).
workspace_predicate_name(exists_file).
workspace_predicate_name(exists_directory).
workspace_predicate_name(directory_files).
workspace_predicate_name(make_directory).
workspace_predicate_name(make_directory_path).
workspace_predicate_name(delete_file).
workspace_predicate_name(delete_directory).
workspace_predicate_name(size_file).
workspace_predicate_name(time_file).
workspace_predicate_name(dict_field).
workspace_predicate_name(dict_field_key).
workspace_predicate_name(json_get).
workspace_predicate_name(json_gets).
workspace_predicate_name(json_put).
workspace_predicate_name(json_text).
workspace_predicate_name(schema_fill).
workspace_predicate_name(pattern).

%% dict_field(+Dict, +Key, -Value) and dict_field(+Dict, +Key, +Default, -Value)
%%
%% Look up a field of a model-produced dict. SWI dicts have *atom* keys and
%% `get_dict/3` is strict: `get_dict("affiliation", D)` raises
%% `type_error(dict-key, affiliation)` rather than failing, and the model varies
%% the spelling (`Name` / `name` / `full_name`). This matches on a normalised
%% atom — any of atom/string, any case, `_`/`-`/space ignored — so
%% `dict_field(D, "affiliation", A)` finds the `affiliation` key.
dict_field(Dict, Key, Value) :-
    is_dict(Dict),
    dict_field_key(Key, Wanted),
    dict_pairs(Dict, _, Pairs),
    member(K-V, Pairs),
    dict_field_key(K, Wanted),
    Value = V.

dict_field(Dict, Key, Default, Value) :-
    (   dict_field(Dict, Key, Found)
    ->  Value = Found
    ;   Value = Default
    ).

%% dict_field_key(+Key, -Normalised): lowercase atom with separators removed.
dict_field_key(Key, Normalised) :-
    (   atom(Key) -> atom_string(Key, Text) ; Text = Key ),
    string_lower(Text, Lower),
    split_string(Lower, " _-", "", Parts),
    atomic_list_concat(Parts, '', Normalised).

%% json_get/3,4, json_gets/3, json_put/4, json_text/2
%%
%% Path access into a model-produced structure, so a nested lookup is one call
%% rather than a chain of dict_field/3. A path is a list of keys and indices, or a
%% string/atom with `.` separators (`"results.0.authors.1.name"`), which is how a
%% JSON path is normally written.
%%
%% A missing path **fails** — it does not throw and does not yield "" — so absence
%% is visible at the call site; json_get/4 supplies a default instead. Key matching
%% is the same tolerant match as dict_field/3 (atom or string, any case,
%% `_`/`-`/space ignored).
json_path_segments(Path, Segments) :-
    (   is_list(Path)
    ->  Segments = Path
    ;   (   atom(Path) -> atom_string(Path, Text) ; Text = Path ),
        split_string(Text, ".", "", RawParts),
        exclude(==(""), RawParts, Parts),
        maplist(json_path_segment, Parts, Segments)
    ).

json_path_segment("*", star) :- !.
json_path_segment(Part, Index) :-
    catch(number_string(N, Part), _, fail),
    integer(N),
    !,
    Index = N.
json_path_segment(Part, Part).

%% json_walk(+Value, +Segments, -Found)
json_walk(Value, [], Value) :- !.
json_walk(Doc, [Index|Rest], Found) :-
    integer(Index),
    is_list(Doc),
    !,
    nth0(Index, Doc, Next),
    json_walk(Next, Rest, Found).
json_walk(Doc, [Key|Rest], Found) :-
    is_dict(Doc),
    dict_field_key(Key, Wanted),
    dict_pairs(Doc, _, Pairs),
    member(K-V, Pairs),
    dict_field_key(K, Wanted),
    json_walk(V, Rest, Found).

json_get(Doc, Path, Value) :-
    json_path_segments(Path, Segments),
    \+ member(star, Segments),
    json_walk(Doc, Segments, Value).

json_get(Doc, Path, Default, Value) :-
    (   json_get(Doc, Path, Found)
    ->  Value = Found
    ;   Value = Default
    ).

%% json_gets/3: `*` maps over a list, collecting the remainder for every element.
%% Nested `*`s flatten, so "results.*.authors.*.name" is a flat list of names.
json_gets(Doc, Path, Values) :-
    json_path_segments(Path, Segments),
    json_collect(Doc, Segments, Values).

json_collect(Value, [], [Value]) :- !.
json_collect(Doc, [star|Rest], Values) :-
    is_list(Doc),
    findall(Collected,
        ( member(Item, Doc), json_collect(Item, Rest, Collected) ),
        Nested),
    append(Nested, Values).
json_collect(Doc, [Seg|Rest], Values) :-
    json_walk_1(Doc, Seg, Next),
    json_collect(Next, Rest, Values).

%% One step of a walk, for the collector (where `star` is handled by the caller).
json_walk_1(Doc, Index, Value) :- integer(Index), is_list(Doc), !, nth0(Index, Doc, Value).
json_walk_1(Doc, Key, Value) :-
    is_dict(Doc),
    dict_field_key(Key, Wanted),
    dict_pairs(Doc, _, Pairs),
    member(K-V, Pairs),
    dict_field_key(K, Wanted),
    Value = V.

%% json_put/4: set a key path. Lists are read-only here — an index path is
%% rejected, because building output is about setting fields, not splicing lists.
json_put(Doc, Path, Value, Updated) :-
    json_path_segments(Path, Segments),
    Segments \== [],
    \+ member(star, Segments),
    % NB: `\+ ( member(S, Segments), integer(S) )`. Writing this as
    % `\+ member(S, Segments), integer(S)` binds S inside the negation, so the
    % whole guard fails for any non-empty path.
    \+ ( member(Seg, Segments), integer(Seg) ),
    json_put_walk(Doc, Segments, Value, Updated).

json_put_walk(_Doc, [], Value, Value) :- !.
json_put_walk(Doc, [Key|Rest], Value, Updated) :-
    is_dict(Doc),
    (   json_walk_1(Doc, Key, Old)
    ->  json_put_walk(Old, Rest, Value, NewValue)
    ;   json_put_walk(_{}, Rest, Value, NewValue)
    ),
    dict_field_key(Key, Key0),
    put_dict(Key0, Doc, NewValue, Updated).

%% json_text(+Dict, -Text): compact JSON. For layout or streaming use
%% json_write_dict/3 from library(http/json).
json_text(Dict, Text) :- atom_json_dict(Text, Dict, []).

%% pattern(+Template, ?Text, ?Bindings)
%%
%% One syntax for building a string and for parsing it. Literal text matches
%% exactly, and `$Name` marks a slot; the direction follows from what is bound:
%%
%%   pattern("Name: $Name, age: $Age", Text, [name="Ada", age=36])   % build
%%   pattern("Name: $Name, age: $Age", "Name: Ada, age: 36", B)      % parse
%%   pattern("DOI: $Doi:doi", Text, [doi=D])                         % typed slot
%%
%% `$` is the marker rather than `{…}` so a template can contain JSON or any other
%% brace-bearing text verbatim, and so it never collides with the `{Var}`
%% interpolation used in task/N descriptions. `$$` is a literal dollar.
%%
%% A template must be anchored by literal text: two slots separated only by nothing
%% (`"$A$B"`) is rejected, rather than resolved arbitrarily. On parse a slot
%% consumes up to the next literal, so the literals decide the split.
pattern(Template, Text, Bindings) :-
    pattern_tokens(Template, Tokens),
    (   var(Text)
    ->  pattern_build(Tokens, Bindings, Text)
    ;   pattern_parse(Tokens, Text, Bindings)
    ).

%% pattern_tokens(+Template, -Tokens): [lit(CharList)|slot(NameChars, TypeChars)]
pattern_tokens(Template, Tokens) :-
    (   atom(Template) -> atom_string(Template, Text) ; Text = Template ),
    string_chars(Text, Chars),
    pattern_scan(Chars, [], Tokens),
    pattern_check_anchored(Tokens).

pattern_scan([], Acc, [lit(Text)]) :-
    !,
    reverse(Acc, Text).
pattern_scan(['$', '$' | Rest], Acc, Tokens) :-
    !,
    pattern_scan(Rest, ['$' | Acc], Tokens).
pattern_scan(['$' | Rest], Acc, Tokens) :-
    !,
    pattern_take_name(Rest, NameChars, Rest1),
    NameChars \== [],
    atom_chars(Name, NameChars),
    (   Rest1 = [':' | Rest2],
        pattern_take_name(Rest2, TypeChars, Rest3),
        TypeChars \== []
    ->  atom_chars(Type, TypeChars)
    ;   Rest3 = Rest1, Type = none
    ),
    reverse(Acc, Text),
    Tokens = [lit(Text), slot(Name, Type) | More],
    pattern_scan(Rest3, [], More).
pattern_scan([C | Rest], Acc, Tokens) :-
    pattern_scan(Rest, [C | Acc], Tokens).

%% A slot name is a run of characters that are not a template delimiter. Scanning by
%% delimiter rather than by `char_type(C, alnum)` avoids depending on a ctypes
%% predicate that is not guaranteed in this build.
pattern_take_name([C | Rest], [C | More], Left) :-
    \+ pattern_delimiter(C),
    !,
    pattern_take_name(Rest, More, Left).
pattern_take_name(Rest, [], Rest).

pattern_delimiter(' ').  pattern_delimiter('\t'). pattern_delimiter('\n').
pattern_delimiter(':').  pattern_delimiter(',').  pattern_delimiter('.').
pattern_delimiter(')').  pattern_delimiter(']').  pattern_delimiter('}').
pattern_delimiter('$').  pattern_delimiter('-').  pattern_delimiter('/').
pattern_delimiter('=').  pattern_delimiter('\'').

%% Two slots with nothing between them cannot be told apart on parse.
pattern_check_anchored(Tokens) :-
    pattern_adjacent_slots(Tokens, A, B),
    !,
    format(atom(Msg),
        'pattern: slots "~w" and "~w" are adjacent with no literal between them, so the split is ambiguous',
        [A, B]),
    throw(error(domain_error(pattern_unanchored, Msg), pattern_tokens/2)).
pattern_check_anchored(_).

pattern_adjacent_slots([slot(A, _), lit([]), slot(B, _) | _], A, B) :- !.
pattern_adjacent_slots([_ | Rest], A, B) :- pattern_adjacent_slots(Rest, A, B).

%% pattern_build(+Tokens, +Bindings, -Text)
pattern_build(Tokens, Bindings, Text) :-
    findall(Chars,
        (   member(Token, Tokens),
            pattern_build_token(Token, Bindings, Chars)
        ),
        Parts),
    append(Parts, All),
    string_chars(Text, All).

pattern_build_token(lit(Chars), _, Chars) :- !.
pattern_build_token(slot(Name, Type), Bindings, Chars) :-
    (   member(Name=Value, Bindings)
    ->  true
    ;   member(Key=Value, Bindings), pattern_name(Key, Name)
    ->  true
    ;   format(atom(Msg), 'pattern: no value bound for slot "~w"', [Name]),
        throw(error(uninstantiation_error(Msg), pattern/3))
    ),
    pattern_render(Type, Value, Chars).

pattern_render(none, Value, Chars) :- !, pattern_text_chars(Value, Chars).
pattern_render(Type, Value, Chars) :-
    (   memberchk(Type, [string, text])
    ->  pattern_text_chars(Value, Chars)
    ;   memberchk(Type, [int, integer, number])
    ->  (   number(Value) -> format(string(S), "~w", [Value]) ; S = Value ),
        string_chars(S, Chars)
    ;   format(atom(Msg), 'pattern: unknown slot type "~w"', [Type]),
        throw(error(domain_error(pattern_type, Msg), pattern/3))
    ).

%% Always a char LIST. Returning the string itself here silently corrupted the
%% build: the parts list then held a string among char lists, and the final
%% string_chars/2 failed on a mixed list.
pattern_text_chars(Value, Chars) :-
    (   string(Value) -> string_chars(Value, Chars)
    ;   atom(Value) -> atom_chars(Value, Chars)
    ;   number(Value) -> format(string(S), "~w", [Value]), string_chars(S, Chars)
    ;   format(atom(Msg), 'pattern: cannot render ~w as text', [Value]),
        throw(error(type_error(text, Msg), pattern/3))
    ).

%% pattern_parse(+Tokens, +Text, -Bindings)
pattern_parse(Tokens, Text, Bindings) :-
    % Always a char list: a string here would be one element and the literal
    % matching below would never line up.
    (   string(Text) -> string_chars(Text, Chars)
    ;   atom(Text) -> atom_string(Text, S), string_chars(S, Chars)
    ;   Chars = Text
    ),
    is_list(Chars),
    pattern_match(Tokens, Chars, Bindings).

pattern_match([], [], []) :- !.
pattern_match([lit(Lit)], Rest, []) :-
    !,
    append(Lit, [], Rest).
pattern_match([lit(Lit), slot(Name, Type) | More], Chars, [Name=Value | Bindings]) :-
    append(Lit, Rest0, Chars),
    !,
    (   More = [lit(Next) | _], Next \== []
    ->  append(Taken, After, Rest0),
        append(Next, _, After)
    ;   Taken = Rest0,
        After = []
    ),
    pattern_capture(Type, Taken, Value),
    pattern_match(More, After, Bindings).

pattern_capture(none, Chars, Value) :- !, string_chars(Value, Chars).
pattern_capture(Type, Chars, Value) :-
    (   memberchk(Type, [string, text])
    ->  string_chars(Value, Chars)
    ;   memberchk(Type, [int, integer])
    ->  (   catch(number_codes(N, Chars), _, fail), integer(N)
        ->  Value = N
        ;   format(atom(Msg), 'pattern: "~s" is not an integer', [Chars]),
            throw(error(syntax_error(Msg), pattern/3))
        )
    ;   memberchk(Type, [number])
    ->  (   catch(number_codes(N, Chars), _, fail)
        ->  Value = N
        ;   format(atom(Msg), 'pattern: "~s" is not a number', [Chars]),
            throw(error(syntax_error(Msg), pattern/3))
        )
    ;   format(atom(Msg), 'pattern: unknown slot type "~w"', [Type]),
        throw(error(domain_error(pattern_type, Msg), pattern/3))
    ).

%% pattern_name(+Key, +Name): compare a template slot name with a binding key the
%% way dict_field does — atom or string, any case, separators ignored.
pattern_name(Key, Name) :-
    pattern_normalise(Key, A),
    pattern_normalise(Name, B),
    A == B.

pattern_normalise(Value, Normalised) :-
    (   atom(Value) -> atom_string(Value, Text) ; Text = Value ),
    string_lower(Text, Lower),
    split_string(Lower, " _-", "", Parts),
    atomic_list_concat(Parts, '', Normalised).

%% read_workspace_file(+SessionId, +File, -Content)
%%
%% `read_file_to_string/3` goes through SWI's `absolute_file_name/2`, which
%% resolves differently inside an `execute` frame and can turn
%% `/workspace/foo` into `/home/foo` (or a basename under another cwd).  The
%% mounted FS accepts the absolute path through open/4, so read it explicitly
%% and join the lines.  Relative paths are anchored at the session workspace.
read_workspace_file(SessionId, File, Content) :-
    deepclause_mi:workspace_read_path(SessionId, File, Path),
    setup_call_cleanup(
        open(Path, read, Stream, [encoding(utf8)]),
        deepclause_mi:read_workspace_chars(Stream, Chars),
        close(Stream)
    ),
    string_chars(Content, Chars).

workspace_read_path(_SessionId, File, Path) :-
    (   string(File)
    ->  Text = File
    ;   atom(File)
    ->  atom_string(File, Text)
    ;   throw(error(type_error(file_name, File), context(read_workspace_file/3, _)))
    ),
    (   sub_string(Text, 0, 1, _, "/")
    ->  Path = Text
    ;   atomic_list_concat(['/workspace/', Text], '', Path)
    ).

read_workspace_chars(Stream, [Char|Chars]) :-
    get_char(Stream, Char),
    Char \== end_of_file,
    !,
    deepclause_mi:read_workspace_chars(Stream, Chars).
read_workspace_chars(_, []).

%% repl_inject_workspace_predicates(+SessionId)
%% Idempotent: assertz/1 the same clauses twice is harmless (a duplicate clause
%% yields the same solution once? no - it yields twice), so clear first.
repl_inject_workspace_predicates(SessionId) :-
    forall(( workspace_predicate_name(Name), between(0, 5, Arity) ),
        catch(abolish(SessionId:Name/Arity), _, true)),
    forall(workspace_predicate_clause(SessionId, Clause),
        catch(assertz(Clause), _, true)).

workspace_predicate_clause(S, (S:read_file(F, C) :-
    deepclause_mi:read_workspace_file(S, F, C))).
workspace_predicate_clause(S, (S:read_file_to_string(F, C, _O) :-
    deepclause_mi:read_workspace_file(S, F, C))).
workspace_predicate_clause(S, (S:write_file(F, C) :-
    system:open(F, write, St), system:write(St, C), system:close(St))).
workspace_predicate_clause(S, (S:append_file(F, C) :-
    system:open(F, append, St), system:write(St, C), system:close(St))).
workspace_predicate_clause(S, (S:exists_file(F) :-
    system:exists_file(F))).
workspace_predicate_clause(S, (S:exists_directory(D) :-
    system:exists_directory(D))).
workspace_predicate_clause(S, (S:directory_files(D, L) :-
    system:directory_files(D, L))).
workspace_predicate_clause(S, (S:make_directory(D) :-
    system:make_directory(D))).
workspace_predicate_clause(S, (S:make_directory_path(D) :-
    system:make_directory_path(D))).
workspace_predicate_clause(S, (S:delete_file(F) :-
    system:delete_file(F))).
workspace_predicate_clause(S, (S:delete_directory(D) :-
    system:delete_directory(D))).
workspace_predicate_clause(S, (S:size_file(F, Sz) :-
    system:size_file(F, Sz))).
workspace_predicate_clause(S, (S:dict_field(D, K, V) :- deepclause_mi:dict_field(D, K, V))).
workspace_predicate_clause(S, (S:dict_field(D, K, Def, V) :- deepclause_mi:dict_field(D, K, Def, V))).
workspace_predicate_clause(S, (S:dict_field_key(K, N) :- deepclause_mi:dict_field_key(K, N))).
workspace_predicate_clause(S, (S:json_get(D, P, V) :- deepclause_mi:json_get(D, P, V))).
workspace_predicate_clause(S, (S:json_get(D, P, Def, V) :- deepclause_mi:json_get(D, P, Def, V))).
workspace_predicate_clause(S, (S:json_gets(D, P, Vs) :- deepclause_mi:json_gets(D, P, Vs))).
workspace_predicate_clause(S, (S:json_put(D, P, V, D2) :- deepclause_mi:json_put(D, P, V, D2))).
workspace_predicate_clause(S, (S:json_text(D, T) :- deepclause_mi:json_text(D, T))).
workspace_predicate_clause(S, (S:schema_fill(N, V, F) :-
    deepclause_mi:schema_fields_of(S, N, Fields), deepclause_mi:schema_fill_fields(S, Fields, V, F))).
workspace_predicate_clause(S, (S:pattern(T, Text, B) :- deepclause_mi:pattern(T, Text, B))).

workspace_predicate_clause(S, (S:time_file(F, T) :-
    system:time_file(F, T))).

%% ============================================================
%% File I/O - paths resolve against /workspace (see the note above)
%% ============================================================

%% File I/O paths
%% `/workspace` is the host project, mounted by the WASM filesystem (NODEFS);
%% its working directory is set to /workspace, so a relative path and a
%% `/workspace/...` path name the same file. Every other absolute path is the
%% ephemeral in-memory VM filesystem, not the host. There is no rewriting
%% layer any more: the mount is the boundary.

%% mi_call(consult(File), +StateIn, -StateOut)
%% Load Prolog clauses from a file into the current session module
%% This is a DML-specific implementation that reads from /workspace
mi_call(consult(File), StateIn, StateIn) :-
    !,
    get_session_id(SessionId),
    guard_not_frozen(SessionId),
    read_workspace_file(SessionId, File, Code),
    consult_string(Code, SessionId).

mi_call(use_module(Module), StateIn, StateIn) :-
    !,
    get_session_id(SessionId),
    process_use_module_directive(Module, SessionId).

mi_call(use_module(Module, Exports), StateIn, StateIn) :-
    !,
    get_session_id(SessionId),
    process_use_module_directive(Module, Exports, SessionId).

%% mi_call([File], +StateIn, -StateOut)
%% Alternative consult syntax: [file]
mi_call([File], StateIn, StateOut) :-
    !,
    mi_call(consult(File), StateIn, StateOut).

%% mi_call([File|Files], +StateIn, -StateOut)
%% Consult multiple files: [file1, file2, ...]
mi_call([File|Files], StateIn, StateOut) :-
    !,
    mi_call(consult(File), StateIn, State1),
    mi_call(Files, State1, StateOut).

%% consult_string(+Code, +SessionId)
%% Parse Prolog code from a string and assert clauses into the session module
consult_string(Code, SessionId) :-
    open_string(Code, Stream),
    consult_clauses(Stream, SessionId),
    close(Stream).

%% consult_clauses(+Stream, +SessionId)
%% Read and assert all clauses from a stream
consult_clauses(Stream, SessionId) :-
    read_term(Stream, Term, [module(SessionId), variable_names(Bindings)]),
    (   Term == end_of_file
    ->  install_builtin_tools(SessionId)
    ;   preprocess_loaded_term(Term, Bindings, PreparedTerms),
        forall(member(PreparedTerm, PreparedTerms), consult_process_term(PreparedTerm, SessionId)),
        consult_clauses(Stream, SessionId)
    ).

%% consult_process_term(+Term, +SessionId)
%% Process a single term read during consult. Reserved-name definitions are
%% refused so consulted files cannot shadow the REPL control surface.
consult_process_term(Term, _SessionId) :-
    repl_reserved_clause(Term),
    !,
    throw(error(permission_error(modify, reserved_name, Term),
                context(consult_process_term/2, 'reserved predicate'))).

consult_process_term(:-(Directive), SessionId) :-
    % Handle directives - route through mi_call so custom predicates like consult/1 work
    !,
    catch(
        (   is_mi_special_predicate(Directive)
        ->  mi_call(Directive, [], _)  % Use MI for special predicates
        ;   call(SessionId:Directive)   % Regular call for others
        ),
        Error,
        format(user_error, "Warning: directive failed: ~w~n", [Error])
    ).

%% Handle tool/2 with description: tool(Head, Description) :- Body
consult_process_term((tool(ToolHead, Description) :- Body), SessionId) :-
    !,
    extract_tool_schema(ToolHead, Description, ToolName, Schema),
    assertz(session_user_tools(SessionId, ToolName)),
    assertz(session_user_tool_schema(SessionId, ToolName, Schema)),
    format_tool_source(ToolHead, Description, Body, SourceCode),
    assertz(SessionId:tool_source(ToolName, SourceCode)),
    assertz(SessionId:(tool(ToolHead) :- Body)).

%% Handle tool/1 without description: tool(Head) :- Body
consult_process_term((tool(ToolHead) :- Body), SessionId) :-
    !,
    extract_tool_schema(ToolHead, none, ToolName, Schema),
    assertz(session_user_tools(SessionId, ToolName)),
    assertz(session_user_tool_schema(SessionId, ToolName, Schema)),
    format_tool_source(ToolHead, none, Body, SourceCode),
    assertz(SessionId:tool_source(ToolName, SourceCode)),
    assertz(SessionId:(tool(ToolHead) :- Body)).

consult_process_term((Head :- Body), SessionId) :-
    % Expand dict dot-notation, then assert
    !,
    (catch(expand_dict_dots(Body, ExpandedBody), _, fail) -> true ; ExpandedBody = Body),
    assertz(SessionId:(Head :- ExpandedBody)).

consult_process_term(Head, SessionId) :-
    % Assert a fact
    assertz(SessionId:Head).

%% mi_call(read_file_to_string(File, Content, Options), +StateIn, -StateOut)
mi_call(read_file_to_string(File, Content, _Options), StateIn, StateIn) :-
    !,
    get_session_id(SessionId),
    read_workspace_file(SessionId, File, Content).

%% mi_call(read_file(File, Content), +StateIn, -StateOut)
%% Simplified version without options
mi_call(read_file(File, Content), StateIn, StateIn) :-
    !,
    get_session_id(SessionId),
    read_workspace_file(SessionId, File, Content).

%% mi_call(write_file(File, Content), +StateIn, -StateOut)
%% Write string content to a file
mi_call(write_file(File, Content), StateIn, StateIn) :-
    !,
    open(File, write, Stream),
    write(Stream, Content),
    close(Stream).

%% mi_call(append_file(File, Content), +StateIn, -StateOut)
%% Append string content to a file
mi_call(append_file(File, Content), StateIn, StateIn) :-
    !,
    open(File, append, Stream),
    write(Stream, Content),
    close(Stream).

%% mi_call(open(File, Mode, Stream), +StateIn, -StateOut)
%% Open a file for reading/writing
mi_call(open(File, Mode, Stream), StateIn, StateIn) :-
    !,
    open(File, Mode, Stream),
    % A stream is not serializable, so a suspended session must not be holding
    % one. Track it here and `suspend/1` refuses while the ledger is non-empty.
    acquire_resource(file(File, Stream)).

%% mi_call(open(File, Mode, Stream, Options), +StateIn, -StateOut)
mi_call(open(File, Mode, Stream, Options), StateIn, StateIn) :-
    !,
    open(File, Mode, Stream, Options),
    acquire_resource(file(File, Stream)).

%% mi_call(close(Stream), +StateIn, -StateOut)
mi_call(close(Stream), StateIn, StateIn) :-
    !,
    release_resources(file(_, Stream)),
    close(Stream).

%% mi_call(write(Stream, Content), +StateIn, -StateOut)
mi_call(write(Stream, Content), StateIn, StateIn) :-
    !,
    write(Stream, Content).

%% mi_call(exists_file(File), +StateIn, -StateOut)
mi_call(exists_file(File), StateIn, StateIn) :-
    !,
    exists_file(File).

%% mi_call(exists_directory(Dir), +StateIn, -StateOut)
mi_call(exists_directory(Dir), StateIn, StateIn) :-
    !,
    exists_directory(Dir).

%% mi_call(directory_files(Dir, Files), +StateIn, -StateOut)
mi_call(directory_files(Dir, Files), StateIn, StateIn) :-
    !,
    directory_files(Dir, Files).

%% mi_call(make_directory(Dir), +StateIn, -StateOut)
mi_call(make_directory(Dir), StateIn, StateIn) :-
    !,
    make_directory(Dir).

%% mi_call(make_directory_path(Dir), +StateIn, -StateOut)
mi_call(make_directory_path(Dir), StateIn, StateIn) :-
    !,
    make_directory_path(Dir).

%% mi_call(delete_file(File), +StateIn, -StateOut)
mi_call(delete_file(File), StateIn, StateIn) :-
    !,
    delete_file(File).

%% mi_call(delete_directory(Dir), +StateIn, -StateOut)
mi_call(delete_directory(Dir), StateIn, StateIn) :-
    !,
    delete_directory(Dir).

%% mi_call(size_file(File, Size), +StateIn, -StateOut)
%% size_file/2 is a plain SWI builtin, so it would otherwise resolve `File`
%% against the WASM process cwd (not the workspace) and demand `/workspace/...`.
mi_call(size_file(File, Size), StateIn, StateIn) :-
    !,
    size_file(File, Size).

%% mi_call(time_file(File, Time), +StateIn, -StateOut)
%% Modifications time (seconds since epoch); same workspace-relative rule as
%% size_file/2.
mi_call(time_file(File, Time), StateIn, StateIn) :-
    !,
    time_file(File, Time).

%% ============================================================
%% Catch/Throw - STATE THREADED
%% ============================================================

%% mi_call(catch(Goal, Catcher, Recovery), +StateIn, -StateOut)
mi_call(catch(Goal, Catcher, Recovery), StateIn, StateOut) :-
    catch(
        mi_call(Goal, StateIn, StateOut),
        Catcher,
        mi_call(Recovery, StateIn, StateOut)
    ).

%% mi_call(throw(Error), +StateIn, -StateOut)
mi_call(throw(Error), _StateIn, _StateOut) :-
    !,
    throw(Error).

%% ============================================================
%% DCG Helpers
%% ============================================================

%% phrase/2 and phrase/3 must run in the session module so they can resolve
%% grammar predicates asserted from the current DML source.
mi_call(phrase(Grammar, Input), StateIn, StateIn) :-
    !,
    get_session_id(SessionId),
    call(SessionId:phrase(Grammar, Input)).

mi_call(phrase(Grammar, Input, Rest), StateIn, StateIn) :-
    !,
    get_session_id(SessionId),
    call(SessionId:phrase(Grammar, Input, Rest)).

%% ============================================================
%% Module-Qualified Goals
%% ============================================================

%% mi_call(Module:Goal, +StateIn, -StateOut)
%% Module-qualified goals - handle special predicates and user-defined predicates

mi_call(Module:phrase(Grammar, Input), StateIn, StateIn) :-
    !,
    call(Module:phrase(Grammar, Input)).

mi_call(Module:phrase(Grammar, Input, Rest), StateIn, StateIn) :-
    !,
    call(Module:phrase(Grammar, Input, Rest)).

% First check if the unqualified Goal is a special MI predicate - if so, handle it directly
mi_call(_Module:Goal, StateIn, StateOut) :-
    is_mi_special_predicate(Goal),
    !,
    mi_call(Goal, StateIn, StateOut).

% A goal qualified with a module other than the session's runs natively. Its
% body must resolve its own unqualified helpers in *its* module: interpreting it
% here called `interp_json/2` (and any other helper) as `deepclause_mi:…`.
% Session-qualified goals still need the interpreter so task/N and exec/2 work.
mi_call(Module:Goal, StateIn, StateOut) :-
    is_harness_module(Module),
    !,
    mi_call_harness_goal(Module, Goal, StateIn, StateOut).

mi_call(Module:Goal, StateIn, StateIn) :-
    external_callable_module(Module),
    !,
    call(Module:Goal).

%% external_callable_module(+Module)
%% Modules whose predicates must run natively rather than be re-interpreted
%% here. Deliberately a whitelist: a session module (a generated `repl_*`) must
%% keep going through the interpreter, or `task/N` and `exec/2` inside a
%% qualified goal would not be intercepted.
external_callable_module(deepclause_strings).
external_callable_module(deepclause_memory).
external_callable_module(deepclause_analysis).
external_callable_module(json).
external_callable_module(clpfd).
external_callable_module(clpr).
external_callable_module(clpq).
external_callable_module(lists).
external_callable_module(apply).
external_callable_module(system).
external_callable_module(user).

% For regular module-qualified goals, use clause/2 for backtracking
mi_call(Module:Goal, StateIn, StateOut) :-
    predicate_property(Module:Goal, defined),
    !,  % CUT: If predicate is defined, don't fallback to call/1
    % Now try clause/2 for rules, allowing backtracking through clauses
    clause(Module:Goal, Body),
    (   Body == true
    ->  StateOut = StateIn  % Fact - succeed with state unchanged
    ;   mi_call(Body, StateIn, StateOut)
    ).

mi_call(Module:Goal, StateIn, StateIn) :-
    % Fallback for built-ins only (predicate is NOT defined in module)
    call(Module:Goal).

%% ============================================================
%% Built-in and User-Defined Predicates
%% ============================================================

%% is_mi_special_predicate(+Goal)
%% Check if Goal is a special predicate handled by dedicated mi_call clauses
is_mi_special_predicate(answer(_)).
is_mi_special_predicate(output(_)).
is_mi_special_predicate(yield(_)).
is_mi_special_predicate(log(_)).
is_mi_special_predicate(system(_)).
is_mi_special_predicate(user(_)).  %% Add user message to context
is_mi_special_predicate(read_media(_,_)).
is_mi_special_predicate(attach_media(_)).
is_mi_special_predicate(save_image(_,_)).
is_mi_special_predicate(task(_)).
is_mi_special_predicate(task(_,_)).
is_mi_special_predicate(task(_,_,_)).
is_mi_special_predicate(task(_,_,_,_)).
is_mi_special_predicate(task(_,_,_,_,_)).
is_mi_special_predicate(task_named(_,_,_)).   %% Transformed form of task/N
is_mi_special_predicate(sample_token(_,_)).
is_mi_special_predicate(sample_token(_,_,_)).
is_mi_special_predicate(exec(_,_)).
is_mi_special_predicate(run_script(_,_,_)).
is_mi_special_predicate(spawn(_,_)).
is_mi_special_predicate(spawn_opt(_,_,_)).
is_mi_special_predicate(agent_self(_)).
is_mi_special_predicate(agent_post(_,_,_)).
is_mi_special_predicate(agent_send(_,_,_)).
is_mi_special_predicate(run_workflow(_,_,_)).
is_mi_special_predicate(agent_recipients(_)).
is_mi_special_predicate(agent_broadcast(_,_)).
is_mi_special_predicate(self(_)).
is_mi_special_predicate(send(_,_)).
is_mi_special_predicate(receive(_)).
is_mi_special_predicate(receive(_,_)).
is_mi_special_predicate(receive_match(_,_,_)).
is_mi_special_predicate(exit(_)).
is_mi_special_predicate(exit(_,_)).
is_mi_special_predicate(process_info(_,_)).
is_mi_special_predicate(register(_,_)).
is_mi_special_predicate(whereis(_,_)).
is_mi_special_predicate(sleep(_)).
is_mi_special_predicate(make_ref(_)).
is_mi_special_predicate(now_ms(_)).
is_mi_special_predicate(zone_offset(_,_,_)).
is_mi_special_predicate(display_media(_,_)).
is_mi_special_predicate(display_html(_,_)).
is_mi_special_predicate(zone_date_time(_,_,_)).
is_mi_special_predicate(local_date_time(_,_)).
is_mi_special_predicate(serve(_,_)).
is_mi_special_predicate(serve(_,_,_)).
is_mi_special_predicate(service_cast(_,_)).
is_mi_special_predicate(service_call(_,_,_)).
is_mi_special_predicate(service_call(_,_,_,_)).
is_mi_special_predicate(swarm(_,_,_)).
is_mi_special_predicate(swarm(_,_,_,_)).
is_mi_special_predicate(pmap(_,_,_)).
is_mi_special_predicate(wait(_)).
is_mi_special_predicate(wait(_,_)).
is_mi_special_predicate(param(_,_)).
is_mi_special_predicate(param(_,_,_)).
%% Forms (docs/DML_FORMS.md)
is_mi_special_predicate(form(_,_)).
is_mi_special_predicate(form_update(_,_)).
is_mi_special_predicate(form_errors(_,_)).
is_mi_special_predicate(await_form(_,_)).
is_mi_special_predicate(await_form(_,_,_)).
is_mi_special_predicate(close_form(_)).
%% Prompt predicates (like task but with fresh memory)
is_mi_special_predicate(prompt(_)).
is_mi_special_predicate(prompt(_,_)).
is_mi_special_predicate(prompt(_,_,_)).
is_mi_special_predicate(prompt(_,_,_,_)).
is_mi_special_predicate(prompt_named(_,_,_)). %% Transformed form of prompt/N
is_mi_special_predicate(llm(_,_)).
%% Tool scoping predicates
is_mi_special_predicate(with_tools(_,_)).
is_mi_special_predicate(with_fresh_memory(_)).
is_mi_special_predicate(without_tools(_,_)).
%% Reasoning effort scoping
is_mi_special_predicate(with_reasoning(_,_)).
is_mi_special_predicate(with_model(_,_)).
%% Recipe context scoping
is_mi_special_predicate(with_recipe(_,_)).
%% Semantic judgment predicates
is_mi_special_predicate(judge(_,_)).
is_mi_special_predicate(choose(_,_,_,_)).
is_mi_special_predicate(rate(_,_,_,_)).
is_mi_special_predicate(verify(_,_,_)).
is_mi_special_predicate(probability(_,_,_)).
is_mi_special_predicate(holds(_,_)).
is_mi_special_predicate(holds(_,_,_)).
is_mi_special_predicate(with_judgment(_,_)).
is_mi_special_predicate(require_judgment(_,_)).
%% Context stack management
is_mi_special_predicate(get_memory(_)).
is_mi_special_predicate(format(_,_)).
is_mi_special_predicate(writeln(_)).
is_mi_special_predicate(write(_)).
is_mi_special_predicate(suspend(_)).
is_mi_special_predicate(input(_,_)).
%% Conversation (docs/DML_CONVERSATION.md)
is_mi_special_predicate(input(_)).
is_mi_special_predicate(chat(_)).
is_mi_special_predicate(chat(_,_)).
is_mi_special_predicate(next(_)).
is_mi_special_predicate(call(_)).
is_mi_special_predicate(call(_,_)).
is_mi_special_predicate(call(_,_,_)).
is_mi_special_predicate(call(_,_,_,_)).
is_mi_special_predicate(once(_)).
is_mi_special_predicate(ignore(_)).
is_mi_special_predicate(not(_)).
is_mi_special_predicate(push_context).
is_mi_special_predicate(push_context(_)).
is_mi_special_predicate(pop_context).
is_mi_special_predicate(clear_memory).
%% Control flow
is_mi_special_predicate((_,_)).
is_mi_special_predicate((_;_)).
is_mi_special_predicate((_->_)).
is_mi_special_predicate((_->_;_)).
is_mi_special_predicate(\+(_)).
is_mi_special_predicate(catch(_,_,_)).
is_mi_special_predicate(throw(_)).
is_mi_special_predicate(!).
is_mi_special_predicate('$dc_cut_flag').
is_mi_special_predicate('$dc_cut_commit'(_)).
is_mi_special_predicate('$dc_cut_guard'(_)).
is_mi_special_predicate('$dc_cut_scope'(_)).
is_mi_special_predicate(true).
is_mi_special_predicate(fail).
is_mi_special_predicate(false).
is_mi_special_predicate(assertz(_)).
is_mi_special_predicate(asserta(_)).
is_mi_special_predicate(retract(_)).
is_mi_special_predicate(retractall(_)).
is_mi_special_predicate(_:_).
%% List predicates
is_mi_special_predicate(member(_,_)).
is_mi_special_predicate(append(_,_,_)).
is_mi_special_predicate(length(_,_)).
is_mi_special_predicate(nth0(_,_,_)).
is_mi_special_predicate(nth1(_,_,_)).
is_mi_special_predicate(last(_,_)).
is_mi_special_predicate(reverse(_,_)).
is_mi_special_predicate(sort(_,_)).
is_mi_special_predicate(msort(_,_)).
%% Meta-predicates
is_mi_special_predicate(include(_,_,_)).
is_mi_special_predicate(exclude(_,_,_)).
is_mi_special_predicate(partition(_,_,_,_)).
is_mi_special_predicate(forall(_,_)).
is_mi_special_predicate(findall(_,_,_)).
is_mi_special_predicate(bagof(_,_,_)).
is_mi_special_predicate(setof(_,_,_)).
is_mi_special_predicate(aggregate_all(_,_,_)).
is_mi_special_predicate(maplist(_,_)).
is_mi_special_predicate(maplist(_,_,_)).
is_mi_special_predicate(maplist(_,_,_,_)).
is_mi_special_predicate(foldl(_,_,_,_)).
%% DCG predicates
is_mi_special_predicate(phrase(_,_)).
is_mi_special_predicate(phrase(_,_,_)).
%% File I/O predicates
is_mi_special_predicate(read_file_to_string(_,_,_)).
is_mi_special_predicate(read_file(_,_)).
is_mi_special_predicate(write_file(_,_)).
is_mi_special_predicate(append_file(_,_)).
is_mi_special_predicate(open(_,_,_)).
is_mi_special_predicate(close(_)).
is_mi_special_predicate(read_string(_,_,_)).
is_mi_special_predicate(write(_,_)).
is_mi_special_predicate(exists_file(_)).
is_mi_special_predicate(size_file(_,_)).
is_mi_special_predicate(time_file(_,_)).
is_mi_special_predicate(exists_directory(_)).
is_mi_special_predicate(directory_files(_,_)).
is_mi_special_predicate(make_directory(_)).
is_mi_special_predicate(make_directory_path(_)).
is_mi_special_predicate(delete_file(_)).
is_mi_special_predicate(delete_directory(_)).
%% Consult and module predicates
is_mi_special_predicate(consult(_)).
is_mi_special_predicate(use_module(_)).
is_mi_special_predicate(use_module(_,_)).
is_mi_special_predicate([_]).
is_mi_special_predicate([_|_]).

%% mi_call(call(Goal), +StateIn, -StateOut)
%% Route call/1 through the meta-interpreter so backtracking and the
%% reserved-predicate guard apply (a bare call/repl_* would bypass them).
mi_call(call(Goal), StateIn, StateOut) :-
    guard_reserved_goal(Goal, StateIn),
    !,
    mi_call(Goal, StateIn, StateOut).

%% mi_call(call(Closure, Extra...), +StateIn, -StateOut)
%% call/2..4 must also route through the meta-interpreter; otherwise a wrapped
%% task/prompt/exec runs in raw Prolog, where task_named/3 does not exist.
mi_call(call(Goal, A), StateIn, StateOut) :-
    !,
    extend_callable(Goal, [A], Callable),
    mi_call(call(Callable), StateIn, StateOut).

mi_call(call(Goal, A, B), StateIn, StateOut) :-
    !,
    extend_callable(Goal, [A, B], Callable),
    mi_call(call(Callable), StateIn, StateOut).

mi_call(call(Goal, A, B, C), StateIn, StateOut) :-
    !,
    extend_callable(Goal, [A, B, C], Callable),
    mi_call(call(Callable), StateIn, StateOut).

%% extend_callable(+Closure, +ExtraArgs, -Callable)
extend_callable(Closure, Extra, Callable) :-
    Closure =.. List,
    append(List, Extra, Extended),
    Callable =.. Extended.

%% mi_call(once(Goal), +StateIn, -StateOut)
%% once/1 must route through the meta-interpreter. As a plain builtin it would
%% run Goal in raw Prolog, so a wrapped task/prompt/exec fails with
%% task_named/3 undefined. Commits to the first solution of Goal, like once/1.
mi_call(once(Goal), StateIn, StateOut) :-
    !,
    once(mi_call(Goal, StateIn, StateOut)).

%% mi_call(ignore(Goal), +StateIn, -StateOut)
mi_call(ignore(Goal), StateIn, StateOut) :-
    !,
    (   once(mi_call(Goal, StateIn, StateOut0))
    ->  StateOut = StateOut0
    ;   StateOut = StateIn
    ).

%% mi_call(not(Goal), +StateIn, -StateOut)  (alias for \+/1)
mi_call(not(Goal), StateIn, StateIn) :-
    !,
    mi_call(\+(Goal), StateIn, StateIn).

%% Refuse reserved predicates invoked directly in non-meta frames. This is the
%% second of the three-place reserved guard (execute, mi_call, assert/load).
mi_call(Goal, StateIn, _StateOut) :-
    guard_reserved_direct(Goal, StateIn),
    !,
    throw(error(permission_error(execute, reserved_predicate, Goal),
                context(mi_call/3, 'cannot invoke a reserved REPL predicate'))).

%% guard_reserved_goal(+Goal, +StateIn)
%% Throws when Goal names a reserved predicate and the frame is not meta.
guard_reserved_goal(Goal, StateIn) :-
    (   is_dict(StateIn), get_dict(frame_kind, StateIn, meta)
    ->  true
    ;   nonvar(Goal),
        callable(Goal),
        functor(Goal, Name, _),
        repl_reserved_name(Name)
    ->  throw(error(permission_error(execute, reserved_predicate, Name),
                context(mi_call/3, 'cannot invoke a reserved REPL predicate')))
    ;   true
    ).

guard_reserved_direct(Goal, StateIn) :-
    (   is_dict(StateIn), get_dict(frame_kind, StateIn, meta)
    ->  fail
    ;   nonvar(Goal),
        callable(Goal),
        functor(Goal, Name, _),
        repl_reserved_name(Name)
    ).

%% Untransformed task/N and prompt/N (N >= 2) are source-level sugar rewritten
%% to task_named/3 / prompt_named/3 by transform_task_calls/3 at load time.
%% There is no runtime handler for the untransformed form, so it would match no
%% clause and fail silently (looking like an inexplicable "0 solutions"). Fail
%% loudly instead: reaching here means a clause was asserted/run without the
%% load-time preprocessing (assert/assert_many now apply it, so this is a guard).
mi_call(Goal, _StateIn, _StateOut) :-
    compound(Goal),
    functor(Goal, Name, Arity),
    Arity >= 2,
    ( Name == task ; Name == prompt ),
    !,
    throw(error(domain_error(unrewritten_task_form, Goal),
                context(mi_call/3, 'task/N and prompt/N are rewritten at load time (task_named/3, prompt_named/3); preprocess the clause before running it'))).

%% mi_call(Goal, +StateIn, -StateOut)
%% Catch-all for built-in and user-defined predicates
%% MUST NOT match special predicates that have dedicated handlers
mi_call(Goal, StateIn, StateOut) :-
    (   var(Goal)
    ->  throw(error(instantiation_error, mi_call/3))
    ;   true
    ),
    % Skip if this is a special predicate (has dedicated mi_call clause)
    \+ is_mi_special_predicate(Goal),
    consume_gas(StateIn, State1),
    mi_call_dispatch(Goal, State1, StateOut).

%% consume_gas(+StateIn, -StateOut)
%% Decrements gas_remaining if it is >= 0. Throws gas_exhausted if it reaches 0.
consume_gas(StateIn, StateOut) :-
    (   get_dict(gas_remaining, StateIn, Gas)
    ->  (   Gas == 0
        ->  throw(gas_exhausted)
        ;   Gas > 0
        ->  NewGas is Gas - 1,
            StateOut = StateIn.put(gas_remaining, NewGas)
        ;   % Gas is -1 (infinite)
            StateOut = StateIn
        )
    ;   % No gas limit set
        StateOut = StateIn
    ).

%% mi_call_dispatch(+Goal, +StateIn, -StateOut)
%% Dispatch user-defined vs built-in predicates
%% Uses separate clauses instead of if-then-else to preserve backtracking
%%
%% A goal qualified with another module (for example
%% `deepclause_strings:dc_interp_value/2`, which the interpolation rewrite emits)
%% must run natively. Interpreting its body here would resolve *its* unqualified
%% helper calls against this module and fail with `deepclause_mi:helper/2`.
mi_call_dispatch(Goal, StateIn, StateOut) :-
    get_session_id(SessionId),
    nonvar(Goal),
    Goal = Module:Inner,
    atom(Module),
    Module \== SessionId,
    % Only external modules: a session-qualified goal still needs the
    % interpreter so task/N, exec/2 and gas accounting keep working.
    Module \== user,
    !,
    get_depth(StateIn, Depth),
    trace_goal_call(SessionId, Goal, Depth),
    (   call(Module:Inner)
    *-> trace_goal_exit(SessionId, Goal, Depth), StateOut = StateIn
    ;   trace_goal_fail(SessionId, Goal, Depth), fail
    ).

mi_call_dispatch(Goal, StateIn, StateOut) :-
    get_session_id(SessionId),
    callable(Goal),
    predicate_property(SessionId:Goal, defined),
    predicate_property(Goal, built_in),
    !,
    get_depth(StateIn, Depth),
    trace_goal_call(SessionId, Goal, Depth),
    (   call(SessionId:Goal)
    *-> trace_goal_exit(SessionId, Goal, Depth), StateOut = StateIn
    ;   trace_goal_fail(SessionId, Goal, Depth), fail
    ).

mi_call_dispatch(Goal, StateIn, StateOut) :-
    predicate_property(Goal, built_in),
    !,  % Commit: it's built-in, no backtracking needed
    get_session_id(SessionId),
    get_depth(StateIn, Depth),
    trace_goal_call(SessionId, Goal, Depth),
    (   call(Goal)
    *-> trace_goal_exit(SessionId, Goal, Depth), StateOut = StateIn
    ;   trace_goal_fail(SessionId, Goal, Depth), fail
    ).

%% `script_file/2` is a fact annotation, not a helper. Calling it before the
%% fact exists used to fail as `existence_error(procedure, ...)` with no hint.
mi_call_dispatch(script_file(_, _), _StateIn, _StateOut) :-
    get_session_id(SessionId),
    \+ current_predicate(SessionId:script_file/2),
    !,
    throw(error(existence_error(procedure, script_file/2), context(script_file/2,
        'script_file/2 is an annotation, not a helper: declare script_file(Name, "path/to/script.py"), then run it with run_script(Name, Args, Value)'))).

mi_call_dispatch(Goal, StateIn, StateOut) :-
    get_session_id(SessionId),
    callable(Goal),
    predicate_property(SessionId:Goal, defined),
    % If it's a library/imported predicate, call it directly
    (   (predicate_property(SessionId:Goal, imported_from(_)) ; predicate_property(SessionId:Goal, foreign))
    ->  get_depth(StateIn, Depth),
        trace_goal_call(SessionId, Goal, Depth),
        (   call(SessionId:Goal)
        *-> trace_goal_exit(SessionId, Goal, Depth), StateOut = StateIn
        ;   trace_goal_fail(SessionId, Goal, Depth), fail
        )
    ;   % A pure predicate that uses a cut runs natively: interpreting its body
        % would turn `!` into `true` (docs/META_INTERPRETER_CUTS.md), because the
        % cut cannot reach the clause/2 choice point from mi_call/3.
        mi_call_predicate_class(SessionId, Goal, Class),
        get_depth(StateIn, Depth),
        trace_goal_call(SessionId, Goal, Depth),
        (   Class == native
        ->  % Pure predicate with a cut: run the real clauses so `!` is a real
            % Prolog cut (bindings kept, clause committed, scopes honoured).
            (   call(SessionId:Goal)
            *-> trace_goal_exit(SessionId, Goal, Depth), StateOut = StateIn
            ;   trace_goal_fail(SessionId, Goal, Depth), fail
            )
        ;   (   Class == cut
            ->  % Interpreted goal by goal with a lowered cut. Each call gets its
                % own commit marker so the cut can stop later clauses from being
                % tried; the marker must survive backtracking, so it cannot live
                % in the threaded state.
                (   get_dict(call_id, StateIn, OuterCall) -> true ; OuterCall = none ),
                mi_fresh_call_id(CallId),
                call_cleanup(
                    mi_call_clause_loop(SessionId, Goal, Depth, StateIn.put(call_id, CallId),
                                        CallId, true, StateOut0),
                    mi_clear_cut_mark(CallId)
                ),
                StateOut = StateOut0.put(call_id, OuterCall)
            ;   % No cut: the plain interpreter path, unchanged.
                mi_call_clause_loop(SessionId, Goal, Depth, StateIn, none, false, StateOut)
            )
        )
    ).

%% mi_call_clause_loop(+SessionId, +Goal, +Depth, +StateIn, +CallId, +Lower, -StateOut)
%% Enumerate clauses, interpreting each lowered body. Once the call's commit
%% marker is set, later clauses are never tried - that is the cut's second
%% effect, which must survive backtracking and therefore cannot live in the
%% threaded state.
mi_call_clause_loop(SessionId, Goal, Depth, StateIn, CallId, Lower, StateOut) :-
    clause(SessionId:Goal, Body),
    (   CallId \== none,
        mi_cut_done(CallId)
    ->  fail
    ;   (   Lower == true -> mi_lower_cut_body(Body, Lowered) ; Lowered = Body ),
        NewDepth is Depth + 1,
        set_depth(StateIn, NewDepth, State1),
        (   mi_call(Lowered, State1, State2)
        *-> trace_goal_exit(SessionId, Goal, Depth),
            set_depth(State2, Depth, StateOut)
        ;   trace_goal_fail(SessionId, Goal, Depth),
            fail
        )
    ).

%% mi_native_query(+SessionId, +Goal): a pure query containing a cut.
mi_native_query(SessionId, Goal) :-
    term_has_cut(Goal),
    mi_body_is_pure(SessionId, Goal).

%% ============================================================
%% Cut inside user predicates
%%
%% `!` cannot be interpreted faithfully: the interpreted body is executed by
%% mi_call/3, so a cut cannot prune the clause/2 choice point created in
%% mi_call_dispatch/3 (see docs/META_INTERPRETER_CUTS.md). A *pure* predicate
%% that contains a cut is therefore executed natively with call/1, which gives
%% exact Prolog cut semantics: bindings are kept, the clause commits, and
%% \+/1, call/1, findall/3 and if-then-else scope it correctly.
%%
%% "Pure" means: neither the predicate nor anything it calls needs state
%% threading (task/N, prompt/N, llm/2, exec/2, forms, processes, system/1, ...).
%% Such a predicate stays interpreted and its cut is ignored; that restriction
%% is documented. Both decisions are cached per predicate and invalidated
%% whenever the harness changes.
%% ============================================================

%% mi_call_predicate_class(+SessionId, +Goal, -Class)
%%   native      - contains a cut and is pure: run the real clauses
%%   cut         - contains a cut but needs the interpreter: lower the cut
%%   no_cut      - no cut: interpret the body as written
mi_call_predicate_class(SessionId, Goal, Class) :-
    callable(Goal),
    functor(Goal, Name, Arity),
    (   mi_cut_class(SessionId, Name/Arity, Cached)
    ->  Class = Cached
    ;   (   mi_classify_cut_predicate(SessionId, Name/Arity, Class0)
        ->  Class = Class0
        ;   Class = no_cut
        ),
        assertz(mi_cut_class(SessionId, Name/Arity, Class))
    ).

mi_classify_cut_predicate(SessionId, Name/Arity, Class) :-
    functor(Head, Name, Arity),
    findall(Body, clause(SessionId:Head, Body), Bodies),
    Bodies \== [],
    (   member(Body0, Bodies),
        term_has_cut(Body0)
    ->  (   forall(member(Body, Bodies), mi_body_is_pure(SessionId, Body))
        ->  Class = native
        ;   Class = cut
        )
    ;   fail
    ).

%% term_has_cut(+Term): a cut occurs anywhere in the term (conservative).
term_has_cut(Term) :-
    (   Term == !
    ->  true
    ;   compound(Term),
        Term =.. [_|Args],
        member(Arg, Args),
        term_has_cut(Arg)
    ).

mi_body_is_pure(SessionId, Body) :-
    \+ (   sub_term(Goal, Body),
            compound(Goal),
            mi_impure_goal(SessionId, Goal)
        ).

%% A host/model predicate, or a user predicate that (transitively) needs one.
mi_impure_goal(_SessionId, Goal) :-
    is_mi_special_predicate(Goal),
    \+ mi_control_construct(Goal).
mi_impure_goal(SessionId, Goal) :-
    \+ is_mi_special_predicate(Goal),
    predicate_property(SessionId:Goal, defined),
    \+ predicate_property(SessionId:Goal, imported_from(_)),
    \+ predicate_property(SessionId:Goal, foreign),
    functor(Goal, Name, Arity),
    mi_predicate_purity(SessionId, Name/Arity, impure).

mi_predicate_purity(SessionId, Indicator, Purity) :-
    (   mi_purity(SessionId, Indicator, Cached)
    ->  Purity = Cached
    ;   assertz(mi_purity(SessionId, Indicator, in_progress)),
        Indicator = Name/Arity,
        functor(Head, Name, Arity),
        findall(Body, clause(SessionId:Head, Body), Bodies),
        (   Bodies \== [],
            forall(member(Body, Bodies), mi_body_is_pure(SessionId, Body))
        ->  Purity = pure
        ;   Purity = impure
        ),
        retractall(mi_purity(SessionId, Indicator, _)),
        (   Purity == pure -> true ; true ),
        assertz(mi_purity(SessionId, Indicator, Purity))
    ).

%% Control constructs and native-safe builtins are not "impure": they carry no
%% state or are re-implemented natively.
mi_control_construct((_, _)).
mi_control_construct((_; _)).
mi_control_construct((_ -> _)).
mi_control_construct((_ *-> _)).
mi_control_construct((_ *-> _ ; _)).
mi_control_construct(\+(_)).
mi_control_construct(!).
mi_control_construct(true).
mi_control_construct(fail).
mi_control_construct(false).
mi_control_construct(catch(_, _, _)).
mi_control_construct(throw(_)).
mi_control_construct(findall(_, _, _)).
mi_control_construct(bagof(_, _, _)).
mi_control_construct(setof(_, _, _)).
mi_control_construct(aggregate_all(_, _, _)).
mi_control_construct(forall(_, _)).
mi_control_construct(call(_)).
mi_control_construct(call(_, _)).
mi_control_construct(call(_, _, _)).
mi_control_construct(call(_, _, _, _)).
mi_control_construct(once(_)).
mi_control_construct(ignore(_)).
mi_control_construct(not(_)).
mi_control_construct(assertz(_)).
mi_control_construct(asserta(_)).
mi_control_construct(retract(_)).
mi_control_construct(retractall(_)).

%% sub_term(?Sub, +Term): any subterm, including arguments and list elements.
sub_term(Term, Term).
sub_term(Sub, Term) :-
    compound(Term),
    Term =.. [_|Args],
    member(Arg, Args),
    sub_term(Sub, Arg).

%% ============================================================
%% Cut lowering for interpreted predicates
%%
%% A predicate that needs the interpreter (it calls task/N, exec/2, output/1,
%% forms, processes, ...) cannot run natively, so its cuts are compiled away
%% instead:
%%
%%   !            -> '$dc_cut_flag'                 (commit the clause)
%%   (L, !, R)    -> '$dc_cut_commit'(L), R         (once(L), then commit)
%%   (L ; R)      -> ( L' ; '$dc_cut_guard'(R') )   when L may cut
%%   \+ G, call(G), findall(_,G,_), (C->T;E)  ->  the goal keeps its own scope
%%
%% '$dc_cut_commit'(L) is once(L) plus the commit flag, and once/1 is already
%% interpreter-aware, so bindings and the threaded state behave exactly as a
%% real cut. The flag is a non-backtrackable fact per call (mi_cut_done/1): it
%% must survive backtracking, which the threaded state cannot do.
%% ============================================================

%% mi_lower_cut_body(+Body, -Lowered)
mi_lower_cut_body(Body, Lowered) :-
    (   term_has_cut(Body)
    ->  mi_lower_goal(Body, Lowered, _)
    ;   Lowered = Body
    ).

%% mi_lower_goal(+Goal, -Lowered, -HasClauseCut)
mi_lower_goal(!, '$dc_cut_flag', true) :- !.
mi_lower_goal((A, B), Lowered, HasCut) :- !,
    mi_lower_goal(A, A1, CutA),
    mi_lower_goal(B, B1, CutB),
    (   CutA == true
    ->  % The cut is inside A: A1 already commits its own prefix and keeps
        % enumerating after the cut, so do not wrap it again.
        Lowered = (A1, B1)
    ;   CutB == true
    ->  % A cut follows: every goal to its left is committed.
        Lowered = ('$dc_cut_commit'(A1), B1)
    ;   Lowered = (A1, B1)
    ),
    ( CutA == true -> HasCut = true ; HasCut = CutB ).
mi_lower_goal((A ; B), Lowered, HasCut) :- !,
    mi_lower_goal(A, A1, CutA),
    mi_lower_goal(B, B1, CutB),
    (   CutA == true
    ->  Lowered = (A1 ; '$dc_cut_guard'(B1))
    ;   Lowered = (A1 ; B1)
    ),
    ( CutA == true -> HasCut = true ; HasCut = CutB ).
mi_lower_goal((Cond -> Then ; Else), Lowered, HasCut) :- !,
    mi_lower_scope(Cond, C1),
    mi_lower_goal(Then, T1, CutT),
    mi_lower_goal(Else, E1, CutE),
    Lowered = (C1 -> T1 ; E1),
    ( CutT == true -> HasCut = true ; HasCut = CutE ).
mi_lower_goal((Cond -> Then), Lowered, HasCut) :- !,
    mi_lower_scope(Cond, C1),
    mi_lower_goal(Then, T1, CutT),
    Lowered = (C1 -> T1),
    HasCut = CutT.
mi_lower_goal(\+(Goal), \+(G1), false) :- !, mi_lower_scope(Goal, G1).
mi_lower_goal(call(Goal), call(G1), false) :- !, mi_lower_scope(Goal, G1).
mi_lower_goal(call(Goal, A), call(G1, A), false) :- !, mi_lower_scope(Goal, G1).
mi_lower_goal(once(Goal), once(G1), false) :- !, mi_lower_scope(Goal, G1).
mi_lower_goal(ignore(Goal), ignore(G1), false) :- !, mi_lower_scope(Goal, G1).
mi_lower_goal(not(Goal), not(G1), false) :- !, mi_lower_scope(Goal, G1).
mi_lower_goal(findall(T, Goal, L), findall(T, G1, L), false) :- !, mi_lower_scope(Goal, G1).
mi_lower_goal(bagof(T, Goal, L), bagof(T, G1, L), false) :- !, mi_lower_scope(Goal, G1).
mi_lower_goal(setof(T, Goal, L), setof(T, G1, L), false) :- !, mi_lower_scope(Goal, G1).
mi_lower_goal(aggregate_all(T, Goal, R), aggregate_all(T, G1, R), false) :- !, mi_lower_scope(Goal, G1).
mi_lower_goal(forall(Cond, Action), forall(C1, A1), false) :- !,
    mi_lower_scope(Cond, C1),
    mi_lower_scope(Action, A1).
mi_lower_goal(Goal, Goal, false).

%% A goal that is a cut scope of its own: lower its cuts, then mark the scope.
mi_lower_scope(Goal, Scoped) :-
    (   term_has_cut(Goal)
    ->  mi_lower_goal(Goal, Lowered, _),
        Scoped = '$dc_cut_scope'(Lowered)
    ;   Scoped = Goal
    ).

%% ============================================================
%% Cut lowering - runtime support
%% ============================================================

mi_fresh_call_id(Id) :-
    (   nb_current(mi_call_seq, N) -> true ; N = 0 ),
    N1 is N + 1,
    nb_setval(mi_call_seq, N1),
    Id = N1.

%% mi_cut_mark(+State): this call must not try later clauses.
mi_cut_mark(State) :-
    (   get_dict(call_id, State, CallId), CallId \== none
    ->  (   mi_cut_done(CallId) -> true ; assertz(mi_cut_done(CallId)) )
    ;   true
    ).

mi_cut_committed(State) :-
    get_dict(call_id, State, CallId),
    CallId \== none,
    mi_cut_done(CallId).

mi_clear_cut_mark(CallId) :-
    retractall(mi_cut_done(CallId)).

%% mi_clear_cut_classes(+SessionId): the harness changed; reclassify lazily.
mi_clear_cut_classes(SessionId) :-
    retractall(mi_cut_class(SessionId, _, _)),
    retractall(mi_purity(SessionId, _, _)).

mi_call_dispatch(Goal, StateIn, StateOut) :-
    get_session_id(SessionId),
    get_harness_context(StateIn, Current),
    Current == SessionId,
    callable(Goal),
    functor(Goal, Name, Arity),
    import_target(SessionId, Name, Arity, TargetModule, TargetName),
    !,
    retarget_goal(Goal, TargetName, TargetGoal),
    mi_call_harness_goal(TargetModule, TargetGoal, StateIn, StateOut).

mi_call_dispatch(Goal, StateIn, StateOut) :-
    % Fallback for external/library predicates
    get_session_id(SessionId),
    % Check if this predicate exists in the session module but not as user-defined
    \+ predicate_property(SessionId:Goal, defined),
    get_depth(StateIn, Depth),
    trace_goal_call(SessionId, Goal, Depth),
    (   catch(call(SessionId:Goal), _, fail)
    ->  trace_goal_exit(SessionId, Goal, Depth), StateOut = StateIn
    ;   trace_goal_fail(SessionId, Goal, Depth), fail
    ),
    !.

mi_call_dispatch(Goal, StateIn, StateOut) :-
    % Final fallback: call without module
    % Only for predicates not defined in session
    get_session_id(SessionId),
    \+ predicate_property(SessionId:Goal, defined),
    get_depth(StateIn, Depth),
    trace_goal_call(SessionId, Goal, Depth),
    (   call(Goal)
    *-> trace_goal_exit(SessionId, Goal, Depth), StateOut = StateIn
    ;   trace_goal_fail(SessionId, Goal, Depth), fail
    ).

%% ============================================================
%% Helper Predicates
%% ============================================================

%% interpolate_desc(+Template, +Params, -Result)
interpolate_desc(Template, Params, Result) :-
    (   is_dict(Params)
    ->  dict_pairs(Params, _, Pairs),
        maplist([K-V, K=V]>>true, Pairs, Bindings),
        deepclause_strings:interpolate_string(Template, Bindings, Result)
    ;   Result = Template
    ).

%% get_session_id(-SessionId)
get_session_id(SessionId) :-
    nb_current(current_session_id, SessionId), !.
get_session_id(default_session).

%% var_to_name(+Bindings, +Var, -Name)
%% Look up a variable's name from the bindings list
var_to_name(Bindings, Var, Name) :-
    (   member(N=V, Bindings), V == Var
    ->  Name = N
    ;   % format(user_error, "[DEBUG] var_to_name failed for ~w in ~w~n", [Var, Bindings]),
        Name = 'Var'  % Fallback if not found
    ).

%% ============================================================
%% Compile-Time String Interpolation Expansion
%% ============================================================

%% expand_interpolations(+Term, +Bindings, -ExpandedTerm)
%% Walk a term and expand strings containing {VarName} patterns
%% Bindings is a list of 'VarName'=Variable pairs from read_term
%% Interpolation happens in goal position only: `task/N`/`prompt/N`/`output/1`/… and
%% the arguments of a user goal, never inside a list, a dict, or another compound
%% passed as data. See the note on expand_term_interp/3.
expand_interpolations((Head :- Body), Bindings, (Head :- ExpandedBody)) :-
    !,
    expand_body_interp(Body, Bindings, ExpandedBody).
expand_interpolations(Term, Bindings, ExpandedTerm) :-
    expand_body_interp(Term, Bindings, ExpandedTerm).

%% expand_term_interp(+Term, +Bindings, -Expanded)
%% Main term expansion predicate

% Variables pass through unchanged
expand_term_interp(Var, _, Var) :-
    var(Var), !.

% Strings are LITERAL here. Interpolation is decided by expand_body_interp/3, which
% only rewrites a string that is a *direct argument of a goal*. Rewriting every
% string, nested ones included, corrupted data: the shell command
%   exec(bash(argv: [..., "-w", "%{http_code}", Url]), R)
% had its `%{http_code}` element replaced by a format goal inside the argv list, so
% the list arrived truncated at `-w`. A JSON document, a regex, an `awk` program and
% a `jq` filter all contain braces and must survive verbatim.
expand_term_interp(String, _, String) :-
    string(String),
    !.

% Atoms - check if they need interpolation (for atom strings)
expand_term_interp(Atom, Bindings, Expanded) :-
    atom(Atom),
    \+ Atom = [],  % Not empty list
    atom_string(Atom, String),
    string_needs_interpolation(String), !,
    build_format_goal(String, Bindings, ExpandedGoal),
    % Wrap in atom conversion if original was atom
    Expanded = ExpandedGoal.

% Regular atoms pass through
expand_term_interp(Atom, _, Atom) :-
    atom(Atom), !.

% Numbers pass through
expand_term_interp(Num, _, Num) :-
    number(Num), !.

% Empty list
expand_term_interp([], _, []) :- !.

% Lists - expand each element
expand_term_interp([H|T], Bindings, [EH|ET]) :- !,
    expand_term_interp(H, Bindings, EH),
    expand_term_interp(T, Bindings, ET).

% Clause with body - special handling for string interpolation in goals
expand_term_interp((Head :- Body), Bindings, (Head :- ExpandedBody)) :- !,
    expand_body_interp(Body, Bindings, ExpandedBody).

% Other compound terms - expand arguments
expand_term_interp(Term, Bindings, ExpandedTerm) :-
    compound(Term), !,
    Term =.. [Functor|Args],
    maplist({Bindings}/[A, EA]>>expand_term_interp(A, Bindings, EA), Args, ExpandedArgs),
    ExpandedTerm =.. [Functor|ExpandedArgs].

%% expand_body_interp(+Body, +Bindings, -ExpandedBody)
%% Expand goals in a clause body, handling control structures

% Variable goal
expand_body_interp(Var, _, Var) :-
    var(Var), !.

% A list or a dict is DATA, not a sequence of goals. Descending into one treats its
% elements as goal arguments and hoists any `{...}` string it contains, which
% rewrote data into a goal term:
%   argv: ["curl","-w","%{http_code}","u"]   became
%   argv: [curl,-w|((param(http_code,_),format(...)),[Temp,u])]
% so `exec(bash(argv: [...]))` reached the shell with a truncated argument list.
expand_body_interp(Data, _, Data) :-
    (   Data == []
    ;   Data = [_|_]
    ;   is_dict(Data)
    ),
    !.

% Conjunction
expand_body_interp((A, B), Bindings, ExpandedConj) :- !,
    expand_body_interp(A, Bindings, EA),
    expand_body_interp(B, Bindings, EB),
    flatten_conjunction(EA, EB, ExpandedConj).

% Disjunction  
expand_body_interp((A ; B), Bindings, (EA ; EB)) :- !,
    expand_body_interp(A, Bindings, EA),
    expand_body_interp(B, Bindings, EB).

% If-then-else
expand_body_interp((A -> B ; C), Bindings, (EA -> EB ; EC)) :- !,
    expand_body_interp(A, Bindings, EA),
    expand_body_interp(B, Bindings, EB),
    expand_body_interp(C, Bindings, EC).

% If-then
expand_body_interp((A -> B), Bindings, (EA -> EB)) :- !,
    expand_body_interp(A, Bindings, EA),
    expand_body_interp(B, Bindings, EB).

% Soft cut
expand_body_interp((A *-> B), Bindings, (EA *-> EB)) :- !,
    expand_body_interp(A, Bindings, EA),
    expand_body_interp(B, Bindings, EB).

% Negation
expand_body_interp(\+(A), Bindings, \+(EA)) :- !,
    expand_body_interp(A, Bindings, EA).

% Goals that take string arguments - expand the string arg specially
expand_body_interp(Goal, Bindings, ExpandedGoal) :-
    goal_with_string_arg(Goal, Functor, StringArg, RestArgs), !,
    (   string_needs_interpolation(StringArg)
    ->  build_format_call(StringArg, Bindings, TempVar, FormatGoal),
        rebuild_goal(Functor, TempVar, RestArgs, NewGoal),
        ExpandedGoal = (FormatGoal, NewGoal)
    ;   expand_rest_args(RestArgs, Bindings, ExpandedRestArgs),
        rebuild_goal(Functor, StringArg, ExpandedRestArgs, ExpandedGoal)
    ).

% Goals whose interpolated string is NOT the first argument (verify/3, judge/2,
% choose/4, rate/4, probability/3, holds/2,3, and any user predicate): hoist the
% interpolation into a preceding goal.
expand_body_interp(Goal, Bindings, ExpandedGoal) :-
    compound(Goal),
    Goal =.. [Functor|Args],
    interp_arg_predicate(Functor),
    expand_args_hoist(Args, Bindings, PreGoals, ExpandedArgs, true),
    !,
    Bare =.. [Functor|ExpandedArgs],
    prepend_goals(PreGoals, Bare, ExpandedGoal).

% Other goals - expand arguments
expand_body_interp(Goal, Bindings, ExpandedGoal) :-
    compound(Goal), !,
    Goal =.. [Functor|Args],
    maplist({Bindings}/[A, EA]>>expand_body_interp(A, Bindings, EA), Args, ExpandedArgs),
    ExpandedGoal =.. [Functor|ExpandedArgs].

% Atoms/other
expand_body_interp(Goal, _, Goal).

%% Predicates whose string arguments interpolate `{Var}`. Interpolation lives in
%% the *description* of an LLM step and in the question of a judgment; anywhere else
%% a string is data and must survive verbatim. Hoisting for every goal made a string
%% of data into a goal argument: `X = "%{code}"` became an interpolation of the
%% variable `code`, and a shell argv containing `%{http_code}` was rewritten.
%%
%% (task/N, prompt/N, answer/1, system/1, user/1, output/1, log/1 and yield/1 are
%% handled by goal_with_string_arg/4 above, for their first argument.)
interp_arg_predicate(judge).
interp_arg_predicate(choose).
interp_arg_predicate(rate).
interp_arg_predicate(verify).
interp_arg_predicate(probability).
interp_arg_predicate(holds).

%% goal_with_string_arg(+Goal, -Functor, -StringArg, -RestArgs)
%% Match goals that take a string as their first argument
goal_with_string_arg(answer(S), answer, S, []) :- string(S).
goal_with_string_arg(answer(S), answer, S, []) :- atom(S), \+ S = [].
goal_with_string_arg(system(S), system, S, []) :- string(S).
goal_with_string_arg(system(S), system, S, []) :- atom(S), \+ S = [].
goal_with_string_arg(user(S), user, S, []) :- string(S).
goal_with_string_arg(user(S), user, S, []) :- atom(S), \+ S = [].
goal_with_string_arg(output(S), output, S, []) :- string(S).
goal_with_string_arg(output(S), output, S, []) :- atom(S), \+ S = [].
goal_with_string_arg(log(S), log, S, []) :- string(S).
goal_with_string_arg(log(S), log, S, []) :- atom(S), \+ S = [].
goal_with_string_arg(yield(S), yield, S, []) :- string(S).
goal_with_string_arg(yield(S), yield, S, []) :- atom(S), \+ S = [].
goal_with_string_arg(task(S), task, S, []) :- string(S).
goal_with_string_arg(task(S), task, S, []) :- atom(S), \+ S = [].
goal_with_string_arg(task(S, V1), task, S, [V1]) :- string(S).
goal_with_string_arg(task(S, V1), task, S, [V1]) :- atom(S), \+ S = [].
goal_with_string_arg(task(S, V1, V2), task, S, [V1, V2]) :- string(S).
goal_with_string_arg(task(S, V1, V2), task, S, [V1, V2]) :- atom(S), \+ S = [].
goal_with_string_arg(task(S, V1, V2, V3), task, S, [V1, V2, V3]) :- string(S).
goal_with_string_arg(task(S, V1, V2, V3), task, S, [V1, V2, V3]) :- atom(S), \+ S = [].
%% task_named/3 - transformed form with embedded variable names
goal_with_string_arg(task_named(S, Vars, Names), task_named, S, [Vars, Names]) :- string(S).
goal_with_string_arg(task_named(S, Vars, Names), task_named, S, [Vars, Names]) :- atom(S), \+ S = [].
goal_with_string_arg(prompt(S), prompt, S, []) :- string(S).
goal_with_string_arg(prompt(S), prompt, S, []) :- atom(S), \+ S = [].
goal_with_string_arg(prompt(S, V1), prompt, S, [V1]) :- string(S).
goal_with_string_arg(prompt(S, V1), prompt, S, [V1]) :- atom(S), \+ S = [].
goal_with_string_arg(prompt(S, V1, V2), prompt, S, [V1, V2]) :- string(S).
goal_with_string_arg(prompt(S, V1, V2), prompt, S, [V1, V2]) :- atom(S), \+ S = [].
goal_with_string_arg(prompt(S, V1, V2, V3), prompt, S, [V1, V2, V3]) :- string(S).
goal_with_string_arg(prompt(S, V1, V2, V3), prompt, S, [V1, V2, V3]) :- atom(S), \+ S = [].
%% prompt_named/3 - transformed form with embedded variable names
goal_with_string_arg(prompt_named(S, Vars, Names), prompt_named, S, [Vars, Names]) :- string(S).
goal_with_string_arg(prompt_named(S, Vars, Names), prompt_named, S, [Vars, Names]) :- atom(S), \+ S = [].
goal_with_string_arg(sample_token(S, Token), sample_token, S, [Token]) :- string(S).
goal_with_string_arg(sample_token(S, Token), sample_token, S, [Token]) :- atom(S), \+ S = [].
goal_with_string_arg(sample_token(S, Allowed, Token), sample_token, S, [Allowed, Token]) :- string(S).
goal_with_string_arg(sample_token(S, Allowed, Token), sample_token, S, [Allowed, Token]) :- atom(S), \+ S = [].

%% rebuild_goal(+Functor, +StringArg, +RestArgs, -Goal)
%% Rebuild a goal with the string argument and rest args
rebuild_goal(Functor, StringArg, [], Goal) :- !,
    Goal =.. [Functor, StringArg].
rebuild_goal(Functor, StringArg, RestArgs, Goal) :-
    Goal =.. [Functor, StringArg | RestArgs].

%% expand_rest_args(+Args, +Bindings, -ExpandedArgs)
expand_rest_args([], _, []).
expand_rest_args([A|As], Bindings, [EA|EAs]) :-
    expand_body_interp(A, Bindings, EA),
    expand_rest_args(As, Bindings, EAs).

%% expand_args_hoist(+Args, +Bindings, -PreGoals, -Args2, -Hoisted)
%% Expand each argument; any interpolated string becomes a goal in PreGoals and
%% its argument becomes the temp variable that goal binds.
expand_args_hoist([], _, [], [], false).
expand_args_hoist([Arg|Args], Bindings, PreGoals, [Expanded|EArgs], Hoisted) :-
    expand_arg_hoist(Arg, Bindings, Pre, Expanded, ThisHoisted),
    expand_args_hoist(Args, Bindings, Rest, EArgs, RestHoisted),
    append(Pre, Rest, PreGoals),
    (   ThisHoisted == true
    ->  Hoisted = true
    ;   Hoisted = RestHoisted
    ).

expand_arg_hoist(Arg, Bindings, [FormatGoal], TempVar, true) :-
    (   string(Arg)
    ;   atom(Arg)
    ),
    string_needs_interpolation(Arg),
    !,
    build_format_call(Arg, Bindings, TempVar, FormatGoal).
expand_arg_hoist(Arg, _, [], Arg, false).

%% prepend_goals(+PreGoals, +Goal, -Expanded)
prepend_goals([], Goal, Goal) :- !.
prepend_goals(Goals, Goal, Expanded) :-
    list_to_conjunction(Goals, Conj),
    Expanded = (Conj, Goal).

%% flatten_conjunction(+A, +B, -Conj)
%% Flatten nested conjunctions properly
flatten_conjunction((A1, A2), B, Result) :- !,
    flatten_conjunction(A2, B, Rest),
    Result = (A1, Rest).
flatten_conjunction(A, B, (A, B)).

%% string_needs_interpolation(+String)
%% Check if a string contains identifier-like {VarName} patterns
string_needs_interpolation(String) :-
    (   string(String) -> S = String
    ;   atom(String) -> atom_string(String, S)
    ;   fail
    ),
    string_codes(S, Codes),
    extract_vars_from_codes(Codes, VarNames, _),
    VarNames \= [].

%% build_format_call(+Template, +Bindings, -TempVar, -FormatGoal)
%% Build a format/3 call that produces the interpolated string
%% For variables in scope: use the variable directly
%% For params (not in scope): generate param(name, Var) lookup
build_format_call(Template, Bindings, TempVar, FullGoal) :-
    (   string(Template) -> T = Template
    ;   atom_string(Template, T)
    ),
    extract_interpolation_vars(T, VarNames, FormatString),
    lookup_vars_with_params(VarNames, Bindings, VarList, ParamGoals),
    % Values are rendered by dc_interp_value/2 and spliced with `~s`, so a list
    % or a dict arrives as JSON rather than Prolog syntax.
    render_interp_vars(VarList, RenderedVars, RenderGoals),
    FormatGoal = format(string(TempVar), FormatString, RenderedVars),
    append(ParamGoals, RenderGoals, Goals),
    (   Goals == []
    ->  FullGoal = FormatGoal
    ;   list_to_conjunction(Goals, Conj),
        FullGoal = (Conj, FormatGoal)
    ).

%% render_interp_vars(+Vars, -Rendered, -Goals)
render_interp_vars([], [], []).
render_interp_vars([Var|Vars], [Rendered|Rendereds], [Goal|Goals]) :-
    Goal = deepclause_strings:dc_interp_value(Var, Rendered),
    render_interp_vars(Vars, Rendereds, Goals).

%% list_to_conjunction(+List, -Conjunction)
list_to_conjunction([G], G) :- !.
list_to_conjunction([G|Gs], (G, Rest)) :-
    list_to_conjunction(Gs, Rest).

%% build_format_goal(+String, +Bindings, -Goal)
%% For direct string expansion (not in a goal context)
build_format_goal(String, Bindings, Goal) :-
    build_format_call(String, Bindings, TempVar, FormatGoal),
    Goal = (FormatGoal, TempVar).

%% extract_interpolation_vars(+Template, -VarNames, -FormatString)
%% Parse template to extract variable names and build format string
extract_interpolation_vars(Template, VarNames, FormatString) :-
    string_codes(Template, Codes),
    extract_vars_from_codes(Codes, VarNames, FormatCodes),
    string_codes(FormatString, FormatCodes).

%% extract_vars_from_codes(+Codes, -VarNames, -FormatCodes)
extract_vars_from_codes([], [], []) :- !.

% Found opening brace
extract_vars_from_codes([0'{|Rest], [VarName|VarNames], [0'~, 0's|FormatRest]) :-
    extract_var_until_close(Rest, VarNameCodes, AfterClose),
    valid_placeholder_codes(VarNameCodes),
    !,
    atom_codes(VarName, VarNameCodes),
    extract_vars_from_codes(AfterClose, VarNames, FormatRest).

% Invalid placeholder syntax - keep the opening brace literal
extract_vars_from_codes([0'{|Rest], VarNames, [0'{|FormatRest]) :- !,
    extract_vars_from_codes(Rest, VarNames, FormatRest).

% Escape tilde for format/3
extract_vars_from_codes([0'~|Rest], VarNames, [0'~, 0'~|FormatRest]) :- !,
    extract_vars_from_codes(Rest, VarNames, FormatRest).

% Regular character
extract_vars_from_codes([C|Rest], VarNames, [C|FormatRest]) :-
    extract_vars_from_codes(Rest, VarNames, FormatRest).

%% extract_var_until_close(+Codes, -VarNameCodes, -Rest)
extract_var_until_close([0'}|Rest], [], Rest) :- !.
extract_var_until_close([C|Rest], [C|VarRest], Final) :-
    extract_var_until_close(Rest, VarRest, Final).
extract_var_until_close([], [], []).

%% valid_placeholder_codes(+Codes)
%% Placeholder names must look like identifiers: [A-Za-z_][A-Za-z0-9_]*
valid_placeholder_codes([First|Rest]) :-
    valid_placeholder_start(First),
    maplist(valid_placeholder_char, Rest).

valid_placeholder_start(Code) :-
    code_type(Code, alpha)
    ; Code =:= 0'_.

valid_placeholder_char(Code) :-
    code_type(Code, alnum)
    ; Code =:= 0'_.

%% lookup_vars_with_params(+VarNames, +Bindings, -VarList, -ParamGoals)
%% Look up each variable name:
%% - If in Bindings (local Prolog variable) → use directly
%% - If not in Bindings → generate param(name, Var) lookup
lookup_vars_with_params([], _, [], []).
lookup_vars_with_params([Name|Names], Bindings, [Var|Vars], ParamGoals) :-
    (   member(Name=Var, Bindings)
    ->  % Found as local variable
        ParamGoals = RestGoals
    ;   % Not a local variable - treat as param lookup
        % Convert to lowercase atom for param key
        downcase_atom(Name, LowerName),
        ParamGoals = [param(LowerName, Var)|RestGoals]
    ),
    lookup_vars_with_params(Names, Bindings, Vars, RestGoals).

