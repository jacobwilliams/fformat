module ffmt_layout
!! Writes the formatted text of a tokenized file: statements indented by their nesting depth,
!! continuation lines aligned or indented by a fixed amount, comment lines indented like the code
!! around them, and within each line the blanks and letter case that [[compute_gaps]] and
!! [[compute_case]] ask for. Trailing blanks are removed.
!!
!! Items protected by formatter directives (see [[ffmt_directives]]) are written as they are.
use ffmt_tokens
use ffmt_statements
use ffmt_source, only: source_t
use ffmt_structure, only: structure_t
use ffmt_constructs, only: ROLE_NONE, ROLE_OPEN, ROLE_CLOSE
use ffmt_options
use ffmt_whitespace, only: GAP_KEEP, GAP_MIN1
use ffmt_case, only: case_marks_t, kind_part
use ffmt_strings, only: string_builder_t, utf8_width
implicit none
private

public :: layout


type :: writer_t
    !! Output being built, and the alignment state of the current statement.
    type(string_builder_t) :: buf               !! the output text
    integer :: col = 0                          !! output column: characters since the last line break
    integer :: nbrackets = 0                    !! open brackets in the current statement
    integer, allocatable :: bracket_first(:)    !! column of the first item after each open bracket, or -1;
                                                !! only `bracket_first(1:nbrackets)` is in use
    integer :: anchor_col(3) = -1               !! column of the first item after an assignment `=` / `=>`,
                                                !! a `use` statement's `only:` and a declaration's `::`, or -1
    integer :: pending_anchor = 0               !! the next code token is the first item after this anchor
    logical :: pending_bracket = .false.        !! the next code token is the first item after a bracket
    logical :: separated = .false.              !! a top-level `,` or `:` has been seen in the statement
    integer :: prev = 0                         !! the previous code token of the statement (index into the
                                                !! token list), or 0
    integer :: comment_in = -1                  !! input column of the comment on the previous line, or -1
    integer :: comment_out = -1                 !! output column of that comment
    logical :: line_comment = .false.           !! a comment has been written on the current line
    integer :: stmt_in = -1                     !! input column of the last statement, while comment lines
                                                !! directly follow it, or -1
    integer :: stmt_out = -1                    !! output column of that statement
    logical :: generic = .false.                !! the current statement is a `generic` binding
    logical :: declaration = .false.            !! a top-level `::` has been seen in the current statement
    integer :: line_length = 0                  !! maximum line length, or 0
    logical :: keep_original = .true.           !! fall back to a code line's original indentation when the
                                                !! new one would make it too long (when lines are not split)
    integer, allocatable :: long_lines(:)       !! input lines that kept their indentation to stay within the line length
    integer, allocatable :: gap(:)              !! blanks wanted before each token (see [[compute_gaps]])
    type(case_marks_t) :: cases                 !! letter case wanted for each token (see [[compute_case]])
end type writer_t

type :: piece_t
    !! A piece of an output line: a token, or the blanks before one. Its text is `src(first:last)`
    !! (with the token's letter case applied), or `blanks` blanks if that is positive; it is not
    !! copied, so that measuring a line allocates nothing.
    integer :: tok = 0                          !! token index, or 0 for blanks
    integer :: first = 1                        !! first byte of the text in the source
    integer :: last = 0                         !! last byte of the text in the source
    integer :: blanks = 0                       !! if positive, the piece is this many blanks instead
end type piece_t

! anchors for aligning continuation lines outside brackets, in order of preference
integer, parameter :: ANCHOR_ASSIGN = 1, ANCHOR_ONLY = 2, ANCHOR_DECL = 3

contains

function layout(source, st, gap, cases, opts, long_lines) result(out)
    !! The formatted text of `source`, from its structure ([[analyze_structure]]), the gaps
    !! ([[compute_gaps]]) and the letter case ([[compute_case]]) wanted.
    type(source_t), intent(in) :: source          !! the source
    type(structure_t), intent(in) :: st           !! its block structure
    integer, intent(in) :: gap(:)                 !! blanks wanted before each token
    type(case_marks_t), intent(in) :: cases       !! letter case wanted for each token
    type(format_options_t), intent(in) :: opts    !! the formatting options
    integer, allocatable, intent(out), optional :: long_lines(:)   !! input lines that kept their indentation
                                                                   !! because the new one would make them longer
                                                                   !! than `opts%line_length`
    character(len=:), allocatable :: out

    type(writer_t) :: w
    integer, allocatable :: insert(:), newline(:)
    logical, allocatable :: drop(:)
    integer :: k, j, ind

    w%line_length = opts%line_length
    w%keep_original = .not. opts%split_lines
    w%gap = gap
    w%cases = cases
    allocate (w%long_lines(0))
    call blank_lines(source, st, opts, insert, drop, newline)
    if (opts%align_declarations .or. opts%align_assignments .or. opts%align_comments) call align(w, source, st, opts)
    associate (src => source%text, tokens => source%tokens)
        do k = 1, source%stmts%n
            if (drop(k)) cycle
            if (insert(k) > 0) then
                do j = 1, insert(k)
                    call put(w, token_text(src, tokens%tok(newline(k))))
                end do
                w%comment_in = -1
                w%stmt_in = -1
            end if
            ind = item_indent(st, opts, k)
            associate (s => source%stmts%s(k))
                if (source%keep(k)) then                   ! a formatter directive: written as it is
                    call emit_range(w, src, tokens, s%first, s%last)
                    w%comment_in = -1
                    w%stmt_in = -1
                    cycle
                end if
                select case (s%kind)
                case (SK_BLANK)
                    call emit_blank(w, src, tokens, s)
                    w%comment_in = -1
                    w%stmt_in = -1
                case (SK_PREPROC)
                    if (opts%indent_fypp) then
                        call emit_fypp_line(w, src, tokens, s, ind)
                    else
                        call emit_range(w, src, tokens, s%first, s%last)
                    end if
                    w%comment_in = -1
                case (SK_COMMENT)
                    call emit_comment_line(w, src, tokens, s, ind, opts)
                case (SK_CODE)
                    call emit_statement(w, src, tokens, s, st%info(k)%label > 0, ind, opts)
                end select
            end associate
        end do
    end associate
    out = w%buf%get()
    if (present(long_lines)) long_lines = w%long_lines
end function layout

subroutine align(w, source, st, opts)
    !! Set the gaps that line up, on runs of consecutive lines (with nothing between them): with
    !! `align_declarations`, the `::` of declarations; with `align_assignments`, the `=` or `=>` of
    !! assignments; with `align_comments`, the comments at the end of the lines. Each line of a run
    !! holds one statement (or its first line, for `::` and `=`), without a label.
    !!
    !! The `::` or `=` of each line is moved to one blank after the longest code before it. A run that
    !! would then have a line longer than the line length is left as it is. A comment at the end of a
    !! line that moves keeps its column where there is room for it. Comments are lined up one blank
    !! after the longest code (or `comment_spacing` blanks).
    type(writer_t), intent(inout) :: w            !! the output state, whose gaps are set
    type(source_t), intent(in) :: source          !! the source
    type(structure_t), intent(in) :: st           !! its block structure
    type(format_options_t), intent(in) :: opts    !! the formatting options
    integer, allocatable :: op(:)
    integer :: k

    allocate (op(source%stmts%n))
    associate (src => source%text, tokens => source%tokens, stmts => source%stmts)
        if (opts%align_declarations) then
            do k = 1, stmts%n
                op(k) = declaration_colons(k)
            end do
            call align_runs(.true.)
        end if
        if (opts%align_assignments) then
            do k = 1, stmts%n
                op(k) = assignment_operator(k)
            end do
            call align_runs(.true.)
        end if
        if (opts%align_comments) then
            do k = 1, stmts%n
                op(k) = trailing_comment(k)
            end do
            call align_runs(.false.)
        end if
    end associate

contains

    subroutine align_runs(code)
        !! Line up the tokens `op` on each run of consecutive items that have one: an operator in the
        !! code (`code`), or a trailing comment.
        logical, intent(in) :: code    !! `op` are operators, not comments
        integer :: a, b, j, target, spacing
        integer, allocatable :: before(:), after(:)

        allocate (before(source%stmts%n), after(source%stmts%n))
        spacing = 1
        if (.not. code) spacing = max(1, opts%comment_spacing)
        a = 1
        do while (a <= source%stmts%n)
            if (op(a) == 0) then
                a = a + 1
                cycle
            end if
            b = a
            do while (b < source%stmts%n)
                if (op(b + 1) == 0) exit
                b = b + 1
            end do
            if (b > a) then
                target = 0
                do j = a, b
                    call measure(j, code, before(j), after(j))
                    target = max(target, before(j) + spacing)
                end do
                if (code .and. w%line_length > 0) then
                    if (any(target + after(a:b) > w%line_length)) target = -1
                end if
                if (target >= 0) then
                    do j = a, b
                        call set_gap(j, target - before(j), code)
                    end do
                end if
            end if
            a = b + 1
        end do
    end subroutine align_runs

    subroutine measure(k, code, before, after)
        !! The columns of item `k`'s first line taken by the code before `op(k)` (with the
        !! indentation), and from `op(k)` on (for a comment, 0).
        integer, intent(in) :: k            !! index into the items
        logical, intent(in) :: code         !! `op(k)` is an operator
        integer, intent(out) :: before, after
        integer :: f, lend
        associate (s => source%stmts%s(k), tokens => source%tokens)
            lend = line_end_token(k)
            f = first_non_blank(tokens, s%first, lend)
            before = item_indent(st, opts, k)
            after = 0
            if (code) then
                before = before + line_width(w, source%text, tokens, f, op(k) - 1)
                after = line_width(w, source%text, tokens, op(k), lend)
            else
                before = before + line_width(w, source%text, tokens, f, lend)
            end if
        end associate
    end subroutine measure

    subroutine set_gap(k, gap, code)
        !! Put `gap` blanks before `op(k)`. For an operator, a trailing comment on the line keeps its
        !! column if there is room.
        integer, intent(in) :: k        !! index into the items
        integer, intent(in) :: gap      !! blanks wanted
        logical, intent(in) :: code     !! `op(k)` is an operator
        integer :: delta, c, now
        delta = gap - written_gap(op(k))
        w%gap(op(k)) = gap
        if (.not. code .or. delta == 0) return
        c = trailing_comment(k)
        if (c == 0) return
        if (w%gap(c) > 0) return                       ! set by the comment spacing
        now = written_gap(c)
        if (now > 0) w%gap(c) = max(1, now - delta)
    end subroutine set_gap

    integer function written_gap(t) result(n)
        !! The blanks written before token `t` with the gaps as they are.
        integer, intent(in) :: t   !! index into the token list
        associate (tokens => source%tokens)
            if (tokens%tok(t - 1)%kind == TK_SPACE) then
                n = w%gap(t)
                if (n < 0) n = utf8_width(token_text(source%text, tokens%tok(t - 1)))
            else
                n = max(w%gap(t), 0)
                if (w%gap(t) == GAP_MIN1) n = 1
            end if
        end associate
    end function written_gap

    logical function alignable(k)
        !! True if item `k` is a code statement that starts a line, is not protected and has no label.
        integer, intent(in) :: k   !! index into the items
        integer :: f
        alignable = .false.
        associate (s => source%stmts%s(k), tokens => source%tokens)
            if (s%kind /= SK_CODE .or. source%keep(k)) return
            if (st%info(k)%label > 0) return
            f = s%first
            if (f > 1) then
                if (tokens%tok(f - 1)%kind /= TK_NEWLINE .and. tokens%tok(f - 1)%kind /= TK_BOM) return
            end if
            if (tokens%tok(f)%kind == TK_BOM) return
            f = first_non_blank(tokens, f, s%last)
            if (f > s%last) return
            if (.not. is_code_kind(tokens%tok(f)%kind)) return
            ! the statement ends its line: no other statement after it on the line
            if (tokens%tok(s%last)%kind /= TK_NEWLINE .and. s%last < tokens%n) return
        end associate
        alignable = .true.
    end function alignable

    integer function line_end_token(k) result(t)
        !! The last token of the first line of item `k`: its line break, or the last token.
        integer, intent(in) :: k   !! index into the items
        associate (s => source%stmts%s(k))
            t = s%first
            do while (t < s%last)
                if (source%tokens%tok(t)%kind == TK_NEWLINE) exit
                t = t + 1
            end do
        end associate
    end function line_end_token

    integer function declaration_colons(k) result(t)
        !! The `::` of item `k` if it is a declaration with one on its first line, at the top level, else 0.
        integer, intent(in) :: k   !! index into the items
        integer :: depth, lend
        character(len=:), allocatable :: text
        t = 0
        if (.not. alignable(k)) return
        if (st%info(k)%role /= ROLE_NONE) return       ! `type :: t` opens a type
        lend = line_end_token(k)
        depth = 0
        do t = source%stmts%s(k)%first, lend
            if (source%tokens%tok(t)%kind /= TK_OP) cycle
            text = token_text(source%text, source%tokens%tok(t))
            select case (text)
            case ('(', '[')
                depth = depth + 1
            case (')', ']')
                depth = depth - 1
            case ('::')
                if (depth == 0) return
            case (';')
                exit
            end select
        end do
        t = 0
    end function declaration_colons

    integer function assignment_operator(k) result(t)
        !! The `=` or `=>` of item `k` if it is an assignment (a variable, possibly with subscripts and
        !! components, then `=` or `=>`) with it on its first line, else 0.
        integer, intent(in) :: k   !! index into the items
        integer :: depth, lend
        character(len=:), allocatable :: text
        logical :: want_name
        t = 0
        if (.not. alignable(k)) return
        if (st%info(k)%role /= ROLE_NONE) return
        lend = line_end_token(k)
        depth = 0
        want_name = .true.
        do t = source%stmts%s(k)%first, lend
            associate (tk => source%tokens%tok(t))
                if (.not. is_code_kind(tk%kind)) cycle
                if (depth > 0) then
                    if (tk%kind == TK_OP) then
                        text = token_text(source%text, tk)
                        if (text == '(' .or. text == '[') depth = depth + 1
                        if (text == ')' .or. text == ']') depth = depth - 1
                    end if
                    cycle
                end if
                if (want_name) then
                    if (tk%kind /= TK_NAME) exit
                    want_name = .false.
                    cycle
                end if
                if (tk%kind /= TK_OP) exit
                text = token_text(source%text, tk)
                select case (text)
                case ('(', '[')
                    depth = 1
                case ('%')
                    want_name = .true.
                case ('=', '=>')
                    return
                case default
                    exit
                end select
            end associate
        end do
        t = 0
    end function assignment_operator

    integer function trailing_comment(k) result(t)
        !! The comment at the end of item `k` if it is a statement on one line, else 0.
        integer, intent(in) :: k   !! index into the items
        integer :: lend, u
        t = 0
        if (.not. alignable(k)) return
        lend = line_end_token(k)
        if (lend < source%stmts%s(k)%last) return       ! more than one line
        do u = lend, source%stmts%s(k)%first, -1
            if (source%tokens%tok(u)%kind == TK_COMMENT) then
                if (source%tokens%tok(u)%sub == CM_PLAIN) t = u     ! not a directive (`!$omp`)
                return
            end if
            if (is_code_kind(source%tokens%tok(u)%kind)) return
        end do
    end function trailing_comment

end subroutine align

pure integer function item_indent(st, opts, k) result(ind)
    !! The indentation of item `k`, in blanks, from its nesting depth.
    type(structure_t), intent(in) :: st             !! the block structure
    type(format_options_t), intent(in) :: opts      !! the formatting options
    integer, intent(in) :: k                        !! index into the items
    integer :: level
    level = st%depth(k)
    if (.not. opts%indent_units) level = level - st%units(k)
    if (.not. opts%indent_procedures) level = level - st%procedures(k)
    if (opts%indent_fypp) level = level + st%fypp(k)
    ind = opts%base_indent + max(level, 0)*opts%indent
end function item_indent

subroutine blank_lines(source, st, opts, insert, drop, newline)
    !! Where blank lines are left out or added:
    !!
    !! - with `trim_block_blank_lines`, those right after a statement that opens a construct, program
    !!   unit or procedure, and right before its `end`;
    !! - with `max_blank_lines`, those beyond that many in a row;
    !! - with `procedure_spacing`, so that that many separate consecutive procedure definitions. Only
    !!   the blank lines right after the `end` of a procedure count, so the comment lines before the
    !!   next one stay with it; other blank lines between them are kept. Procedures with a
    !!   preprocessor line between them, or that a formatter directive protects, and an `end` with
    !!   another statement after it on its line, are left as they are. This one wins over the others.
    !!
    !! Blank lines that a formatter directive protects are always kept.
    type(source_t), intent(in) :: source            !! the source
    type(structure_t), intent(in) :: st             !! its block structure
    type(format_options_t), intent(in) :: opts      !! the formatting options
    integer, allocatable, intent(out) :: insert(:)  !! blank lines to write before each item
    logical, allocatable, intent(out) :: drop(:)    !! blank line items to leave out
    integer, allocatable, intent(out) :: newline(:) !! where `insert` is positive: the line break token to
                                                    !! write, that of the `end` statement
    integer :: k, m, run, n, kept

    associate (stmts => source%stmts, tokens => source%tokens)
        allocate (insert(stmts%n), newline(stmts%n), source=0)
        allocate (drop(stmts%n), source=.false.)
        if (opts%trim_block_blank_lines) then
            do k = 1, stmts%n
                if (stmts%s(k)%kind /= SK_CODE) cycle
                select case (st%info(k)%role)
                case (ROLE_OPEN)
                    m = k + 1
                    do while (m <= stmts%n)
                        if (.not. is_blank(m)) exit
                        drop(m) = .true.
                        m = m + 1
                    end do
                case (ROLE_CLOSE)
                    m = k - 1
                    do while (m >= 1)
                        if (.not. is_blank(m)) exit
                        drop(m) = .true.
                        m = m - 1
                    end do
                end select
            end do
        end if
        if (opts%max_blank_lines >= 0) then
            kept = 0
            do k = 1, stmts%n
                if (.not. is_blank(k)) then
                    kept = 0
                else if (.not. drop(k)) then
                    kept = kept + 1
                    if (kept > opts%max_blank_lines) drop(k) = .true.
                end if
            end do
        end if
        n = opts%procedure_spacing
        if (n < 0) return
        do k = 1, stmts%n
            if (.not. st%proc_end(k)) cycle
            if (tokens%tok(stmts%s(k)%last)%kind /= TK_NEWLINE) cycle
            ! the next code statement, with only blank and comment lines before it
            m = k + 1
            do while (m <= stmts%n)
                if (stmts%s(m)%kind /= SK_BLANK .and. stmts%s(m)%kind /= SK_COMMENT) exit
                m = m + 1
            end do
            if (m > stmts%n) cycle
            if (stmts%s(m)%kind /= SK_CODE .or. .not. st%proc_start(m)) cycle
            if (any(source%keep(k:m))) cycle
            run = 0                                     ! blank lines right after the `end`
            do while (stmts%s(k + 1 + run)%kind == SK_BLANK)
                run = run + 1
            end do
            drop(k + 1:k + min(n, run)) = .false.
            drop(k + 1 + n:k + run) = .true.
            insert(k + 1 + run) = max(0, n - run)
            newline(k + 1 + run) = stmts%s(k)%last
        end do
    end associate

contains

    logical function is_blank(k)
        !! True if item `k` is a blank line that no directive protects.
        integer, intent(in) :: k   !! index into the items
        is_blank = source%stmts%s(k)%kind == SK_BLANK .and. .not. source%keep(k)
    end function is_blank

end subroutine blank_lines

integer function fitting_column(w, src, tokens, f, lend, candidates, from, prefix, always_original) result(col)
    !! The first of the `candidates` columns at which the output line fits within the line length, or
    !! the smallest if none fits. The last candidate is the line's original column: if only that one
    !! fits, the line is recorded in `long_lines`. When lines are split (`w%keep_original` false), the
    !! original column is not a candidate for code, since splitting will make the line fit; it is
    !! still used if `always_original` is true (for comments, which are not split). Also when lines are
    !! split, a candidate other than the last is accepted if the line can be split to fit there: if
    !! its first piece up to a possible break fits.
    !!
    !! The input line starts with token `f`. The output line is `prefix` characters (e.g. `& ` for a
    !! leading continuation marker) followed by tokens `from:lend` (default `f:lend`).
    type(writer_t), intent(inout) :: w                 !! the output and the alignment state
    character(len=*), intent(in) :: src                !! the source text
    type(token_list_t), intent(in) :: tokens           !! its tokens
    integer, intent(in) :: f                           !! first non-blank token of the input line
    integer, intent(in) :: lend                        !! last token of the line, its line break if it has one
    integer, intent(in) :: candidates(:)               !! columns to try, best first; negative ones are skipped
    integer, intent(in), optional :: from              !! first token written after the prefix; requires `prefix`
    integer, intent(in), optional :: prefix            !! width of the text written before token `from`
    logical, intent(in), optional :: always_original   !! try the original column even when lines are split
    integer :: k, width, ncand, first_piece
    logical :: original

    col = max(0, candidates(1))
    if (w%line_length <= 0) return
    original = w%keep_original
    if (present(always_original)) original = original .or. always_original
    ncand = size(candidates)
    if (.not. original .and. ncand > 1) ncand = ncand - 1
    if (present(from)) then
        width = prefix + line_width(w, src, tokens, from, lend)
    else
        width = line_width(w, src, tokens, f, lend)
    end if
    first_piece = -1
    do k = 1, ncand
        if (candidates(k) < 0) cycle
        if (.not. original .and. k < ncand .and. candidates(k) + width > w%line_length) then
            if (first_piece < 0) then
                if (present(from)) then
                    first_piece = prefix + first_piece_width(w, src, tokens, from, lend)
                else
                    first_piece = first_piece_width(w, src, tokens, f, lend)
                end if
            end if
            if (candidates(k) + first_piece + 2 <= w%line_length) then   ! ` &` after the first piece
                col = candidates(k)
                return
            end if
        end if
        if (candidates(k) + width <= w%line_length) then
            col = candidates(k)
            if (original .and. k == size(candidates) .and. k > 1 .and. col /= candidates(1)) &
                w%long_lines = [w%long_lines, tokens%tok(f)%line]
            return
        end if
    end do
    col = max(0, minval(candidates(1:ncand)))     ! too long: it is split later, or was too long already
end function fitting_column

integer function first_piece_width(w, src, tokens, first, lend) result(width)
    !! Width of tokens `first:lend` up to the end of the first code token that has another code token
    !! after it on the line (the shortest first part of a split), or a huge value if there is none.
    type(writer_t), intent(in) :: w            !! the output and the alignment state
    character(len=*), intent(in) :: src        !! the source text
    type(token_list_t), intent(in) :: tokens   !! its tokens
    integer, intent(in) :: first               !! first token of the part of the line to measure
    integer, intent(in) :: lend                !! last token of the line, its line break if it has one
    type(piece_t), allocatable :: pieces(:)
    integer :: k, m, total

    width = huge(1)/2
    call line_pieces(w, src, tokens, first, lend, pieces)
    total = 0
    do k = 1, size(pieces)
        associate (text => src(pieces(k)%first:pieces(k)%last))
            if (pieces(k)%blanks > 0) then
                total = total + pieces(k)%blanks
            else
                if (scan(text, achar(10)//achar(13)) > 0) return
                total = total + utf8_width(text)
            end if
        end associate
        if (pieces(k)%tok == 0) cycle
        if (.not. is_code_kind(tokens%tok(pieces(k)%tok)%kind)) cycle
        if (pieces(k)%tok == first .and. tokens%tok(first)%kind == TK_INT) cycle   ! a statement label
        do m = k + 1, size(pieces)
            if (pieces(m)%tok == 0) cycle
            if (is_code_kind(tokens%tok(pieces(m)%tok)%kind) .and. .not. tokens%tok(pieces(m)%tok)%glued) then
                width = total
                return
            end if
            exit
        end do
    end do
end function first_piece_width

integer function line_width(w, src, tokens, first, lend) result(width)
    !! Width of tokens `first:lend` as they will be written on one line, without the line break and
    !! without a trailing comment (compilers only limit the length of the code). A comment on a line
    !! of its own counts.
    type(writer_t), intent(in) :: w            !! the output and the alignment state
    character(len=*), intent(in) :: src        !! the source text
    type(token_list_t), intent(in) :: tokens   !! its tokens
    integer, intent(in) :: first               !! first token of the part of the line to measure
    integer, intent(in) :: lend                !! last token of the line, its line break if it has one
    type(piece_t), allocatable :: pieces(:)
    integer :: k, j, before_blank

    call line_pieces(w, src, tokens, first, lend, pieces)
    width = 0
    before_blank = 0
    do k = 1, size(pieces)
        if (pieces(k)%tok > 0 .and. k > 1) then
            if (tokens%tok(pieces(k)%tok)%kind == TK_COMMENT) then
                width = before_blank            ! a trailing comment, and the blanks before it
                return
            end if
        end if
        if (pieces(k)%blanks > 0) then
            width = width + pieces(k)%blanks
            cycle
        end if
        associate (text => src(pieces(k)%first:pieces(k)%last))
            if (pieces(k)%tok > 0) before_blank = width + utf8_width(text)
            j = scan(text, achar(10)//achar(13))
            if (j > 0) then                       ! a line break, or a token continued on the next line
                width = width + utf8_width(text(1:j - 1))
                return
            end if
            width = width + utf8_width(text)
        end associate
    end do
end function line_width

subroutine line_pieces(w, src, tokens, first, lend, pieces)
    !! The pieces of output for tokens `first:lend` of a line: the tokens, with the blanks between them
    !! adjusted by the whitespace rules and trailing blanks removed.
    type(writer_t), intent(in) :: w                        !! the output and the alignment state
    character(len=*), intent(in) :: src                    !! the source text
    type(token_list_t), intent(in) :: tokens               !! its tokens
    integer, intent(in) :: first                           !! first token of the part of the line
    integer, intent(in) :: lend                            !! last token of the line, its line break if it has one
    type(piece_t), allocatable, intent(out) :: pieces(:)   !! the pieces, in order
    integer :: t, n, g, last

    allocate (pieces(2*(lend - first + 1) + 1))
    n = 0
    do t = first, lend
        if (tokens%tok(t)%kind == TK_SPACE) then
            if (t == lend) cycle
            if (tokens%tok(t + 1)%kind == TK_NEWLINE) cycle
            g = -1
            ! blanks between two code tokens may be adjusted by the rule for the second one, and
            ! blanks before a trailing comment by the comment spacing
            if (t > first .and. t < lend) then
                if (is_code_kind(tokens%tok(t - 1)%kind) .and. is_code_kind(tokens%tok(t + 1)%kind)) then
                    g = w%gap(t + 1)
                else if (tokens%tok(t + 1)%kind == TK_COMMENT) then
                    g = w%gap(t + 1)
                end if
                if (g == 0) cycle
            end if
            call add(0, tokens%tok(t)%first, tokens%tok(t)%last, max(g, 0))
            cycle
        end if
        if (t > first) then
            if (is_code_kind(tokens%tok(t)%kind) .and. is_code_kind(tokens%tok(t - 1)%kind)) then
                g = w%gap(t)                                   ! no blank in the input
                if (g == GAP_MIN1) then
                    call add(0, 1, 0, 1)
                else if (g > 0) then
                    call add(0, 1, 0, g)
                end if
            else if (tokens%tok(t)%kind == TK_COMMENT .and. tokens%tok(t - 1)%kind /= TK_SPACE) then
                if (w%gap(t) > 0) call add(0, 1, 0, w%gap(t))  ! a trailing comment right after the code
            end if
        end if
        last = tokens%tok(t)%last
        if (tokens%tok(t)%kind == TK_COMMENT) then       ! without trailing blanks and tabs
            do while (last >= tokens%tok(t)%first)
                if (src(last:last) /= ' ' .and. src(last:last) /= achar(9)) exit
                last = last - 1
            end do
        end if
        call add(t, tokens%tok(t)%first, last, 0)
    end do
    pieces = pieces(1:n)

contains

    subroutine add(tok, from, to, blanks)
        !! Append a piece with these components (see [[piece_t]]).
        integer, intent(in) :: tok, from, to, blanks   !! its `tok`, `first`, `last` and `blanks`
        n = n + 1
        pieces(n) = piece_t(tok, from, to, blanks)
    end subroutine add

end subroutine line_pieces

subroutine put(w, text)
    !! Append `text` and track the output column.
    type(writer_t), intent(inout) :: w     !! the output and the alignment state
    character(len=*), intent(in) :: text   !! text to append; it may contain line breaks
    integer :: j
    call w%buf%append(text)
    j = scan(text, achar(10)//achar(13), back=.true.)
    if (j > 0) then
        w%col = utf8_width(text(j + 1:))
    else
        w%col = w%col + utf8_width(text)
    end if
end subroutine put

subroutine emit_range(w, src, tokens, first, last)
    !! Append tokens unchanged.
    type(writer_t), intent(inout) :: w         !! the output and the alignment state
    character(len=*), intent(in) :: src        !! the source text
    type(token_list_t), intent(in) :: tokens   !! its tokens
    integer, intent(in) :: first, last         !! the tokens `first:last` to append
    integer :: j
    do j = first, last
        call put(w, token_text(src, tokens%tok(j)))
    end do
end subroutine emit_range

subroutine emit_fypp_line(w, src, tokens, s, ind)
    !! A preprocessor line: a fypp directive (`#:`, `#!`, `$:`, `@:`) is indented by `ind`; a cpp line
    !! is written as it is. Continuation lines of the directive are not changed.
    type(writer_t), intent(inout) :: w            !! the output and the alignment state
    character(len=*), intent(in) :: src           !! the source text
    type(token_list_t), intent(in) :: tokens      !! its tokens
    type(statement_t), intent(in) :: s            !! the line, a preprocessor item
    integer, intent(in) :: ind                    !! indentation, in blanks
    integer :: f
    f = first_non_blank(tokens, s%first, s%last)
    if (f > s%last) then
        call emit_range(w, src, tokens, s%first, s%last)
        return
    end if
    associate (t => tokens%tok(f))
        if (t%kind /= TK_PREPROC .or. t%last == t%first) then
            call emit_range(w, src, tokens, s%first, s%last)
        else if (src(t%first:t%first) == '#' .and. index(':!', src(t%first + 1:t%first + 1)) == 0) then
            call emit_range(w, src, tokens, s%first, s%last)         ! cpp
        else
            call put(w, repeat(' ', ind))
            call emit_range(w, src, tokens, f, s%last)
        end if
    end associate
end subroutine emit_fypp_line

subroutine emit_blank(w, src, tokens, s)
    !! A blank line: only its line break (and a byte order mark) is kept.
    type(writer_t), intent(inout) :: w         !! the output and the alignment state
    character(len=*), intent(in) :: src        !! the source text
    type(token_list_t), intent(in) :: tokens   !! its tokens
    type(statement_t), intent(in) :: s         !! the blank line item
    integer :: j
    do j = s%first, s%last
        if (tokens%tok(j)%kind == TK_NEWLINE .or. tokens%tok(j)%kind == TK_BOM) &
            call put(w, token_text(src, tokens%tok(j)))
    end do
end subroutine emit_blank

subroutine emit_comment_line(w, src, tokens, s, ind, opts)
    !! A comment line, re-indented to `ind`. A comment that lines up with the comment on the line
    !! above (a continued trailing comment) stays lined up with it. Comment lines directly after a
    !! statement that are indented more than it keep their extra indentation. With `keep_column1_comments`, a
    !! comment that starts in column 1 stays there.
    type(writer_t), intent(inout) :: w           !! the output and the alignment state
    character(len=*), intent(in) :: src          !! the source text
    type(token_list_t), intent(in) :: tokens     !! its tokens
    type(statement_t), intent(in) :: s           !! the comment line item
    integer, intent(in) :: ind                   !! indentation of the code around it, in blanks
    type(format_options_t), intent(in) :: opts   !! the formatting options
    integer :: j, col

    if (.not. opts%indent_comments) then
        call emit_range(w, src, tokens, s%first, s%last)
        w%comment_in = -1
        return
    end if
    do j = s%first, s%last
        select case (tokens%tok(j)%kind)
        case (TK_BOM, TK_NEWLINE)
            call put(w, token_text(src, tokens%tok(j)))
        case (TK_COMMENT)
            if (opts%keep_column1_comments .and. input_column(src, tokens%tok(j)) == 0) then
                col = 0                         ! a comment in column 1 stays there
                w%comment_in = -1
            else
                col = ind
                ! comments directly after a statement and indented deeper than it (such as FORD
                ! `!!` documentation) keep their extra indentation
                if (w%stmt_in >= 0) col = max(ind, w%stmt_out + input_column(src, tokens%tok(j)) - w%stmt_in)
                col = comment_column(w, src, tokens, j, col, fallback=ind)
            end if
            call put(w, repeat(' ', col))
            call put(w, trim_blanks(token_text(src, tokens%tok(j))))
        end select
    end do
end subroutine emit_comment_line

integer function comment_column(w, src, tokens, j, default, fallback) result(col)
    !! Output column for the comment-only line with comment token `j`: lined up with the comment on
    !! the line above if it was lined up with it in the input, otherwise `default`. If the line is
    !! too long there, the column it had, or `fallback` first if that column is left of it. Records
    !! the comment for the next line.
    !!
    !! `fallback` is the least column that `default` can be, the indentation of the code around the
    !! comment. A comment that kept a column left of it would get `fallback` or more when the result
    !! is formatted again, and that may fit, so it gets `fallback` now.
    type(writer_t), intent(inout) :: w         !! the output and the alignment state
    character(len=*), intent(in) :: src        !! the source text
    type(token_list_t), intent(in) :: tokens   !! its tokens
    integer, intent(in) :: j                   !! the comment token
    integer, intent(in) :: default             !! column to use if it is not lined up with the comment above
    integer, intent(in), optional :: fallback  !! column to try if the line is too long there (default: `default`)
    integer :: in_col, second
    in_col = input_column(src, tokens%tok(j))
    col = default
    if (w%comment_in >= 0 .and. in_col == w%comment_in) col = w%comment_out
    second = default
    if (present(fallback)) then
        if (in_col < fallback) second = fallback
    end if
    col = fitting_column(w, src, tokens, j, j, [col, default, second, in_col], always_original=.true.)
    w%comment_in = in_col
    w%comment_out = col
end function comment_column

pure integer function input_column(src, t) result(col)
    !! Column of token `t` in the input (characters before it on its line).
    character(len=*), intent(in) :: src   !! the source text
    type(token_t), intent(in) :: t        !! a token of `src`
    integer :: j
    j = scan(src(1:t%first - 1), achar(10)//achar(13), back=.true.)
    col = utf8_width(src(j + 1:t%first - 1))
end function input_column

subroutine emit_statement(w, src, tokens, s, labeled, ind, opts)
    !! A code statement, with its continuation lines and the comment, blank and preprocessor lines
    !! between them. The first line is indented to `ind`; a statement label stays at the start of
    !! the line.
    type(writer_t), intent(inout) :: w           !! the output and the alignment state
    character(len=*), intent(in) :: src          !! the source text
    type(token_list_t), intent(in) :: tokens     !! its tokens
    type(statement_t), intent(in) :: s           !! the code statement
    logical, intent(in) :: labeled               !! the statement has a statement label
    integer, intent(in) :: ind                   !! indentation of the statement, in blanks
    type(format_options_t), intent(in) :: opts   !! the formatting options
    integer :: j, lend, f
    logical :: first_line, mid_line

    w%nbrackets = 0
    w%anchor_col = -1
    w%pending_anchor = 0
    w%pending_bracket = .false.
    w%separated = .false.
    w%declaration = .false.
    w%prev = 0
    ! a statement after `;` starts in the middle of a line
    mid_line = .false.
    if (s%first > 1) mid_line = tokens%tok(s%first - 1)%kind /= TK_NEWLINE .and. tokens%tok(s%first - 1)%kind /= TK_BOM
    first_line = .true.
    j = s%first
    do while (j <= s%last)
        lend = j
        do while (lend < s%last)
            if (tokens%tok(lend)%kind == TK_NEWLINE) exit
            lend = lend + 1
        end do
        if (tokens%tok(j)%kind == TK_BOM) then
            call put(w, token_text(src, tokens%tok(j)))
            j = j + 1
        end if
        f = first_non_blank(tokens, j, lend)
        w%line_comment = .false.

        if (f > lend) then
            continue                                            ! nothing left on the line
        else if (tokens%tok(f)%kind == TK_NEWLINE) then
            call put(w, token_text(src, tokens%tok(f)))         ! blank line
        else if (tokens%tok(f)%kind == TK_PREPROC) then
            call emit_range(w, src, tokens, j, lend)
        else if (tokens%tok(f)%kind == TK_COMMENT) then
            call put(w, repeat(' ', comment_column(w, src, tokens, f, ind + opts%continuation_indent)))
            call emit_body(w, src, tokens, f, lend)
            w%line_comment = .true.
        else if (first_line) then
            if (mid_line) then
                call emit_body(w, src, tokens, j, lend)
            else if (labeled .and. tokens%tok(f)%kind == TK_INT) then
                call put(w, token_text(src, tokens%tok(f)))
                call put(w, repeat(' ', max(1, ind - w%col)))
                call start_statement(first_non_blank(tokens, f + 1, lend))   ! the code after the label
                call emit_body(w, src, tokens, first_non_blank(tokens, f + 1, lend), lend)
            else
                call put(w, repeat(' ', fitting_column(w, src, tokens, f, lend, &
                                                       [ind, input_column(src, tokens%tok(f))])))
                call start_statement(f)
                call emit_body(w, src, tokens, f, lend)
            end if
            first_line = .false.
        else
            call emit_continuation(w, src, tokens, f, lend, continuation_target(w, ind, opts), &
                                   ind + opts%continuation_indent)
        end if
        if (.not. w%line_comment) w%comment_in = -1
        w%pending_anchor = 0
        w%pending_bracket = .false.
        j = lend + 1
    end do
contains

    subroutine start_statement(f)
        !! Record where the statement starting with token `f` begins, for comment lines after it.
        integer, intent(in) :: f   !! first code token of the statement, after any label
        w%stmt_in = -1
        if (f > s%last) return
        w%stmt_in = input_column(src, tokens%tok(f))
        w%stmt_out = w%col
        w%generic = token_lower(src, tokens%tok(f)) == 'generic'
    end subroutine start_statement

end subroutine emit_statement

pure integer function continuation_target(w, ind, opts) result(target)
    !! Column for the code of a continuation line: the first item after the innermost open
    !! bracket; outside brackets, the first item after an assignment, a `use` statement's `only:`
    !! or a declaration's `::`; otherwise a fixed indent.
    type(writer_t), intent(in) :: w              !! the output and the alignment state
    integer, intent(in) :: ind                   !! indentation of the statement, in blanks
    type(format_options_t), intent(in) :: opts   !! the formatting options
    integer :: a
    target = ind + opts%continuation_indent
    if (opts%continuation /= CONT_ALIGN) return
    if (w%nbrackets > 0) then
        if (w%bracket_first(w%nbrackets) >= 0) target = w%bracket_first(w%nbrackets)
        return
    end if
    do a = 1, size(w%anchor_col)
        if (w%anchor_col(a) >= 0) then
            target = w%anchor_col(a)
            return
        end if
    end do
end function continuation_target

subroutine emit_continuation(w, src, tokens, f, lend, aligned, indented)
    !! A continuation line whose first non-blank token is `f`, with its code starting at the column
    !! `aligned`, or at `indented` or its original column if that would make the line too long.
    type(writer_t), intent(inout) :: w         !! the output and the alignment state
    character(len=*), intent(in) :: src        !! the source text
    type(token_list_t), intent(in) :: tokens   !! its tokens
    integer, intent(in) :: f                   !! first non-blank token of the line
    integer, intent(in) :: lend                !! last token of the line, its line break if it has one
    integer, intent(in) :: aligned             !! preferred column for the code (see [[continuation_target]])
    integer, intent(in) :: indented            !! column for the code with a fixed continuation indent
    integer :: g, target, orig

    if (tokens%tok(f)%kind /= TK_CONT) then
        target = fitting_column(w, src, tokens, f, lend, [aligned, indented, input_column(src, tokens%tok(f))])
        call put(w, repeat(' ', target))
        call emit_body(w, src, tokens, f, lend)
        return
    end if
    ! a leading `&`, placed so that the code after it starts at the target column
    orig = input_column(src, tokens%tok(f))
    g = f + 1
    if (g <= lend) then
        if (is_code_kind(tokens%tok(g)%kind)) then
            ! `&code`: keep them together
            target = fitting_column(w, src, tokens, f, lend, [aligned - 1, indented - 1, orig], g, 1)
            call put(w, repeat(' ', target)//'&')
            call emit_body(w, src, tokens, g, lend)
            return
        end if
    end if
    g = first_non_blank(tokens, g, lend)
    target = fitting_column(w, src, tokens, f, lend, [aligned - 2, indented - 2, orig], g, 2)
    call put(w, repeat(' ', target)//'&')
    if (g <= lend) then
        if (tokens%tok(g)%kind /= TK_NEWLINE) call put(w, ' ')
    end if
    call emit_body(w, src, tokens, g, lend)
end subroutine emit_continuation

subroutine emit_body(w, src, tokens, first, lend)
    !! Tokens `first:lend` of a line (see [[line_pieces]]), while tracking open brackets and the
    !! anchors for aligning continuation lines.
    type(writer_t), intent(inout) :: w         !! the output and the alignment state
    character(len=*), intent(in) :: src        !! the source text
    type(token_list_t), intent(in) :: tokens   !! its tokens
    integer, intent(in) :: first               !! first token to write
    integer, intent(in) :: lend                !! last token of the line, its line break if it has one
    type(piece_t), allocatable :: pieces(:)
    integer :: k, t, ka, kb
    character(len=:), allocatable :: text

    call line_pieces(w, src, tokens, first, lend, pieces)
    do k = 1, size(pieces)
        t = pieces(k)%tok
        if (pieces(k)%blanks > 0) then
            call put(w, repeat(' ', pieces(k)%blanks))
            cycle
        end if
        if (t == 0) then
            call put(w, src(pieces(k)%first:pieces(k)%last))
            cycle
        end if
        if (w%cases%whole(t) == CASE_KEEP .and. w%cases%part(t) == CASE_KEEP) then
            call write_token(t, src(pieces(k)%first:pieces(k)%last))     ! without a copy
            cycle
        end if
        text = src(pieces(k)%first:pieces(k)%last)
        if (w%cases%whole(t) /= CASE_KEEP) text = to_case(text, w%cases%whole(t) == CASE_UPPER)
        if (w%cases%part(t) /= CASE_KEEP) then
            call kind_part(text, tokens%tok(t)%kind, ka, kb)
            if (kb >= ka) text(ka:kb) = to_case(text(ka:kb), w%cases%part(t) == CASE_UPPER)
        end if
        call write_token(t, text)
    end do

contains

    subroutine write_token(t, text)
        !! Write token `t` as `text` (its text with the letter case applied), tracking brackets,
        !! anchors and trailing comments.
        integer, intent(in) :: t                 !! index into the token list
        character(len=*), intent(in) :: text     !! the text to write
        if (tokens%tok(t)%kind == TK_COMMENT) then
            if (.not. w%line_comment) then           ! a trailing comment: later lines may line up with it
                w%comment_in = input_column(src, tokens%tok(t))
                w%comment_out = w%col
                w%line_comment = .true.
            end if
        end if
        if (.not. is_code_kind(tokens%tok(t)%kind)) then
            call put(w, text)
            return
        end if
        if (w%pending_bracket) w%bracket_first(w%nbrackets) = w%col
        if (w%pending_anchor > 0) w%anchor_col(w%pending_anchor) = w%col
        w%pending_bracket = .false.
        w%pending_anchor = 0
        call put(w, text)
        if (tokens%tok(t)%kind == TK_OP) then
            select case (text)
            case ('(', '[')
                if (.not. allocated(w%bracket_first)) allocate (w%bracket_first(16))
                if (w%nbrackets == size(w%bracket_first)) w%bracket_first = [w%bracket_first, w%bracket_first]
                w%nbrackets = w%nbrackets + 1
                w%bracket_first(w%nbrackets) = -1
                w%pending_bracket = .true.
            case (')', ']')
                if (w%nbrackets > 0) w%nbrackets = w%nbrackets - 1
            case default
                if (w%nbrackets == 0) call top_level_operator(text)
            end select
        end if
        w%prev = t
    end subroutine write_token

    subroutine top_level_operator(op)
        !! Record alignment anchors at a top-level operator.
        character(len=*), intent(in) :: op   !! text of the operator
        select case (op)
        case ('=', '=>')
            ! an assignment, unless a `,` or `:` came first (`use m, only: a => b`, `integer :: n = 1`),
            ! or the bindings of `generic :: name => a, b`
            if (.not. w%separated) then
                call anchor(ANCHOR_ASSIGN)
            else if (op == '=>' .and. w%generic .and. w%declaration) then
                call anchor(ANCHOR_ASSIGN)
            end if
        case ('::')
            call anchor(ANCHOR_DECL)
            w%separated = .true.
            w%declaration = .true.
        case (':')
            if (w%prev > 0) then
                if (token_lower(src, tokens%tok(w%prev)) == 'only') call anchor(ANCHOR_ONLY)
            end if
            w%separated = .true.
        case (',')
            w%separated = .true.
        end select
    end subroutine top_level_operator

    subroutine anchor(a)
        !! Make the next code token the first item after anchor `a`, unless that anchor is already set.
        integer, intent(in) :: a   !! `ANCHOR_ASSIGN`, `ANCHOR_ONLY` or `ANCHOR_DECL`
        if (w%anchor_col(a) < 0) w%pending_anchor = a
    end subroutine anchor
end subroutine emit_body

pure integer function first_non_blank(tokens, first, last) result(f)
    !! First token in `first:last` that is not a blank, or `last + 1`.
    type(token_list_t), intent(in) :: tokens   !! the token list
    integer, intent(in) :: first, last         !! the token range to search
    do f = first, last
        if (tokens%tok(f)%kind /= TK_SPACE) return
    end do
    f = last + 1
end function first_non_blank

pure function to_case(text, upper) result(t)
    !! `text` in ASCII upper or lower case.
    character(len=*), intent(in) :: text   !! the text to convert
    logical, intent(in) :: upper           !! true for upper case, false for lower case
    character(len=len(text)) :: t
    integer :: k, c
    t = text
    do k = 1, len(t)
        c = iachar(t(k:k))
        if (upper .and. c >= iachar('a') .and. c <= iachar('z')) t(k:k) = achar(c - 32)
        if (.not. upper .and. c >= iachar('A') .and. c <= iachar('Z')) t(k:k) = achar(c + 32)
    end do
end function to_case

pure function trim_blanks(text) result(t)
    !! `text` without trailing blanks and tabs.
    character(len=*), intent(in) :: text   !! the text to trim
    character(len=:), allocatable :: t
    integer :: n
    n = len(text)
    do while (n > 0)
        if (text(n:n) /= ' ' .and. text(n:n) /= achar(9)) exit
        n = n - 1
    end do
    t = text(1:n)
end function trim_blanks

end module ffmt_layout
