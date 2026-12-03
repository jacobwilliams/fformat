module ffmt_rewrite
!! Rewrites that change the code, not only its layout, applied to the text before it is formatted
!! (like [[convert_relational]] and [[sort_use]]):
!!
!! - keywords that may be written as one word or two (`endif` and `end if`, `elseif`, `selectcase`,
!!   `goto`, `doubleprecision`, ...), split or joined where they lead a statement;
!! - the `end` of a program unit or procedure completed with its kind and name (`end` becomes
!!   `end subroutine s`);
!! - `::` added to declarations without attributes (`integer n` becomes `integer :: n`);
!! - `;` at the end of a line removed.
!!
!! Each rewrite is made only where the block structure ([[analyze_structure]]) shows what the
!! statement is, so a variable named like a keyword (`endif = 1`) is left alone. Protected items
!! (formatter directives) are not changed.
!!
!! The safety check of [[format_text]] compares the code of the input and the result in the form
!! [[canonical_marks]] gives, in which these rewrites make no difference: compound keywords joined,
!! the kind and name after the `end` of a program unit or procedure dropped, the `::` of a
!! declaration dropped and `;` at the end of a line dropped.
use ffmt_tokens
use ffmt_statements
use ffmt_source, only: source_t, parse_source, set_views
use ffmt_structure, only: structure_t, analyze_structure, diagnostic_t
use ffmt_constructs
use ffmt_options
use ffmt_strings, only: string_builder_t
implicit none
private

public :: rewrite_code, rewrites_code, canonical_marks, trailing_semicolon

integer, parameter :: KW_LEN = 16
character(len=*), parameter :: COMPOUND(*) = [character(len=KW_LEN) :: &
                                              'end associate', 'end block data', 'end block', 'end critical', &
                                              'end do', 'end enum', 'end forall', 'end function', 'end if', &
                                              'end interface', 'end module', 'end procedure', 'end program', &
                                              'end select', 'end submodule', 'end subroutine', 'end team', &
                                              'end type', 'end where', 'else if', 'else where', 'select case', &
                                              'select type', 'select rank', 'block data', 'change team', &
                                              'double precision', 'go to']
    !! Keywords that may be written as one word or two, in their two-word spelling.
character(len=*), parameter :: ONE_WORD(*) = [character(len=KW_LEN) :: &
                                              'endassociate', 'endblockdata', 'endblock', 'endcritical', &
                                              'enddo', 'endenum', 'endforall', 'endfunction', 'endif', &
                                              'endinterface', 'endmodule', 'endprocedure', 'endprogram', &
                                              'endselect', 'endsubmodule', 'endsubroutine', 'endteam', &
                                              'endtype', 'endwhere', 'elseif', 'elsewhere', 'selectcase', &
                                              'selecttype', 'selectrank', 'blockdata', 'changeteam', &
                                              'doubleprecision', 'goto']
    !! The same keywords as one word, in the same order.
character(len=*), parameter :: NOT_JOINED(*) = [character(len=KW_LEN) :: 'select rank', 'change team']
    !! Those the standard does not allow as one word (F2023 6.3.2.2): split, but never joined.
character(len=*), parameter :: UNIT_ENDS(*) = [character(len=KW_LEN) :: &
                                               'end', 'endfunction', 'endsubroutine', 'endmodule', &
                                               'endsubmodule', 'endprogram', 'endprocedure', 'endblockdata']
    !! The leading word, joined, of the `end` statements that [[canonical_marks]] reduces to `end`.
character(len=*), parameter :: TYPE_WORDS(*) = [character(len=KW_LEN) :: &
                                                'integer', 'real', 'complex', 'logical', 'character', &
                                                'doubleprecision', 'doublecomplex', 'type', 'class']
    !! Leading words, joined, of the declarations whose `::` [[canonical_marks]] drops.

type :: edit_t
    !! Replace bytes `first:last` of the text (none if `last < first`) by `text`.
    integer :: first = 1
    integer :: last = 0
    character(len=:), allocatable :: text
end type edit_t

contains

pure logical function rewrites_code(opts)
    !! True if `opts` asks for a rewrite of this module.
    type(format_options_t), intent(in) :: opts   !! the formatting options
    rewrites_code = opts%compound_keywords /= KW_KEEP .or. opts%named_ends .or. opts%double_colon .or. &
                    opts%remove_semicolons
end function rewrites_code

function rewrite_code(src, opts) result(out)
    !! `src` with the rewrites that `opts` asks for (see the module description).
    character(len=*), intent(in) :: src           !! the source text
    type(format_options_t), intent(in) :: opts    !! the formatting options
    character(len=:), allocatable :: out
    type(source_t) :: source
    type(statement_view_t), allocatable :: views(:)
    type(structure_t) :: st
    type(diagnostic_t), allocatable :: diags(:)
    type(edit_t), allocatable :: edits(:)
    integer :: k, nedits

    if (.not. rewrites_code(opts)) then
        out = src
        return
    end if
    call parse_source(src, source)
    call set_views(source, views)
    call analyze_structure(source, views, st, diags)
    allocate (edits(16))
    nedits = 0
    associate (tokens => source%tokens, stmts => source%stmts)
        do k = 1, stmts%n
            if (stmts%s(k)%kind /= SK_CODE .or. source%keep(k)) cycle
            ! `;` are not in the views, and a statement may be only one
            if (opts%remove_semicolons) call remove_semicolons(stmts%s(k))
            if (views(k)%n == 0) cycle
            call statement_edits(k)
        end do
    end associate
    out = apply_edits(src, edits(1:nedits))

contains

    subroutine statement_edits(k)
        !! The edits of item `k`, a code statement.
        integer, intent(in) :: k   !! index into the items
        integer :: p, m, e
        logical :: done

        associate (v => views(k), info => st%info(k))
            p = leading_word(v)
            done = .false.
            if (opts%named_ends .and. info%role == ROLE_CLOSE .and. p > 0) call named_end(k, p, done)
            if (.not. done .and. opts%compound_keywords /= KW_KEEP .and. p > 0) then
                call match_compound(v, p, m, e, same_line=.true.)
                if (m > 0) then
                    if (is_keyword_use(v, info, p, m, e)) &
                        call replace_words(v, p, m, render(e, words_text(v, p, m), opts%compound_keywords))
                end if
            end if
            if (opts%double_colon .and. info%role == ROLE_NONE .and. v%first == 1) call add_double_colon(v)
        end associate
    end subroutine statement_edits

    subroutine named_end(k, p, done)
        !! If item `k` is the `end` of a program unit or procedure without its name, complete it with
        !! the kind and name (and spell its keywords as `compound_keywords` asks).
        integer, intent(in) :: k     !! index into the items
        integer, intent(in) :: p     !! code token of the `end` (see [[leading_word]])
        logical, intent(out) :: done !! the statement was handled: no other keyword edit for it
        character(len=:), allocatable :: kind_word, name, end_text, text
        integer :: m, e, style
        logical :: upper

        done = .false.
        kind_word = unit_kind(st%closed(k))
        if (len(kind_word) == 0) return
        associate (v => views(k))
            if (v%word(p) == 'end') then
                m = 1                       ! a bare `end`, or `end` with the kind as a separate word
                if (p < v%n) then
                    call match_compound(v, p, m, e, same_line=.true.)
                    if (m == 0) return      ! `end` followed by something else
                end if
            else
                call match_compound(v, p, m, e, same_line=.true.)
                if (m == 0) return          ! `endsubroutine` written on more than one line
            end if
            if (p + m - 1 < v%n) return     ! a name is there already
            if (.not. same_line(v, p, v%n)) return
            name = ''
            if (st%opener(k) > 0) name = unit_name(src, source%tokens, views(st%opener(k)), st%closed(k))
            style = opts%compound_keywords
            ! leave the spelling as it is: one word if it was one
            if (style == KW_KEEP) style = merge(KW_JOIN, KW_SPLIT, m == 1)
            end_text = words_text(v, p, m)
            upper = is_upper(end_text)
            if (m == 1 .and. v%word(p) == 'end') then
                ! add the kind, spelled as asked (two words unless joining), in the case of the `end`
                if (upper) kind_word = to_upper(kind_word)
                if (opts%compound_keywords == KW_JOIN) then
                    text = end_text//no_blanks(kind_word)
                else
                    text = end_text//' '//kind_word
                end if
            else
                text = render(e, end_text, style)
            end if
            if (len(name) > 0) text = text//' '//name
            call replace_words(v, p, m, text)
        end associate
        done = .true.
    end subroutine named_end

    subroutine add_double_colon(v)
        !! Add `::` after the type of a declaration that has no attributes (`integer n`).
        type(statement_view_t), intent(in) :: v   !! the statement
        integer :: j, t
        j = after_type_spec(v)
        if (j == 0) return
        if (v%kind_of(j) /= TK_NAME) return
        if (v%word(j) == 'function') return
        do t = 1, v%n
            if (v%depth(t) /= 0) cycle
            ! not a declaration without attributes: a function statement, `::` already there, or an
            ! initialization in the old style (`integer n /1/`) or that needs `::`
            if (v%is(t, '::') .or. v%is(t, '/') .or. v%is(t, '=') .or. v%is(t, '=>') .or. v%is(t, 'function')) return
        end do
        call add_edit(source%tokens%tok(v%code(j - 1))%last + 1, source%tokens%tok(v%code(j - 1))%last, ' ::')
    end subroutine add_double_colon

    subroutine remove_semicolons(s)
        !! Remove the `;` at the end of the lines of item `s`, with a blank before it.
        type(statement_t), intent(in) :: s   !! a code statement
        integer :: t, first
        associate (tokens => source%tokens)
            do t = s%first, s%last
                if (tokens%tok(t)%kind /= TK_OP) cycle
                if (token_text(source%text, tokens%tok(t)) /= ';') cycle
                if (.not. trailing_semicolon(source%text, tokens, t)) cycle
                if (first_on_line(tokens, t)) cycle
                first = t
                if (tokens%tok(t - 1)%kind == TK_SPACE .and. .not. is_semicolon(source%text, tokens, t - 2)) first = t - 1
                call add_edit(tokens%tok(first)%first, tokens%tok(t)%last, '')
            end do
        end associate
    end subroutine remove_semicolons

    subroutine replace_words(v, p, m, text)
        !! Replace code tokens `p:p+m-1` of `v`, and what is between them, by `text`, if it differs.
        type(statement_view_t), intent(in) :: v   !! the statement
        integer, intent(in) :: p, m               !! first code token and number of tokens
        character(len=*), intent(in) :: text      !! the new text
        integer :: a, b
        a = source%tokens%tok(v%code(p))%first
        b = source%tokens%tok(v%code(p + m - 1))%last
        if (src(a:b) == text .and. len(text) == b - a + 1) return
        call add_edit(a, b, text)
    end subroutine replace_words

    subroutine add_edit(first, last, text)
        !! Record an edit.
        integer, intent(in) :: first, last        !! the bytes to replace (none if `last < first`)
        character(len=*), intent(in) :: text      !! their replacement
        type(edit_t), allocatable :: tmp(:)
        if (nedits == size(edits)) then
            allocate (tmp(2*nedits))
            tmp(1:nedits) = edits(1:nedits)
            call move_alloc(tmp, edits)
        end if
        nedits = nedits + 1
        edits(nedits)%first = first
        edits(nedits)%last = last
        edits(nedits)%text = text
    end subroutine add_edit

    function words_text(v, p, m) result(text)
        !! The text of code tokens `p:p+m-1` of `v` joined without blanks.
        type(statement_view_t), intent(in) :: v   !! the statement
        integer, intent(in) :: p, m               !! first code token and number of tokens
        character(len=:), allocatable :: text
        integer :: j
        text = ''
        do j = p, p + m - 1
            text = text//token_text(src, source%tokens%tok(v%code(j)))
        end do
    end function words_text

    logical function same_line(v, a, b)
        !! True if code tokens `a:b` of `v` are on one line.
        type(statement_view_t), intent(in) :: v   !! the statement
        integer, intent(in) :: a, b               !! first and last code token
        integer :: t
        same_line = .false.
        do t = v%code(a), v%code(b)
            if (source%tokens%tok(t)%kind == TK_NEWLINE) return
        end do
        same_line = .true.
    end function same_line

    logical function is_keyword_use(v, info, p, m, e)
        !! True if the words `p:p+m-1`, matching `COMPOUND(e)`, are that keyword in this statement.
        type(statement_view_t), intent(in) :: v   !! the statement
        type(stmt_info_t), intent(in) :: info     !! its classification
        integer, intent(in) :: p, m, e            !! first code token, number of tokens, keyword
        integer :: t, j
        character(len=:), allocatable :: kw
        kw = trim(COMPOUND(e))
        if (index(kw, 'end ') == 1) then
            is_keyword_use = info%role == ROLE_CLOSE
        else if (index(kw, 'else ') == 1) then
            is_keyword_use = info%role == ROLE_MIDDLE
        else if (index(kw, 'select ') == 1) then
            is_keyword_use = info%role == ROLE_OPEN .and. info%construct == C_SELECT
        else if (kw == 'block data') then
            is_keyword_use = info%role == ROLE_OPEN .and. info%construct == C_BLOCK_DATA
        else if (kw == 'change team') then
            is_keyword_use = info%role == ROLE_OPEN .and. info%construct == C_TEAM
        else if (kw == 'go to') then
            ! `go to 10` or `go to (10, 20) i`, not an assignment to an array `goto`
            j = p + m
            is_keyword_use = info%role == ROLE_NONE .and. (v%kind_of(j) == TK_INT .or. v%is(j, '('))
            do t = 1, v%n
                if (v%depth(t) == 0 .and. (v%is(t, '=') .or. v%is(t, '=>'))) is_keyword_use = .false.
            end do
        else if (kw == 'double precision') then
            ! a declaration or function statement, not an assignment to a variable `double`
            j = p + m
            is_keyword_use = j <= v%n .and. .not. (v%is(j, '=') .or. v%is(j, '=>') .or. v%is(j, '%') .or. &
                                                   v%is(j, '('))
        else
            is_keyword_use = .false.
        end if
    end function is_keyword_use

end function rewrite_code

pure integer function leading_word(v) result(p)
    !! Code token of the first word of statement `v` after its label and construct name (`outer: do`),
    !! or 0 if it does not start with a name.
    type(statement_view_t), intent(in) :: v   !! the statement
    integer :: j
    p = 0
    if (v%n == 0) return
    p = v%first
    j = p
    do while (j < v%n)
        if (v%kind_of(j) /= TK_NAME .and. v%kind_of(j) /= TK_FYPP) exit
        j = j + 1
    end do
    if (j > p .and. j < v%n .and. v%is(j, ':')) then
        if (v%depth(j) == 0) p = j + 1
    end if
    if (v%kind_of(p) /= TK_NAME) p = 0
end function leading_word

pure subroutine match_compound(v, p, m, e, same_line)
    !! The longest run of words from code token `p` of `v` that spells a keyword of `COMPOUND`, as one
    !! word, two or three (`endblockdata`, `endblock data`, `end block data`): `m` tokens, keyword `e`;
    !! `m` is 0 if there is none. With `same_line`, the words must be on one line.
    type(statement_view_t), intent(in) :: v   !! the statement
    integer, intent(in) :: p                  !! first code token
    integer, intent(out) :: m                 !! number of tokens, or 0
    integer, intent(out) :: e                 !! index into `COMPOUND`
    logical, intent(in) :: same_line          !! the words must be on one line
    integer :: n, k, j, nwords
    integer :: ends(3)
    character(len=:), allocatable :: joined

    m = 0
    e = 0
    ! every keyword starts with one of these letters: most statements stop here
    if (v%kind_of(p) /= TK_NAME) return
    if (index('ebcdgs', v%low(v%lo(p):v%lo(p))) == 0) return
    ! the run of names, at most three
    nwords = 0
    do j = p, min(p + 2, v%n)
        if (v%kind_of(j) /= TK_NAME) exit
        if (j > p .and. same_line) then
            if (v%code(j) - v%code(j - 1) > 2) exit             ! more than a blank between them
        end if
        nwords = nwords + 1
    end do
    do n = nwords, 1, -1
        joined = ''
        do j = p, p + n - 1
            joined = joined//v%word(j)
            ends(j - p + 1) = len(joined)
        end do
        do k = 1, size(ONE_WORD)
            if (ONE_WORD(k) /= joined) cycle
            if (.not. on_boundaries(trim(COMPOUND(k)), ends(1:n - 1))) cycle
            m = n
            e = k
            return
        end do
    end do

contains

    pure logical function on_boundaries(kw, cuts)
        !! True if each of `cuts` (lengths of the joined text before a token boundary) falls between
        !! two words of `kw`.
        character(len=*), intent(in) :: kw     !! the keyword, in its two-word spelling
        integer, intent(in) :: cuts(:)         !! where the tokens end in the joined text
        integer :: c, i, letters
        on_boundaries = .true.
        do c = 1, size(cuts)
            letters = 0
            do i = 1, len(kw)
                if (kw(i:i) == ' ') then
                    if (letters == cuts(c)) exit
                else
                    letters = letters + 1
                end if
            end do
            if (letters /= cuts(c) .or. i > len(kw)) then
                on_boundaries = .false.
                return
            end if
        end do
    end function on_boundaries

end subroutine match_compound

pure function render(e, text, style) result(out)
    !! `text`, the letters of keyword `COMPOUND(e)` as written (without blanks), spelled as `style`
    !! asks: split into words with one blank between, or joined (unless the standard does not allow
    !! that keyword as one word).
    integer, intent(in) :: e                  !! index into `COMPOUND`
    character(len=*), intent(in) :: text      !! the letters, in their case
    integer, intent(in) :: style              !! `KW_SPLIT` or `KW_JOIN`
    character(len=:), allocatable :: out, kw
    integer :: i, j
    kw = trim(COMPOUND(e))
    if (style == KW_JOIN .and. .not. any(NOT_JOINED == kw)) then
        out = text
        return
    end if
    out = ''
    j = 0
    do i = 1, len(kw)
        if (kw(i:i) == ' ') then
            out = out//' '
        else
            j = j + 1
            out = out//text(j:j)
        end if
    end do
end function render

pure function no_blanks(s) result(out)
    !! `s` without its blanks.
    character(len=*), intent(in) :: s
    character(len=:), allocatable :: out
    integer :: i
    out = ''
    do i = 1, len(s)
        if (s(i:i) /= ' ') out = out//s(i:i)
    end do
end function no_blanks

pure logical function is_upper(s)
    !! True if `s` has letters and none of them is lowercase.
    character(len=*), intent(in) :: s
    is_upper = scan(s, 'ABCDEFGHIJKLMNOPQRSTUVWXYZ') > 0 .and. scan(s, 'abcdefghijklmnopqrstuvwxyz') == 0
end function is_upper

pure function to_upper(s) result(out)
    !! `s` in uppercase.
    character(len=*), intent(in) :: s
    character(len=len(s)) :: out
    integer :: i
    out = s
    do i = 1, len(s)
        if (s(i:i) >= 'a' .and. s(i:i) <= 'z') out(i:i) = achar(iachar(s(i:i)) - 32)
    end do
end function to_upper

pure function unit_kind(construct) result(word)
    !! The keyword that names a program unit or procedure in its `end` statement, or `''`.
    integer, intent(in) :: construct   !! one of the `C_*` constants
    character(len=:), allocatable :: word
    select case (construct)
    case (C_SUBROUTINE)
        word = 'subroutine'
    case (C_FUNCTION)
        word = 'function'
    case (C_MODULE)
        word = 'module'
    case (C_SUBMODULE)
        word = 'submodule'
    case (C_PROGRAM)
        word = 'program'
    case (C_PROCEDURE)
        word = 'procedure'
    case (C_BLOCK_DATA)
        word = 'block data'
    case default
        word = ''
    end select
end function unit_kind

function unit_name(src, tokens, v, construct) result(name)
    !! The name that the opening statement `v` of a program unit or procedure gives it, as written,
    !! or `''` if it has none or it is not a plain name (made by fypp, for example).
    character(len=*), intent(in) :: src          !! the source text
    type(token_list_t), intent(in) :: tokens     !! its tokens
    type(statement_view_t), intent(in) :: v      !! the opening statement
    integer, intent(in) :: construct             !! what it opens
    character(len=:), allocatable :: name
    integer :: j
    logical :: found

    name = ''
    found = .false.
    j = v%first
    do while (j < v%n .and. .not. found)
        select case (construct)
        case (C_SUBROUTINE)
            found = v%word(j) == 'subroutine'
        case (C_FUNCTION)
            found = v%word(j) == 'function'
        case (C_MODULE)
            found = v%word(j) == 'module'
        case (C_PROGRAM)
            found = v%word(j) == 'program'
        case (C_PROCEDURE)
            found = v%word(j) == 'procedure'
        case (C_BLOCK_DATA)
            found = v%word(j) == 'data' .or. v%word(j) == 'blockdata'
        case (C_SUBMODULE)
            if (v%word(j) == 'submodule') then
                if (.not. v%is(j + 1, '(')) return            ! `submodule (parent) name`
                j = v%closing(j + 1)
                if (j <= 0) return
                found = .true.
            end if
        case default
            return
        end select
        j = j + 1
    end do
    if (.not. found .or. j > v%n) return
    if (v%kind_of(j) /= TK_NAME) return
    if (j < v%n) then
        ! a name continued by fypp, `name_${x}$`: written right after it, and not a `(` or `;`
        if (v%code(j + 1) == v%code(j) + 1 .and. .not. (v%is(j + 1, '(') .or. v%is(j + 1, ';'))) return
    end if
    name = token_text(src, tokens%tok(v%code(j)))
end function unit_name

pure integer function after_type_spec(v) result(j)
    !! The code token after the type of a statement that starts with one (`integer`, `real(dp)`,
    !! `character*10`, `double precision`, `type(t)`), or 0.
    type(statement_view_t), intent(in) :: v   !! the statement
    j = 0
    if (v%n < 2) return
    select case (v%word(1))
    case ('integer', 'real', 'complex', 'logical', 'character', 'doubleprecision', 'doublecomplex')
        j = 2
    case ('double')
        if (v%word(2) == 'precision' .or. v%word(2) == 'complex') j = 3
    case ('type', 'class')
        if (.not. v%is(2, '(')) return
        j = v%closing(2)
        if (j <= 0) return
        j = j + 1
        if (j > v%n) j = 0
        return
    case default
        return
    end select
    if (j > v%n) then
        j = 0
        return
    end if
    if (v%is(j, '(')) then                      ! a kind or length selector
        j = v%closing(j)
        if (j <= 0) then
            j = 0
            return
        end if
        j = j + 1
    else if (v%is(j, '*')) then                 ! `real*8`, `character*(*)`
        j = j + 1
        if (v%is(j, '(')) then
            j = v%closing(j)
            if (j <= 0) then
                j = 0
                return
            end if
        end if
        j = j + 1
    end if
    if (j > v%n) j = 0
end function after_type_spec

pure logical function is_semicolon(src, tokens, t)
    !! True if token `t` is a `;`.
    character(len=*), intent(in) :: src          !! the source text
    type(token_list_t), intent(in) :: tokens     !! its tokens
    integer, intent(in) :: t                     !! index into the token list
    is_semicolon = .false.
    if (t < 1 .or. t > tokens%n) return
    if (tokens%tok(t)%kind /= TK_OP) return
    is_semicolon = token_text(src, tokens%tok(t)) == ';'
end function is_semicolon

pure logical function trailing_semicolon(src, tokens, t)
    !! True if the `;` at token `t` ends its line: only blanks, comments and other `;` follow it there.
    character(len=*), intent(in) :: src          !! the source text
    type(token_list_t), intent(in) :: tokens     !! its tokens
    integer, intent(in) :: t                     !! index into the token list of a `;`
    integer :: u
    trailing_semicolon = .false.
    do u = t + 1, tokens%n
        select case (tokens%tok(u)%kind)
        case (TK_NEWLINE)
            exit
        case (TK_SPACE, TK_COMMENT)
            cycle
        case default
            if (.not. is_semicolon(src, tokens, u)) return
        end select
    end do
    trailing_semicolon = .true.
end function trailing_semicolon

pure logical function first_on_line(tokens, t)
    !! True if no code token comes before token `t` on its line (a line that is only `;`).
    type(token_list_t), intent(in) :: tokens     !! the tokens
    integer, intent(in) :: t                     !! index into the token list
    integer :: u
    first_on_line = .true.
    do u = t - 1, 1, -1
        if (tokens%tok(u)%kind == TK_NEWLINE .or. tokens%tok(u)%kind == TK_CONT) return
        if (is_code_kind(tokens%tok(u)%kind)) then
            first_on_line = .false.
            return
        end if
    end do
end function first_on_line

function apply_edits(src, edits) result(out)
    !! `src` with `edits` applied; they do not overlap. Applied in order of position.
    character(len=*), intent(in) :: src          !! the text
    type(edit_t), intent(in) :: edits(:)         !! the edits
    character(len=:), allocatable :: out
    type(string_builder_t) :: buf
    integer, allocatable :: order(:)
    integer :: k, j, next, tmp

    if (size(edits) == 0) then
        out = src
        return
    end if
    ! insertion sort by position: the edits of one statement come in order, so this is nearly sorted
    order = [(k, k=1, size(edits))]
    do k = 2, size(order)
        j = k
        do while (j > 1)
            if (edits(order(j - 1))%first <= edits(order(j))%first) exit
            tmp = order(j)
            order(j) = order(j - 1)
            order(j - 1) = tmp
            j = j - 1
        end do
    end do
    next = 1
    do k = 1, size(order)
        associate (e => edits(order(k)))
            if (e%first < next) cycle            ! overlaps the one before: skipped
            call buf%append(src(next:e%first - 1))
            call buf%append(e%text)
            next = max(next, e%last + 1)
        end associate
    end do
    call buf%append(src(next:))
    out = buf%get()
end function apply_edits

pure subroutine canonical_marks(src, tokens, v, drop, join)
    !! How statement `v` appears in the code that the safety check compares when the rewrites of
    !! this module are on: `drop(j)` for code tokens left out (the `::` of a declaration, the kind and
    !! name after the `end` of a program unit or procedure), and `join(j)`
    !! the number of tokens after token `j` that are joined to it (a compound keyword leading the
    !! statement, such as `end if`), or -1 if token `j` stands for a plain `end` (the `end` of a
    !! program unit or procedure, however it is written: `endsubroutine` too). The view has no `;`
    !! separators: the caller leaves out those that end a line (see [[trailing_semicolon]]).
    character(len=*), intent(in) :: src               !! the source text
    type(token_list_t), intent(in) :: tokens          !! its tokens
    type(statement_view_t), intent(in) :: v           !! the statement
    logical, allocatable, intent(out) :: drop(:)      !! for each code token: left out
    integer, allocatable, intent(out) :: join(:)      !! for each code token: tokens joined to it
    integer :: p, m, e, j, rest
    character(len=:), allocatable :: lead

    allocate (drop(v%n), source=.false.)
    allocate (join(v%n), source=0)
    p = leading_word(v)
    if (p == 0) return
    call match_compound(v, p, m, e, same_line=.false.)
    if (m == 0) m = 1
    join(p) = m - 1
    lead = ''
    do j = p, p + m - 1
        lead = lead//v%word(j)
    end do
    if (any(UNIT_ENDS == lead)) then
        ! the `end` of a program unit or procedure: what follows is its kind and name, if they are
        ! names (`end = 1` assigns to a variable)
        rest = 0
        do j = p + m, v%n
            if (drop(j)) cycle
            if (v%kind_of(j) /= TK_NAME) return
            rest = rest + 1
        end do
        if (rest > 2) return
        join(p) = -1
        drop(p + 1:v%n) = .true.
    else if (any(TYPE_WORDS == lead)) then
        do j = p + m, v%n
            if (v%depth(j) == 0 .and. v%is(j, '::')) then
                drop(j) = .true.
                exit
            end if
        end do
    end if
end subroutine canonical_marks

end module ffmt_rewrite
