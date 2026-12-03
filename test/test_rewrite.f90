module test_rewrite
!! Tests of the rewrites of [[ffmt_rewrite]] (compound keywords, named ends, `::`, semicolons), of
!! blank lines and of alignment, through [[format_text]].
use testdrive, only: new_unittest, unittest_type, error_type, check
use ffmt_format
use ffmt_options
implicit none
private

public :: collect_rewrite

character, parameter :: NL = achar(10)

contains

subroutine collect_rewrite(testsuite)
    type(unittest_type), allocatable, intent(out) :: testsuite(:)
    testsuite = [ &
        new_unittest("split compound keywords", test_split_keywords), &
        new_unittest("join compound keywords", test_join_keywords), &
        new_unittest("named ends", test_named_ends), &
        new_unittest("double colon", test_double_colon), &
        new_unittest("semicolons", test_semicolons), &
        new_unittest("safety check of rewrites", test_canonical), &
        new_unittest("blank lines", test_blank_lines), &
        new_unittest("align declarations and assignments", test_align_code), &
        new_unittest("align comments", test_align_comments) &
        ]
end subroutine collect_rewrite

function lines(text) result(s)
    !! Join `text` items with line feeds (a trailing line feed is added).
    character(len=*), intent(in) :: text(:)
    character(len=:), allocatable :: s
    integer :: k
    s = ''
    do k = 1, size(text)
        s = s//trim(text(k))//NL
    end do
end function lines

subroutine expect(error, input, expected, opts)
    !! Formatting `input` gives `expected`, and formatting that again changes nothing.
    type(error_type), allocatable, intent(out) :: error
    character(len=*), intent(in) :: input, expected
    type(format_options_t), intent(in) :: opts
    character(len=:), allocatable :: out, again, errmsg
    integer :: stat

    call format_text(input, opts, out, stat, errmsg)
    call check(error, stat, FMT_OK)
    if (allocated(error)) return
    call check(error, out == expected .and. len(out) == len(expected), &
               'formatted:'//NL//out//'expected:'//NL//expected)
    if (allocated(error)) return
    call format_text(out, opts, again, stat, errmsg)
    call check(error, again == out .and. len(again) == len(out), 'second pass changed:'//NL//again)
end subroutine expect

subroutine test_split_keywords(error)
    type(error_type), allocatable, intent(out) :: error
    type(format_options_t) :: opts
    opts%compound_keywords = KW_SPLIT
    ! where they lead a statement, in their case; construct names stay
    call expect(error, lines([character(len=40) :: 'IF (a) THEN', 'ELSEIF (b) THEN', 'ENDIF', &
                              'outer: do', 'enddo outer', 'selectcase (i)', 'endselect', 'goto 10', &
                              'doubleprecision function f()', 'endfunction f']), &
                lines([character(len=40) :: 'IF (a) THEN', 'ELSE IF (b) THEN', 'END IF', &
                       'outer: do', 'end do outer', 'select case (i)', 'end select', 'go to 10', &
                       'double precision function f()', 'end function f']), opts)
    if (allocated(error)) return
    ! not variables named like keywords, nor `go to` that is an array element
    call expect(error, lines([character(len=40) :: 'endif = 1', 'goto(1) = 2', 'doubleprecision(1) = 3']), &
                lines([character(len=40) :: 'endif = 1', 'goto(1) = 2', 'doubleprecision(1) = 3']), opts)
    if (allocated(error)) return
    ! three words, and a partly joined spelling
    call expect(error, lines([character(len=40) :: 'blockdata b', 'endblock data b']), &
                lines([character(len=40) :: 'block data b', 'end block data b']), opts)
end subroutine test_split_keywords

subroutine test_join_keywords(error)
    type(error_type), allocatable, intent(out) :: error
    type(format_options_t) :: opts
    opts%compound_keywords = KW_JOIN
    call expect(error, lines([character(len=40) :: 'if (a) then', 'else if (b) then', 'end if', &
                              'select case (i)', 'end select', 'go to 10']), &
                lines([character(len=40) :: 'if (a) then', 'elseif (b) then', 'endif', &
                       'selectcase (i)', 'endselect', 'goto 10']), opts)
    if (allocated(error)) return
    ! not those the standard does not allow as one word
    call expect(error, lines([character(len=40) :: 'select rank (a)', 'end select']), &
                lines([character(len=40) :: 'select rank (a)', 'endselect']), opts)
end subroutine test_join_keywords

subroutine test_named_ends(error)
    type(error_type), allocatable, intent(out) :: error
    type(format_options_t) :: opts
    opts%named_ends = .true.
    ! a bare `end`, an `end` with the kind only, in the case of the `end`; one with its name stays
    call expect(error, lines([character(len=40) :: 'module m', 'contains', 'subroutine s()', 'end', &
                              'INTEGER FUNCTION Fun(x)', 'END FUNCTION', 'subroutine t()', 'end subroutine t', &
                              'end module']), &
                lines([character(len=40) :: 'module m', 'contains', 'subroutine s()', 'end subroutine s', &
                       'INTEGER FUNCTION Fun(x)', 'END FUNCTION Fun', 'subroutine t()', 'end subroutine t', &
                       'end module m']), opts)
    if (allocated(error)) return
    ! interface bodies, submodules and separate module procedures; constructs keep their `end`
    call expect(error, lines([character(len=40) :: 'submodule (p) c', 'contains', 'module procedure q', &
                              'do', 'end do', 'end', 'end']), &
                lines([character(len=40) :: 'submodule (p) c', 'contains', 'module procedure q', &
                       '    do', '    end do', 'end procedure q', 'end submodule c']), opts)
    if (allocated(error)) return
    ! a name made by fypp is not copied; with joined keywords
    opts%compound_keywords = KW_JOIN
    call expect(error, lines([character(len=40) :: 'subroutine s_${k}$(x)', 'end', 'program p', 'end']), &
                lines([character(len=40) :: 'subroutine s_${k}$(x)', 'endsubroutine', 'program p', &
                       'endprogram p']), opts)
end subroutine test_named_ends

subroutine test_double_colon(error)
    type(error_type), allocatable, intent(out) :: error
    type(format_options_t) :: opts
    opts%double_colon = .true.
    call expect(error, lines([character(len=40) :: 'integer n', 'real(dp) x(3), y', 'character*10 c', &
                              'double precision d', 'type(t) a']), &
                lines([character(len=40) :: 'integer :: n', 'real(dp) :: x(3), y', 'character*10 :: c', &
                       'double precision :: d', 'type(t) :: a']), opts)
    if (allocated(error)) return
    ! not function statements, declarations with `::` or attributes, `type is`, old-style
    ! initialization, or `implicit`
    call expect(error, lines([character(len=40) :: 'integer, save :: n', 'type is (integer)', 'integer m /1/', &
                              'implicit integer (a-z)', 'real function f(x)']), &
                lines([character(len=40) :: 'integer, save :: n', 'type is (integer)', 'integer m /1/', &
                       'implicit integer (a-z)', 'real function f(x)']), opts)
end subroutine test_double_colon

subroutine test_semicolons(error)
    type(error_type), allocatable, intent(out) :: error
    type(format_options_t) :: opts
    opts%remove_semicolons = .true.
    call expect(error, lines([character(len=40) :: 'x = 1;', 'y = 2 ;  ! two', 'a = 1; b = 2', 'z = 3;;']), &
                lines([character(len=40) :: 'x = 1', 'y = 2  ! two', 'a = 1; b = 2', 'z = 3']), opts)
end subroutine test_semicolons

subroutine test_canonical(error)
    type(error_type), allocatable, intent(out) :: error
    ! the rewrites make no difference to the safety check
    call check(error, same_code(lines([character(len=40) :: 'subroutine s', 'endif', 'integer n', 'x = 1;', 'end']), &
                                lines([character(len=40) :: 'subroutine s', 'end if', 'integer :: n', 'x = 1', &
                                       'end subroutine s']), canonical=.true.))
    if (allocated(error)) return
    ! other changes do
    call check(error, .not. same_code('x = 1'//NL, 'y = 1'//NL, canonical=.true.), 'a name')
    if (allocated(error)) return
    call check(error, .not. same_code('a = 1; b = 2'//NL, 'a = 1 b = 2'//NL, canonical=.true.), 'a ; between statements')
    if (allocated(error)) return
    call check(error, .not. same_code('end = 1'//NL, 'end'//NL, canonical=.true.), 'an assignment to end')
    if (allocated(error)) return
    call check(error, .not. same_code('x = a :: b'//NL, 'x = a b'//NL, canonical=.true.), ':: outside a declaration')
end subroutine test_canonical

subroutine test_blank_lines(error)
    type(error_type), allocatable, intent(out) :: error
    type(format_options_t) :: opts
    opts%max_blank_lines = 1
    call expect(error, lines([character(len=40) :: 'x = 1', '', '', '', 'y = 2', '', 'z = 3']), &
                lines([character(len=40) :: 'x = 1', '', 'y = 2', '', 'z = 3']), opts)
    if (allocated(error)) return
    ! protected blank lines stay
    call expect(error, lines([character(len=40) :: '!&<', '', '', '!&>', 'x = 1']), &
                lines([character(len=40) :: '!&<', '', '', '!&>', 'x = 1']), opts)
    if (allocated(error)) return
    opts%max_blank_lines = -1
    opts%trim_block_blank_lines = .true.
    call expect(error, lines([character(len=40) :: 'subroutine s()', '', 'x = 1', '', 'if (x > 0) then', '', &
                              'y = 2', '', 'end if', '', 'end subroutine s']), &
                lines([character(len=40) :: 'subroutine s()', '    x = 1', '', '    if (x > 0) then', &
                       '        y = 2', '    end if', 'end subroutine s']), opts)
    if (allocated(error)) return
    ! procedure spacing wins over the limit
    opts%trim_block_blank_lines = .false.
    opts%max_blank_lines = 0
    opts%procedure_spacing = 1
    call expect(error, lines([character(len=40) :: 'subroutine a()', 'end subroutine a', '', '', 'subroutine b()', &
                              '', 'x = 1', 'end subroutine b']), &
                lines([character(len=40) :: 'subroutine a()', 'end subroutine a', '', 'subroutine b()', &
                       '    x = 1', 'end subroutine b']), opts)
end subroutine test_blank_lines

subroutine test_align_code(error)
    type(error_type), allocatable, intent(out) :: error
    type(format_options_t) :: opts
    opts%align_declarations = .true.
    opts%align_assignments = .true.
    ! runs of consecutive lines; a statement of another kind, or a blank line, ends a run
    call expect(error, lines([character(len=50) :: 'integer :: n', 'real(dp), allocatable :: x(:)', &
                              'logical :: ok', '', 'integer :: m', 'x = 1', 'yy%z(3) = 2', 'p => q', &
                              'call f(x)', 'longer = 1']), &
                lines([character(len=50) :: 'integer               :: n', 'real(dp), allocatable :: x(:)', &
                       'logical               :: ok', '', 'integer :: m', 'x       = 1', 'yy%z(3) = 2', &
                       'p       => q', 'call f(x)', 'longer = 1']), opts)
    if (allocated(error)) return
    ! a comment at the end of a line keeps its column if it can
    call expect(error, lines([character(len=50) :: 'integer :: n      ! n', 'character(len=8) :: s ! s']), &
                lines([character(len=50) :: 'integer          :: n ! n', 'character(len=8) :: s ! s']), opts)
    if (allocated(error)) return
    ! not if a line would be too long: `integer          :: abcdefghijklmnop` is 36 characters
    opts%line_length = 30
    call expect(error, lines([character(len=50) :: 'integer :: abcdefghijklmnop', 'character(len=8) :: c']), &
                lines([character(len=50) :: 'integer :: abcdefghijklmnop', 'character(len=8) :: c']), opts)
end subroutine test_align_code

subroutine test_align_comments(error)
    type(error_type), allocatable, intent(out) :: error
    type(format_options_t) :: opts
    opts%align_comments = .true.
    call expect(error, lines([character(len=50) :: 'x = 1 ! one', 'longer = 2     ! two', 'y = 3', &
                              'z = 4   ! four', 'zz = 5 ! five']), &
                lines([character(len=50) :: 'x = 1      ! one', 'longer = 2 ! two', 'y = 3', &
                       'z = 4  ! four', 'zz = 5 ! five']), opts)
    if (allocated(error)) return
    ! with the comment spacing, and a comment line under a trailing comment moves with it
    opts%comment_spacing = 2
    call expect(error, lines([character(len=50) :: 'x = 1 ! one', 'longer = 2 ! two', '           ! more']), &
                lines([character(len=50) :: 'x = 1       ! one', 'longer = 2  ! two', '            ! more']), opts)
end subroutine test_align_comments

end module test_rewrite
