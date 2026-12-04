      *> Do not edit this generated file.  See README.txt
      *> { dg-do run }
       *> { dg-options "-fstatic-call" }
       *> { dg-output-file "group2/Static_recursive_self-call_with_multiple_containing_programs.out" }
        identification division.
        program-id. outer-program.
        procedure division.
            call "middle-program"
            goback.
        identification division.
        program-id. middle-program.
        procedure division.
            call "recursive-worker" using by value 2
            call "common-worker" using by value 2
            goback.
        identification division.
        program-id. recursive-worker recursive.
        data division.
        local-storage section.
        01 child-depth pic 9.
        linkage section.
        01 depth pic 9.
        procedure division using by value depth.
            display "nested " depth
            if depth > 0
                compute child-depth = depth - 1
                call "recursive-worker" using by value child-depth
            end-if
            display "return " depth
            goback.
        end program recursive-worker.
        identification division.
        program-id. common-worker common recursive.
        data division.
        local-storage section.
        01 child-depth pic 9.
        linkage section.
        01 depth pic 9.
        procedure division using by value depth.
            display "common " depth
            if depth > 0
                compute child-depth = depth - 1
                call "common-worker" using by value child-depth
            end-if
            display "return " depth
            goback.
        end program common-worker.
        end program middle-program.
        end program outer-program.

