!Chet Wright, FORTRAN 90 implementation of genetic sequence alignment
!using dynmaic programming
!0       4    8    12
!    |       |    |    |
!   G[T]A[C]CCGT[AA]CAT-GAC...
!   G[A]A[T]C-GT[CC]CATGGAC...
!reference from moodle page [] is substitution and - is deletion/gap

program dp_seq_align
        integer, allocatable :: dp_matrix(:,:)
        integer :: seq1_length, seq2_length, total_cost
        character(len=256) :: genetic_sequence1, genetic_sequence2 !change later if too small
        character(len=32) :: file_in1, file_in2, file_out
        
        
        call parse_cmd_args(file_in1, file_in2, file_out)
       
        call read_sequences(file_in1, file_in2, genetic_sequence1, genetic_sequence2)
        seq1_length = len_trim(genetic_sequence1)
        seq2_length = len_trim(genetic_sequence2)


        allocate(dp_matrix(seq1_length+1,seq2_length+1))
        !trial 
        dp_matrix = 0 !Ithink this will work because the costs are represented
        !as positive integers
        
        call dp_align(seq1_length,seq2_length,genetic_sequence1,genetic_sequence2,total_cost, dp_matrix)
        !call write_to_file
contains

subroutine parse_cmd_args(file_in1, file_in2, file_out)
        implicit none
        character(len=32), intent(out) :: file_in1, file_in2, file_out
        
        if (command_argument_count() /= 3) then
                print *, "Failure to start"
                stop
        end if
        call get_command_argument(1, file_in1)
        call get_command_argument(2, file_in2)
        call get_command_argument(3, file_out)
        
end subroutine
subroutine read_sequences(file_in1, file_in2, genetic_sequence1, genetic_sequence2)
        
        character(len=32), intent(in) :: file_in1, file_in2
        character(len=256), intent(out) :: genetic_sequence1, genetic_sequence2

        open(10, file=trim(file_in1), status='old')
                read(10, '(A)') genetic_sequence1
        close(10)
        open(10, file=trim(file_in2), status='old')
                read(10, '(A)') genetic_sequence2
        close(10)
        !These should now contain string of the sequence
        !For testing
        !print *, genetic_sequence1
        !print *, genetic_sequence2
        
                
end subroutine
!changed title to dp_fill as I don't think the actual alignment is recursive
!but I might be confused and switch back
!confused by trying to do this recursively going to try regular dp
!closer to my program for stock buying and sleling from takehometest
subroutine dp_align(seq1_length,seq2_length,genetic_sequence1, genetic_sequence2,total_cost, dp_matrix)
        implicit none
        integer, intent(in) :: seq1_length, seq2_length
        character(len=seq1_length),intent(in) :: genetic_sequence1
        character(len=seq2_length),intent(in) :: genetic_sequence2
        !I don't think this length style is strictly necessary but I like
        !the idea, I don't know if it is supported though so we shall see
        !could try len=* if doesn't work but that seems to cause me trouble
        !in the past]
        integer, allocatable, intent(inout) :: dp_matrix(:,:)
        integer, intent(out) :: total_cost  
        integer :: i, j, penalty
        integer :: rl1_start, rl2_start  !These have to now be held in their own counters
        !integer :: revised_line
        character, allocatable :: rl1(:), rl2(:) ! These are the revised sequences
        integer :: worst_len
        integer :: differential, prior_cell
        !This is kind of a "hack" I think there is probably a more beautiful
        !way to do this but I'm tired of trying to find it when everything
        !else works, figures out which path was taken and modifies the sequence
        !directly in the loop such that this works
        rl1_start = 1
        rl2_start = 1
        
        worst_len = 2 * (seq1_length + seq2_length) + 10
        dp_matrix(seq1_length+1,seq2_length+1) = 0  !never will be this val since always positive

        do i = seq1_length, 1, -1
                dp_matrix(i,seq2_length+1) = 2*(seq1_length-i+1)
        end do 
        do j = seq2_length, 1, -1
                dp_matrix(seq1_length+1, j) = 2*(seq2_length-j+1)
        
        end do
        
        !return this
        !I don't think I have to pass in dp_matrix, but I also don't know
        !because we do want it to come out, so maybe we do
        !dp_matrix equivalent to size of seq1 * seq2
        ! I believe implement 3 functions, match, move_right, move_down
        !have to loop backwards, corrupts matrix otherwise hopefully this is
        !right
        do i = seq1_length, 1, -1
                do j = seq2_length, 1, -1
                        if(genetic_sequence1(i:i) == genetic_sequence2(j:j)) then
                                penalty = 0
                                
                                !rl1(rl1_start) = genetic_sequence1(i:i)
                                !rl2(rl2_start) = genetic_sequence2(j:j)
                                
                               ! rl1_start = rl1_start + 1
                               ! rl2_start = rl2_start + 1
                            !no need to change the 
                            !    print *, rl1(i)
                            !    print *, rl2(j)
                                
                                !This is match(cost added is 0, but carries
                                !prior cost I believe
                        else
                                penalty = 1 
			end if !These are tricky lol
                                !substitution cost
                                !copied from Neopolitan
               !opt(i,j)=min(opt(i+1,j+1)+penalty,opt(i+1,j)+2,opt(i,j+1)+2)
               !This fills out the graph going right and down, but I think
               !to get specified output I need to go left and down so see change
               !find where it went by either figuring out if it gaps on the top or bottom
               !by saving the prior row and column
                        
                       ! gap_top = dp_matrix(i+1,j) + 2
                       ! gap_bot = dp_matrix(i,j+1) + 2
                        !if (min(dp_matrix(i+1,j+1)+penalty 
                        dp_matrix(i,j) = min(dp_matrix(i+1,j+1) + penalty, &

                                        dp_matrix(i+1,j) + 2, &
                                        dp_matrix(i,j+1) + 2)
                        !differential = prior_cell + (dp_matrix(i,j)) !takes new dp_matrix to figure out the situation
                        !if (differential == 1) then  !we know a subsitution h
                         !       rl1(rl1_start) = "["
                          !      rl1_start = rl1_start+1
                           !     rl1(rl1_start) = genetic_sequence1(i:i)
                            !    rl1_start = rl1_start+1
                             !   rl1(rl1_start) = "]"
                        !        rl1_start = rl1_start+1
                                

                         !       rl2(rl2_start) = "["
                          !      rl2_start = rl2_start+1
                           !     rl2(rl2_start) = genetic_sequence2(j:j)
                            !    rl2_start = rl2_start+1
                             !   rl2(rl2_start) = "]"
                              !  rl2_start = rl1_start+1
                                
                               
                        !end if
                         

                        !I think gap done by else here ?
          
                end do
       end do
       open(unit=20, file=trim(file_out),status='replace')
       do i = 1, seq1_length + 1
!woops jumped the gun a bit here
                write(20,'(*(I0,:,","))') (dp_matrix(i,j),j=1,seq2_length+1)
       end do
       close(20)

      ! print *, rl2
      ! print *, trim(rl2)
      ! print *, dp_matrix(1, 1)
     !  do i = 1, rl1_start
                !do j = 1, rl2_start
                 !       print *, rl1(i)
                  !      print *, rl2(j)
  
                !end do
      ! end do
      call traceback(dp_matrix, genetic_sequence1, genetic_sequence2, &
              seq1_length, seq2_length, rl1, rl2, worst_len)
      !print *, trim(dp_matrix(1, 1))
      write(*, '(I0)') dp_matrix(1,1)

end subroutine
!decided to go back to simple traceback method, wasted alot of time trying
!to save time, let this be a lesson
subroutine traceback(dp_matrix, genetic_sequence1, genetic_sequence2, &
                seq1_length, seq2_length, rl1, rl2, worst_len)
        implicit none
        integer, intent(in) :: seq1_length, seq2_length
        integer, intent(in) :: dp_matrix(seq1_length+1, seq2_length+1)
        character(len=*), intent(in) :: genetic_sequence1, genetic_sequence2
        character, allocatable, intent(out) :: rl1(:), rl2(:)
        
        integer, intent(in) :: worst_len

        integer :: i,j,pos1,pos2
        character, allocatable :: temp_string1(:), temp_string2(:)
        character(len=worst_len) :: cloutput1, cloutput2
        integer :: rl1_len, rl2_len
        logical :: substitution_string
        substitution_string = .false.
        cloutput1 = ''
        cloutput2 = ''
        
        allocate(temp_string1(worst_len))
        allocate(temp_string2(worst_len))
        pos1 = 1
        pos2 = 1
        i = 1
        j = 1

        do while (i <= seq1_length .and. j <= seq2_length)
              !First case is sequence positions match
                if (genetic_sequence1(i:i) == genetic_sequence2(j:j)) then
                        !yet again hoping that this will solve my woes
                        if (substitution_string) then
                               temp_string1(pos1) = ']'
                               pos1 = pos1 + 1
                               temp_string2(pos2) = ']'
                               pos2 = pos2 + 1
                               substitution_string = .false.
                        end if
                        temp_string1(pos1) = genetic_sequence1(i:i)
                        pos1 = pos1 + 1
                        temp_string2(pos2) = genetic_sequence2(j:j)
                        pos2 = pos2 + 1
                        i = i + 1
                        j = j + 1
                else if (dp_matrix(i,j) == dp_matrix(i+1,j+1) + 1) then
                        ! diagonal movementin grid wrap in brackets
                        ! new error handling for groups of brackets
                        if (.not. substitution_string) then
                                temp_string1(pos1) = '['
                                pos1 = pos1 + 1
                                temp_string2(pos2) = '['
                                pos2 = pos2 + 1
                                substitution_string = .true.
                        end if
                        temp_string1(pos1) = genetic_sequence1(i:i)
                        pos1 = pos1 + 1
                        temp_string2(pos2) = genetic_sequence2(j:j)
                        pos2 = pos2 + 1
                        i = i + 1
                        j = j + 1

               else if (dp_matrix(i,j) == dp_matrix(i+1,j) + 2) then
                       !gap in sequence 2
                       
                       if (substitution_string) then
                               temp_string1(pos1) = ']'
                               pos1 = pos1 + 1
                               temp_string2(pos2) = ']'
                               pos2 = pos2 + 1
                               substitution_string = .false.
                       end if
                       temp_string1(pos1) = genetic_sequence1(i:i)
                       !I think this was my bug, fingers crossed
                       pos1 = pos1 + 1
                       temp_string2(pos2) = '-'
                       pos2 = pos2 + 1
                       i = i + 1
                        !skip to next row
               else 
                       
                       if (substitution_string) then
                               temp_string1(pos1) = ']'
                               pos1 = pos1 + 1
                               temp_string2(pos2) = ']'
                               pos2 = pos2 + 1
                               substitution_string = .false.
                       !gap in sequence 1
                       end if
                       temp_string1(pos1) = '-'
                       pos1 = pos1 + 1
                       temp_string2(pos2) = genetic_sequence2(j:j)
                       pos2 = pos2 + 1
                       j = j + 1
                        !skip to next col

                end if
        end do
        ! Now we have to handle remaining chars as gaps
        do while (i <= seq1_length)
                temp_string1(pos1) = genetic_sequence1(i:i)
                pos1 = pos1 + 1
                temp_string2(pos2) = '-'
                pos2 = pos2 + 1
                i = i + 1
        end do
        !Solves the first string is longer than second
        do while (j <= seq2_length)
                temp_string1(pos1) = '-'
                pos1 = pos1 + 1
                temp_string2(pos2) = genetic_sequence2(j:j)
                pos2 = pos2 + 1
                j = j + 1
        end do

        rl1_len = pos1 - 1
        rl2_len = pos2 - 1 ! pos starts at 1 but len starts at 0
        allocate(rl1(rl1_len))
        allocate(rl2(rl2_len))
        rl1 = temp_string1(1:rl1_len)
        rl2 = temp_string2(1:rl2_len)
        
        do i = 1, rl1_len
                cloutput1(i:i) = rl1(i)
        end do
        do i = 1, rl2_len
                cloutput2(i:i) = rl2(i)
        end do

        write (*, '(A)') trim(cloutput1)
        write (*, '(A)') trim(cloutput2)

                
end subroutine

end program dp_seq_align
