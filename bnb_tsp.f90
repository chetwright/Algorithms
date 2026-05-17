!Chet Wright F city name,Toronto,Seattle,Santa Fe,Cleveland
! Toronto,0,4147,2862,469
! Seattle,4147,0,2325,3834
! Santa Fe,2862,2325,0,2544
! Cleveland,469,3834,2544,0ortran 90 implementation of Travelling Sales Person with branch and bound
! Specified format for reference
!Copy Pasted from text book, I hate this problem for some unknown reason it eludes me so I spent a lot of time reading this 
!Problem: Determine an optimal tour in a weighted, directed graph. The weights are
!nonnegative numbers.
!Inputs: a weighted, directed graph, and n, the number of vertices in the graph. The
!graph is represented by a two-dimensional array W , which has both its rows and
!columns indexed from 1 to n, where W [i] [j] is the weight on the edge from the ith
!vertex to the jth vertex.
!Outputs: variable minlength, whose value is the length of an optimal tour, and
!variable opttour, whose value is an optimal tour.
!problem does not necessarily have a unique bounding function. In the Traveling
!Salesperson problem, for example, we could observe that every vertex must be
!visited exactly once, and then use the minimums of the values in the columns in the
!adjacency matrix instead of the minimums of the values in the rows. Alternatively, we
!could take advantage of both the rows and the columns by noting that every vertex
!must be entered and exited exactly once. For a given edge, we could associate half of
!its weight with the vertex it leaves and the other half with the vertex it enters. The
!cost of visiting a vertex is then the sum of the weights associated with entering and
!exiting it. For example, suppose we are determining the initial bound on the length of
!a tour. The minimum cost of entering v2 is obtained by taking 1/2 of the minimum of
!www.EBooksWorld.ir
!the values in the second column. The minimum cost of exiting v2 is obtained by taking
!1/2 of the minimum of the values in the second row. The minimum cost of visiting v2
!is then given by
!Using this bounding function, a branch-and-bound algorithm checks only 15 vertices
!in the instance in Example 6.3.
program branch_and_bound_tsp
        implicit none
        integer :: i, n
        character(len=32) :: file_name
        !struct :: sales_path woops I forgot this isn't C and I don't think I need anyway
        character(len=32), allocatable :: cities(:) 
        integer, allocatable :: distances_matrix(:,:)
        integer, allocatable :: best_path(:), current_path(:)
        integer :: best_cost
        integer :: row
        logical, allocatable :: visited(:) 
        integer :: depth
        depth = 0
        n = 0
        !print *, "program started"
        !really weird stuff, but I think its a cygwin terminal problem
        call parse_file_name(file_name)
        call parse_file(file_name, n, cities, distances_matrix)
        !print *, n
        !do i = 1, n
         !       print *, i, trim(cities(i))
        !end do
        allocate(best_path(n), current_path(n), visited(n))
        visited = .false.
        best_path = 0
        current_path = 0
        best_cost = huge(best_cost)
        current_path(1) = 1
        visited(1) = .true.
        call branch_and_bound_search(0, 1)
!        print *, best_cost
 !       do i = 1, n
  !              print *, trim(cities(best_path(i)))
   !     end do
       ! print *, "Out of recursion"
       ! print *, best_path 
        
       print *, best_cost
       do i = 1, n
                if (i < n) then
                 write(*, '(A,A)', advance='no') trim(cities(best_path(i))), ','
                else
                   write(*, '(A)') trim(cities(best_path(i)))
                end if
        end do
contains

subroutine parse_file_name(file_name)
        implicit none
        character(len=32), intent(out) :: file_name
        if (command_argument_count() /= 1) then
                print *, "someone has made a mistake and I don't think it's me"
        end if
        call get_command_argument(1, file_name)

end subroutine

subroutine parse_file(file_name, n, cities, distances_matrix)
        implicit none
        character(len=32), intent(in) :: file_name
        integer, intent(out) :: n
        character(len=32), allocatable, intent(out) :: cities(:)
       
        integer, allocatable, intent(out) :: distances_matrix(:,:)
        character(len=256) :: line
        integer :: i
        open(10, file = trim(file_name), status='old')
        !defeated by syntax yet again
        read(10, '(A)') line
       
        
        ! I think do a loop where n = number of cities 
        ! as calculated by the number of comma separated entities
        
        do i = 1, len_trim(line)
                if (line(i:i) == ',') then
                        n = n + 1  !count up the size of cities
                end if
        end do
       ! print *, "n=", n
       ! print *, "line=", trim(line)
        !n = n - 1 ! I () Failure point
        allocate(cities(n), distances_matrix(n,n)) !matrix is size of n on both sides
        call parse_city_names(line, cities, n)

        do i = 1, n
                read(10, '(A)') line
       !         print *, "row num", i, ":", trim(line)
                call parse_rows(line, distances_matrix(i,:), n)
                                                !This should be right
        end do
        close(10)
end subroutine

subroutine parse_city_names(line,cities,n)
        implicit none
        character(len=256), intent(in) :: line
        character(len=32), intent(out) :: cities(:) !check syntax on this
        integer, intent(in) :: n
        integer :: i, cities_index, line_length, start, field_index
        field_index = 0
        line_length = len_trim(line)
        cities_index = 1
        start = 1
        !This uses the first line, since "city names," is first in file, skip\
        !This should be simple but its hell for some reason
        !some googling has encouraged me that perhaps in the future I should
        !try to use scan and find the number of delimiters present in the line
        !might try it that way
        !Actually nevermind, I don't think that will help given that I already calculcated
        !cities with n
        !There also appears to be a way to use read with line but I don't think it
        !works if cities have spaces in their names
        
        do i = 1, line_length
                if (line(i:i) == ',' .or. i == line_length) then
                        !I think left justifying is good here
                        field_index = field_index + 1!Trying adding same logic
                        if (field_index > 1) then
                                
                                if(i == line_length) then
                                        cities(cities_index) = adjustl(line(start:i))
                                else
                                        cities(cities_index) = adjustl(line(start:i-1))
                                !delete comma
                                end if
                  
                                cities_index = cities_index + 1
                        end if 

                        start = i+1
                end if
                
        end do
end subroutine
                
subroutine parse_rows(line, row, n)
       !Well it turns out I wasted 1 hour because I was compiling it under 
       !an accidental new name bnb_tspp, it works perfectly now and probably
       !did before 
        
        implicit none
        character(len=256), intent(in) :: line
        
        integer, intent(out) :: row(n)
        integer, intent(in) :: n
        
        character(len=256) :: temp_string ! Store vals in here
        !I think its safe to do read(temp_string, *) row(cities_index)
        integer :: i, start, row_index, line_length, nums_true
        integer :: field_index, ios

        !lets try this a different way! I am at the edge
        line_length = len_trim(line)
        start = 1
        row_index = 1 ! start at 1 again, nevermind what I was trying before
        nums_true = 0 ! Since first thing is always city name trash it, set to 1 after
                      ! first comma
        field_index = 0
        do i = 1, line_length
                
                if(line(i:i) == ',' .or. i == line_length) then
                        if (i == line_length) then
                                temp_string = line(start:i)
                                
                        else
                                temp_string = line(start:i-1) !erase commas
                        end if
                                
                        field_index = field_index + 1
                        
                        if (field_index > 1) then
                                read(temp_string, *, iostat=ios) row(row_index)
                                ! I really hope this works I think its like
                                !std err
                                if(ios == 0) then
                                        !print *, row(row_index) debugging
                                        row_index = row_index + 1
                                else
                                        print *, "error in csc"
                                end if
                        end if

                    
                        !if  (nums_true == 0) then
                       !         nums_true = 1
                       ! end if ! removed 2 part check on this


                        
                        ! moved with now logic row_index = row_index + 1
                        start = i + 1

                       
               end if
        end do 
end subroutine
!I may really regret this decision but I am going to try and figure out
!recursion in fortran
recursive subroutine branch_and_bound_search(cost, depth)
        implicit none
        integer, intent(in) :: cost, depth ! I think I didn't quite 
                                           !understand fortran parameters
        integer :: i, new_cost, j, bound
        !print *, "depth=", depth, "cost=", cost
        if(depth == n) then
                new_cost = cost + distances_matrix &
                        (current_path(depth),1)
        !        print *, "found tour, cost=", new_cost, "best=", best_cost
                if (new_cost < best_cost) then
                        best_cost = new_cost
                        best_path = current_path
                end if
                return
        end if

        do i = 1, n
                if (.not. visited(i)) then
                        new_cost = cost + distances_matrix &
                                (current_path(depth),i)
                        visited(i) = .true.
                        current_path(depth+1) = i
                        bound = 0
                        do j = 1, n
                                if (.not. visited(j)) then
                                        bound = bound + row_min(j)/2 &
                                                + col_min(j)/2
                                end if
                        end do

                        if(new_cost + bound < best_cost) then
                                call branch_and_bound_search(new_cost, depth+ 1)
                                
                        end if
                        visited(i) = .false.
                end if
       end do
end subroutine
        
integer function row_min(city) ! first fortran function I think this
                               !is sup[posed ly more correctly implemented
                               !as a function
        implicit none
        integer, intent(in) :: city
        integer :: j
        row_min = huge(row_min)
        do j = 1, n
                if (.not. visited(j) .and. distances_matrix(city,j) /= 0) then
                        if(distances_matrix(city,j) < row_min) then
                                row_min = distances_matrix(city, j)
                        end if
                end if

        end do

end function
integer function col_min(city)
        implicit none
        integer, intent(in) :: city
        integer :: j! col_min function names hold their own value
        col_min = huge(col_min)
        do j = 1, n
                if (.not. visited(j) .and. distances_matrix(j, city)/=0) then
                        if (distances_matrix(j, city) < col_min) then
                                col_min = distances_matrix(j, city)
                        end if
                end if
        end do
end function
end program branch_and_bound_tsp
