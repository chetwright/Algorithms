!Since I did these out of order and greedy works I decided might as well
!write some more fortran 90.  BruteForce Knapsack in Fortran90

!quite a bit of leftover junk from greedy_knapsack solution because I didn;t read
! the directions before writing and assumed same format
program brute_knapsack
        implicit none
! I have also discovered that you can declare multiple variables per line not sure on
! my feelings on this topic
        integer :: i, n, j, count, weight_limit
        integer, allocatable :: selected_items(:) !our binary string 
        character(len=30) :: file_name, arg, file_out
        integer :: max_items
        type :: item
                character(len=32) :: item_name
                integer :: item_value
                integer :: item_weight
                integer :: item_index
        end type item

        type(item), allocatable :: items(:)

        call parse_cmd_args(max_items, weight_limit, file_name, file_out)
        call read_items(file_name, max_items, items)
        allocate(selected_items(size(items)))
        selected_items = 0
        call brute_force(items, weight_limit, file_out)


contains

subroutine parse_cmd_args(max_items, weight_limit, file_name, file_out)
        implicit none
        integer, intent(out) :: max_items, weight_limit
        character(len=30), intent(out) :: file_name
        character(len=30), intent(out) :: file_out
        character(len=30) :: arg

        if (command_argument_count() /= 4) then
                print *, "not enough args"
                stop
        end if

        call get_command_argument(1, arg)
        read(arg, *) max_items
        
        call get_command_argument(2, arg)
        read(arg, *) weight_limit

        call get_command_argument(3, file_name)
        call get_command_argument(4, file_out)
end subroutine


subroutine read_items(file_name, max_items, items)
        implicit none
        character(len=30), intent(in) :: file_name
        integer, intent(in) :: max_items
        integer :: i, n
        type (item), allocatable, intent(out) :: items(:)
        allocate(items(max_items))
        
        open(10, file=trim(file_name), status='old')

        do i = 1, max_items
                read(10, '(A)') items(i)%item_name
                read(10, *) items(i)%item_weight
                read(10, *) items(i)%item_value
                items(i)%item_index = i
        end do
        close(10)
end subroutine

subroutine brute_force(items, weight_limit, file_out)
        implicit none
        type(item), intent(inout) :: items(:)
        integer, intent(in) :: weight_limit
        character(len=30), intent(in) :: file_out
        integer :: n, best_value, best_weight, total_weight, total_value
        integer, allocatable :: combo(:), best_combo(:)
        logical :: finish


        open(20, file=trim(file_out), status='replace')

        n = size(items)
        allocate(combo(n), best_combo(n)) !set n to size of itmes after declaration
        combo = 0
        best_value = 0
        best_weight = 0
        best_combo = 0
        finish = .false.
       

        do while (.not. finish)
                total_weight = 0
                total_value = 0

                do i = 1, n
                        if (combo(i) == 1) then
                                total_weight = total_weight + items(i)%item_weight
                                total_value = total_value + items(i)%item_value
                        end if
                end do


                do i = 1, n
                        write(20, '(I1)', advance = 'no') combo(i)
                end do ! This writes the binary string withno newlines

                write(20, *)
                write(20, *) total_weight
                write(20, *) total_value

                if(total_weight <= weight_limit) then
                        if (total_value > best_value) then
                                best_value = total_value
                                best_weight = total_weight
                                best_combo = combo
                        end if
                end if
                ! assigment specifies lsb which i didn't do at first so I am adding it in
                do i = 1, n
                        if (combo(i) == 0) then
                                combo(i) = 1
                                exit
                        else
                                combo(i) = 0
                        end if

                        if (i == n) then
                                finish = .true.
                        end if
                end do

        
        end do   
        
        
        do i = 1, n
                write(20, '(I1)', advance = 'no') best_combo(i)
        end do

        write(20, *)
        write(20, *) best_weight
        write(20, *) best_value

        close(20)
end subroutine
end program brute_knapsack
