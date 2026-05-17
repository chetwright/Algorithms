!Greedy knapsack implementation in Fortran 90.  Was going to implement
!in 77 standard but no standard way to recieve commandline switch inputs
!There is a way but I think 90 is better standard anyway
program greedy_knapsack
        implicit none
        
	integer :: i
        integer :: total_weight
        integer :: total_value
        integer :: max_items
        integer :: n
        integer :: j
        integer :: count
        integer :: weight_limit
        character(len=30) :: file_name
        character(len=30) :: arg
        character(len=30) :: heuristic
        integer, allocatable :: selected_items(:) !binstring
        type :: item !Closest to a struct in C
                !I think modules are closer to classes and might be more
                !standard modern fortran
                character(len=32) :: item_name
                integer :: item_value
                integer :: item_weight
                integer :: item_index
                !for bin-string output I think  ineed this
        end type item
        type(item), allocatable :: items(:)

        call parse_cmd_args(max_items, weight_limit, heuristic, file_name)
        call read_items(file_name, max_items, items)
        !#Failure point dynamic memory allocation in f90
        allocate(selected_items(size(items)))
        selected_items = 0 ! I think this initializes the array to 0
        call sort_items(items, heuristic)
        call greedy_select(items, weight_limit, selected_items, total_weight, total_value)
contains  !Very important source of some real big problems


subroutine parse_cmd_args(max_items, weight_limit, heuristic, file_name)
        implicit none
        integer, intent(out) :: max_items
        integer, intent(out) :: weight_limit
        character(len=*), intent(out) :: heuristic
        character(len=30), intent(out) :: file_name
        character(len=30) :: arg

        !error handling for incccorrect input
        if(command_argument_count() /= 4) then
                print *, "not enough args"
                stop
        end if
 !Also interesting to learn fortran90 uses 1 based indexing unless overridden
        call get_command_argument(1, arg)
        read(arg, *)max_items !I think this is right and we don't need this on
                              !ones that stay strings
        call get_command_argument(2, arg)
        read(arg, *) weight_limit

        call get_command_argument(3, heuristic)
        call get_command_argument(4, file_name)
end subroutine

subroutine read_items(file_name, max_items, items)
        implicit none
        character(len=*), intent(in) :: file_name
        integer, intent(in) :: max_items
	integer :: i
	integer :: n

        type(item), allocatable, intent(out) :: items(:)
	allocate(items(max_items))
              ! integer :: count
       
        open(10, file=trim(file_name), status='old')
        !For the uninitiated(which I found includes me) fortran connects
        !files to an (arbitrary?) unit like a device, so 10 acts as a sort of
        !port if I understand right.  trim removes trailing space and old 
        !specifies that the file exists already
     
       


        do i = 1, max_items
                read(10, '(A)') items(i)%item_name 
                !'(A)' specifies raw string input
                read(10, *) items(i)%item_weight
                read(10, *) items(i)%item_value
                items(i)%item_index = i
        end do

        close(10)
end subroutine

subroutine sort_items(items, heuristic)
        implicit none
        type(item), intent(inout) :: items(:)
        character(len=*), intent(in) :: heuristic

        integer :: i
        integer :: j
        type(item) :: temp

        do i = 1, size(items)-1
                do j = i+1, size(items)
                        if (trim(heuristic) == "by_value") then
                                if(items(i)%item_value < items(j)%item_value) then
                                        temp = items(i)
                                        items(i) = items(j)
                                        items(j) = temp
                                end if
                        else if (trim(heuristic) == "value_to_weight") then
                                if ((items(i)%item_value/items(i)%item_weight) < & 
                                   (items(j)%item_value/items(j)%item_weight) ) then
                                   temp = items(i)
                                   items(i) = items(j)
                                   items(j) = temp
                                end if
                        else 
                                print *, "incorrect input for heuristic"
                                stop
                        end if
                end do
       end do
end subroutine

subroutine greedy_select(items, weight_limit, selected_items, total_weight, total_value)
        implicit none
        
        type(item), intent(in) :: items(:)
        integer, intent(in) :: weight_limit
        integer, intent(inout) :: selected_items(:)
        integer, intent(out) :: total_weight
        integer, intent(out) :: total_value

        integer :: i
        integer :: j
        total_weight = 0
        total_value = 0

        do i = 1, size(items)

                if(items(i)%item_weight+total_weight <= weight_limit) then
                        total_weight = total_weight + items(i)%item_weight
                        total_value = total_value + items(i)%item_value
                        selected_items(items(i)%item_index) = 1
                end if
        end do
        do i = 1, size(selected_items)
		write(*,'(I1)', advance ='no') selected_items(i)
               !prints newline mistake, I think this might be final bug print *, selected_items(i)
        end do
	print *
        print *, total_value
        print *, total_weight
end subroutine
end program greedy_knapsack

