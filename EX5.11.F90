program simplex
    implicit none
    real :: a(3,6), ratio(2), pivot, mult
    integer :: i, col, row

    a(1,:) = [ 1.0, -1.0,  1.0,  0.0,  0.0,  1.0]
    a(2,:) = [ 2.0,  1.0,  0.0, -1.0,  1.0,  6.0]
    a(3,:) = [-2.0, -1.0,  0.0,  1.0,  0.0, -6.0]

    do while (minval(a(3,1:5)) < -1.0e-5)
        col = minloc(a(3,1:5), 1)

        do i = 1, 2
            if (a(i,col) > 1.0e-5) then
                ratio(i) = a(i,6) / a(i,col)
            else
                ratio(i) = 1.0e20
            end if
        end do
        row = minloc(ratio, 1)

        pivot = a(row,col)
        a(row,:) = a(row,:) / pivot

        do i = 1, 3
            if (i /= row) then
                mult = a(i,col)
                a(i,:) = a(i,:) - mult * a(row,:)
            end if
        end do
    end do

    a(3,:) = [-2.0, 1.0, 0.0, 0.0, 0.0, 0.0]
    a(3,:) = a(3,:) - 1.0 * a(1,:) + 2.0 * a(2,:)

    do while (minval(a(3,1:4)) < -1.0e-5)
        col = minloc(a(3,1:4), 1)

        if (maxval(a(1:2,col)) <= 1.0e-5) then
            write(*,*) "Unbounded solution: z -> +infinity"
            stop
        end if

        do i = 1, 2
            if (a(i,col) > 1.0e-5) then
                ratio(i) = a(i,5) / a(i,col)
            else
                ratio(i) = 1.0e20
            end if
        end do
        row = minloc(ratio, 1)

        pivot = a(row,col)
        a(row,:) = a(row,:) / pivot

        do i = 1, 3
            if (i /= row) then
                mult = a(i,col)
                a(i,:) = a(i,:) - mult * a(row,:)
            end if
        end do
    end do

end program
