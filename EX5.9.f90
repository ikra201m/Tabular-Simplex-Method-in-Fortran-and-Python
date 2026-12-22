program simplex
    implicit none
    real :: a(4,6), ratio(3), pivot, mult, x1, x2
    integer :: i, col, row


    a(1,:) = [ 3.0,  1.0,  1.0,  0.0,  0.0, 120.0]
    a(2,:) = [ 1.0,  2.0,  0.0,  1.0,  0.0, 160.0]
    a(3,:) = [ 1.0,  0.0,  0.0,  0.0,  1.0,  35.0]
    a(4,:) = [-7.0, -6.0,  0.0,  0.0,  0.0,   0.0]

    do while (minval(a(4,1:5)) < -1.0e-5)
        col = minloc(a(4,1:5), 1)

         do i = 1, 3
            if (a(i,col) > 1.0e-5) then
                ratio(i) = a(i,6) / a(i,col)
            else
                ratio(i) = 1.0e20
            end if
        end do
        row = minloc(ratio, 1)

        pivot = a(row,col)


        a(row,:) = a(row,:) / pivot

        do i = 1, 4
            if (i /= row) then
                mult = a(i,col)
                a(i,:) = a(i,:) - mult * a(row,:)
            end if
        end do
    end do

    x1 = 0.0
    x2 = 0.0
    do i = 1, 3
        if (abs(a(i,1) - 1.0) < 1.0e-5 .and. abs(a(4,1)) < 1.0e-5) x1 = a(i,6)
        if (abs(a(i,2) - 1.0) < 1.0e-5 .and. abs(a(4,2)) < 1.0e-5) x2 = a(i,6)
    end do

    write(*,*) "Optimal x1 =", x1
    write(*,*) "Optimal x2 =", x2
    write(*,*) "Maximum  z =", a(4,6)

end program

