program simplex
    implicit none
    real :: a(5,7), ratio(4), min_r, pivot, mult, x1, x2
    integer :: i, col, row, altcount, degcount

    a(1,:) = [  3.0,   1.0,  1.0,  0.0,  0.0,  0.0, 120.0]
    a(2,:) = [  1.0,   2.0,  0.0,  1.0,  0.0,  0.0, 160.0]
    a(3,:) = [  1.0,   0.0,  0.0,  0.0,  1.0,  0.0,  35.0]
    a(4,:) = [  1.75,  1.0,  0.0,  0.0,  0.0,  1.0, 100.0]
    a(5,:) = [ -7.0,  -6.0,  0.0,  0.0,  0.0,  0.0,   0.0]

    degcount = 0

    do while (minval(a(5,1:6)) < -1.0e-5)
        col = minloc(a(5,1:6), 1)

        do i = 1, 4
            if (a(i,col) > 1.0e-5) then
                ratio(i) = a(i,7) / a(i,col)
            else
                ratio(i) = 1.0e20
            end if
        end do

        min_r = minval(ratio)
        row = minloc(ratio, 1)

        if (count(abs(ratio - min_r) < 1.0e-5 .and. min_r < 1.0e15) > 1) then
            degcount = degcount + 1
        end if

        pivot = a(row,col)
        a(row,:) = a(row,:) / pivot

        do i = 1, 5
            if (i /= row) then
                mult = a(i,col)
                a(i,:) = a(i,:) - mult * a(row,:)
            end if
        end do
    end do

    x1 = 0.0
    x2 = 0.0
    do i = 1, 4
        if (abs(a(i,1) - 1.0) < 1.0e-5 .and. abs(a(5,1)) < 1.0e-5) x1 = a(i,7)
        if (abs(a(i,2) - 1.0) < 1.0e-5 .and. abs(a(5,2)) < 1.0e-5) x2 = a(i,7)
    end do

    write(*,*) "Optimal x1 =", x1
    write(*,*) "Optimal x2 =", x2
    write(*,*) "Maximum  z =", a(5,7)

    if (degcount > 0) then
        write(*,*) "Degeneracy occurred during simplex iterations."
    end if

    altcount = 0
    do col = 1, 6
        if (abs(a(5,col)) < 1.0e-5) then
            if (count(abs(a(1:4,col)) > 1.0e-5) > 1 .or. count(abs(a(1:4,col) - 1.0) < 1.0e-5) /= 1) then
                altcount = altcount + 1
            end if
        end if
    end do

    if (altcount > 0) then
        write(*,*) "Alternative optimal solutions exist."
    end if

end program
