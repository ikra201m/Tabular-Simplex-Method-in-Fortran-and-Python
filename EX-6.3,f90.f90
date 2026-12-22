program two_phase_simplex
    implicit none
    real :: a(3,7), ratio(2), min_r, pivot, mult, x1, x2
    integer :: i, col, row, altcount, degcount


    a(1,:) = [ 1.0,  2.0, -1.0,  0.0, 1.0, 0.0, 12.0]
    a(2,:) = [ 2.0,  3.0,  0.0, -1.0, 0.0, 1.0, 20.0]
    a(3,:) = [ 0.0,  0.0,  0.0,  0.0, 1.0, 1.0,  0.0]

    a(3,:) = a(3,:) - a(1,:) - a(2,:)

    degcount = 0


    col = 1
    do i = 1, 2
        if (a(i,col) > 1.0e-5) then
            ratio(i) = a(i,7) / a(i,col)
        else
            ratio(i) = 1.0e20
        end if
    end do
    min_r = minval(ratio)
    row = minloc(ratio, 1)
    if (count(abs(ratio - min_r) < 1.0e-5 .and. min_r < 1.0e15) > 1) degcount = degcount + 1

    pivot = a(row,col)
    a(row,:) = a(row,:) / pivot
    do i = 1, 3
        if (i /= row) then
            mult = a(i,col)
            a(i,:) = a(i,:) - mult * a(row,:)
        end if
    end do


    do while (minval(a(3,1:6)) < -1.0e-5)
        col = minloc(a(3,1:6), 1)

        do i = 1, 2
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

        do i = 1, 3
            if (i /= row) then
                mult = a(i,col)
                a(i,:) = a(i,:) - mult * a(row,:)
            end if
        end do
    end do


    a(3,1:4) = [1.0, 2.0, 0.0, 0.0]
    a(3,7)   = 0.0

    do i = 1, 2
        do col = 1, 4
            if (abs(a(i,col) - 1.0) < 1.0e-5 .and. count(abs(a(1:2,col)) > 1.0e-5) == 1) then
                mult = a(3,col)
                a(3,1:4) = a(3,1:4) - mult * a(i,1:4)
                a(3,7)   = a(3,7)   - mult * a(i,7)
            end if
        end do
    end do

    do while (minval(a(3,1:4)) < -1.0e-5)
        col = minloc(a(3,1:4), 1)

        do i = 1, 2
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

        do i = 1, 3
            if (i /= row) then
                mult = a(i,col)
                a(i,:) = a(i,:) - mult * a(row,:)
            end if
        end do
    end do

    x1 = 0.0
    x2 = 0.0
    do i = 1, 2
        if (abs(a(i,1) - 1.0) < 1.0e-5 .and. abs(a(3,1)) < 1.0e-5) x1 = a(i,7)
        if (abs(a(i,2) - 1.0) < 1.0e-5 .and. abs(a(3,2)) < 1.0e-5) x2 = a(i,7)
    end do

    write(*,*) "Optimal x1 =", x1
    write(*,*) "Optimal x2 =", x2
    write(*,*) "Minimum  z =", -a(3,7)

    if (degcount > 0) then
        write(*,*) "Degeneracy occurred during simplex iterations."
    end if

    altcount = 0
    do col = 1, 4
        if (abs(a(3,col)) < 1.0e-5) then
            if (count(abs(a(1:2,col)) > 1.0e-5) > 1 .or. count(abs(a(1:2,col) - 1.0) < 1.0e-5) /= 1) then
                altcount = altcount + 1
            end if
        end if
    end do

    if (altcount > 0) then
        write(*,*) "Alternative optimal solutions exist."
    end if

end program
