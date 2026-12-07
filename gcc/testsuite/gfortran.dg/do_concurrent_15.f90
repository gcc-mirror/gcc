! { dg-do compile }

subroutine test_it(xx, yy)
  implicit none
  integer :: xx(:), yy(:,:)
  integer :: i, sz1, sz2

  sz1 = size(xx)
  do , concurrent (i = 1 : sz1) local(xx)
    xx(i) = 1
  end do

  sz2 = size(yy,dim=1)
  do , concurrent (i=1:sz2) local_init(yy)
    yy(i,:) = 1
  end do
end
