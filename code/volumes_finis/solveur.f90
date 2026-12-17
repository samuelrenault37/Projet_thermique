module solveur
    use donnees
    implicit none
    
contains

    subroutine gradient_conjugue(n, A, b, x)

        integer, intent(in)::n                       
        real(PR),dimension(n,n),intent(in)::A       
        real(PR),dimension(n),intent(in)::b         
        real(PR),dimension(n),intent(inout)::x      
        real(PR),dimension(n)::r,p,Ap
        real(PR)::alpha,beta,rr,rr_bis,norme_b
        integer::k

        norme_b=sqrt(dot_product(b,b))
        r=b-matmul(A,x)
        p=r
        rr=dot_product(r,r)
        k=0
        do while(sqrt(rr)>eps*norme_b .and. k<Nmax)
            Ap=matmul(A,p)
            alpha=rr/dot_product(Ap,p)
            x=x+alpha*p
            r=r-alpha*Ap

            rr_bis=dot_product(r,r)
            beta=rr_bis/rr
            p=r+beta*p
            rr=rr_bis

            k=k+1
        end do

    end subroutine gradient_conjugue

end module solveur