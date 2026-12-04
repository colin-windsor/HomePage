!   Colin's towns game				  
!   Christmas 2004
!   Revised from Dom's Version Dec 20 2004
!   Version for 4 players
!   Version for liz and jane Jan2005
!   Version for Virginie  July 2005 
!	Version for October 2007
!   Program subroutine structure
!
!   main
!        tcolors                      ! Set up color schemes
!		 seed                         ! System subroutine: sets random number
!		 trules						  ! Prints on the screen the game rules
!        tvars                        ! Reads in from file towns.txt the game variables
!        tboardreset			      ! Resets arrays retrieving old values
!        tpieces					  ! Prints out the current number of pieces and score for each player
!        tcos						  ! Evaluates trig values for perspective
!		 tboard						  ! Draws the board
!				   tcube              ! Draws a 3d cube 
!                            tpers    ! Draws the perspective xp,yp from 3d x,y,z
!				   tsquare            ! Draws a 3d square
!				   tgrid              ! Draws the grid of squares on the board 
!				   tbanot             ! Annotates the board
!        rand                         ! System routine for random numbers
!        tfit                         ! The towns fitting routine for optimisation of parameters 
!				   texhaust			  ! An exhaustive search for a value move
!				   tdraw              ! Draws an updated board
!				   tboardupdate		  ! Does the drawing
!                            tstats   ! Evaluates statistics for current postion
!                            troad    ! Draws a road
!	                         thouse	  ! Draws a house
!                               tpoly ! Draws a 2d polygon
!                            tcath 	  ! Draws a cathedral
!                            tcast	  ! Draws a castle
!                            thall 	  ! Draws a town hall
!                            theatre  ! Draws a theatre
!				   tupdate            ! Updates the board holdings after a valid move
!                  tadisp 			  ! Displays the moves for each square on the screen
!                  tbdisp 			  ! Displays the board on the screen
!	     tnewreset                    ! Reset the new piece array
!        tcheckpiece                  ! Checks if a new piece fits
!        tlegal                       ! Looks to see if game rules are obeyed
!        tinput                       ! Accepts a move from the keyboard
!   	 tcheckover                   ! Looks for overlap between new and old pieces


 USE MSFLIB	  ! for graphics
 USE PORTLIB
 COMMON v,cosph,sinph,costh,sinth,xv,yv,expv  ! Perspective variables
 COMMON /towns/ npl,nx,ny,itp,npx,npy,npo,ito,itb,itn,itr,its,iot,iba,pna,irm
 integer(2) npl				   ! Number of players
 integer(2) nx,ny			   ! Size of board
 integer(2) itp(4,8)		  ! Number of pieces held AR1,AR2,AR3,AH1,AH2.AH3,BR1
 integer(2) npx(8),npy(8),npo(8),ito(4,8) ! x and y piece length
 INTEGER(2) itb(10,10)           ! Board pieces
 INTEGER(2) itn(10,10)           ! New board piece
 INTEGER(2) itr(4,10,10)         ! Board players roads
 INTEGER(2) its(4,24)          ! Player statistics
 INTEGER(2) iot(24)            ! Overlap statistics
 INTEGER(2) iba(4)             ! Board area
 INTEGER(2) irm(4)             ! Player's largest road
 CHARACTER(1) pna(4)           !Player names
 COMMON /colors/ cw,cr,cb,cgr,cbo,cbg,cte,che,cwa
 integer(4) cw(3),cr(4,3),cb(4,4),cgr,cbo,cbg,cte,che,cwa
 COMMON /exams/irb,i1b,j1b,i2b,j2b,ipb,iob,ibb
 integer(2) irb(100),i1b(100),j1b(100),i2b(100),j2b(100),ipb(100),iob(100)  ! moves
 integer(2) ibb(10,10)         ! Back-up board
 INTEGER(2) nvp(4)             ! Number of valid moves per player
 integer(2) nrt,nht			   ! Number of road and house types
 real(4) v(0:25),cosph,sinph,costh,sinth,xv,yv,expv  ! Perspective variables
 INTEGER(2) ipr				   ! Printing switch
 INTEGER(2) itg				   ! Town game switch
 INTEGER(2) iok,ipi
 TYPE (rccoord)  rc
 INTEGER(4) temp, bcol, iseed
 TYPE (windowconfig) wc
 integer(2) ir,kt,i1,j1,i2,j2,ipl,io,ig,jg,i,j  ! Piece input parameters 
 integer(2) irp,i1p,j1p,i2p,j2p ! Piece input parameters 
 CHARACTER(1) sbu           ! String buffer
 CHARACTER(41) serr           ! String error buffer
 real(4) w(4,12)               ! Weights for score
 real(4) score                 ! Score from exhaust
 real(4) sfac             ! Score factor and limit
 integer(2) nvalid			 ! Number of valid possible positions
 integer(2) ntries			 ! Number of attempts at a good solution
 integer(2) iupd			 ! Perspective update
 integer(2) nplo,npmax				  ! Maximum number of used plots
 integer(2) ngame			  ! number of games
 integer(2) ibpl		  ! Switch to plot board           
 integer(4) result
! INTEGER(2) numfonts, fontnum
 TYPE (qwinfo) winfo
 INTEGER(2) irule


 winfo.TYPE = QWIN$MAX	   ! Maximize frame window
 result = SETWSIZEQQ(QWIN$FRAMEWINDOW, winfo)
 result=SETWSIZEQQ(0, winfo)	! Maximize child window
 winfo.TYPE = QWIN$MAX
 temp = SETWSIZEQQ(QWIN$FRAMEWINDOW, winfo)
 			
 ipr=0  ! Print switch
 iupd=1	 ! Update?
 status = GETWINDOWCONFIG(wc)
 npl=2
 ngame=0
 do while (npl.ge.2) 
 CALL CLEARSCREEN($GCLEARSCREEN)
 temp=SETFONT ('t''Arial''h24w14i')
 CALL tcolors()    ! Set up color schemes
 temp = SETTEXTCOLORRGB(cte)  ! Yellow
 bcol = SETBKCOLORRGB(cbg)	  ! Dark blue-gree
 bcol = SETCOLORRGB(cbg)	  ! Dark blue-gree
 bcol = GETCOLORRGB()
 temp = FLOODFILLRGB (INT2(12), INT2(15), bcol)  ! Important to set
 if (ipr.ge.4) WRITE(*,*) wc.numxpixels, wc.numypixels, wc.numtextcols, wc.numtextrows

 ngame=ngame+1 
 iseed=int(s)		! Set seed
 call seed(iseed)
 call tvars(nrt,nht)		! Read in graphics variables
 irule=v(0)			 ! Rule switch
 CALL trules(v,itg)			 ! print out rules of the game and get type of game
 ipr=v(21)			! Print switch
! npl=2                ! Default of two players
 nx=v(1)			! The number of x and y axis plots
 ny=v(2)
 v(4)=v(4)*wc.numxpixels/1280	! Adjust for varying display resolutions
 v(5)=v(5)*wc.numxpixels/1280
 v(6)=v(6)*wc.numypixels/1024
! npl=v(0)			 ! The number of players
 nx=v(1)			! The number of x and y axis plots
 ny=v(2)
 if(npl.le.0) stop
 s = RTC()		 ! Timing: absolute number of seconds
! s=0	  !XXXXXXXXXXXXXXXXXXXXXXXXXXXXXXX
 call tboardreset(ibb)
 call tpieces(nrt,nht)					! Draws a table of pieces
 call tcos()					! Evaluates trigs for perspective
 call tboard()					! Draws the board
 call tbanot()					! Annotates the board
 if(itg.lt.0) stop
 sfac=v(19)   ! accepted energy fraction
 ibpl=v(23)   !  Board plot switch

 do i=1,npl				 ! Set weights to some initial value
   do j=1,4
     w(i,1)=1			  ! The basic house area score
!     w(i,1+j)=.08/(j**0.5)		! your net plot gain
!     w(i,5+j)=.005/(j**0.5)		! your opponents loss
     w(1,1+j)=.24/(j**0.05)		! your net plot gain	0.15	0.2
     w(1,5+j)=.04/(j**0.1)		! your opponents plot loss.005 0.1
   enddo
   nvp(i)=1		  ! initialise number of valid points
 enddo


 pna(1)='A'
 pna(2)='B'
 pna(3)='C'
 pna(4)='D'
 
 ipl=int(npl*rand(1))+1         ! Set first player
 ipl=1
! CALL SETTEXTPOSITION (INT2(2), INT2(2), rc)
! if (ipr.ge.0) WRITE(*,'(1x,8hPlayer ",a,10h" to start)')pna(ipl)
! call sleep(1)	 ! Pause for a while in seconds

!call troad(7,6,2,1,1) 
!call troad(7,4,2,1,2)
!call thouse(6,6,1,1,1,1,1.0)	   !xxxxxxxxxxxxxxxxxxxxxxxxxxxxxx
!!all thouse(6,4,1,1,2,2,1.0)	   !xxxxxxxxxxxxxxxxxxxxxxxxxxxxxx
!call troad(1,3,2,1,3) 
!call troad(1,1,2,1,4)
!call thouse(3,3,1,1,3,1,1.0)	   !xxxxxxxxxxxxxxxxxxxxxxxxxxxxxx
!call thouse(3,1,1,1,4,2,1.0)	   !xxxxxxxxxxxxxxxxxxxxxxxxxxxxxx
!stop
 kt=1         ! Move number
 if(itg.eq.3) then 			! auto running
   call tfit(v,w,nrt,nht,irule,ipr,ibpl)		  ! Calls fitting of parameters routine
   iend=0
 endif
 iend=1                ! Not yet finished
 do while (iend.gt.0)  ! Carry on till end of game
   if (kt.ge.v(22)) ipr=2    ! switch to change print level
   if (itg.le.0) then  		   ! If the demo
	 ir=irb(kt)
	 i1=i1b(kt)
	 j1=j1b(kt)
	 i2=i2b(kt)
	 j2=j2b(kt)
	 ipl=ipb(kt)
	 io=iob(kt)
	 CALL tnewreset()   ! Reset the new piece array
     CALL tcheckpiece (ir,ipl,ipi,i1,j1,i2,j2,iok,serr,nrt)! Checks if a new piece fits
     CALL tlegal (ir, ipl, iok, serr,ig,jg,kt,irule)	! Looks to see if game rules are obeyed
	 iend=1
     if (kt.gt.28) iend=0      ! End demo

   else		   ! ie not a demo
	 iok=1          ! Switch =0 if piece is OK
	 ntries=0		! The number of attempts for a good piece
     DO WHILE (iok.gt.0)
       ntries=ntries+1	 ! one more try
	   iok=0		! Set to good unless bad
	   serr="                             "		! Reset error string
       if (itg.eq.1) then	   !One player against computer
	     if (ipl.ne.npl) then	! Real players except the last
           if (nvp(ipl).eq.1) then 	 ! If still playing
		     CALL texhaust(w,score,sfac,nvalid,ntries,kt,irp,ipi,i1p,j1p,i2p,j2p,ipl,ipr,nrt,nht,irule)
	         if (nvalid.eq.0) then
		       nvp(ipl)=0
		       serr=' The computer has no valid moves to do'
               iok=0
		     else
		       call tinput(kt,ir,i1,j1,i2,j2,ipl,pna,npl,nx,ny)  ! Accepts a move from the keyboard
		     endif
           endif
     	 else		! The last player is computer
           if (nvp(ipl).eq.1) then 		   			
             CALL texhaust(w,score,sfac,nvalid,ntries,kt,ir,ipi,i1,j1,i2,j2,ipl,ipr,nrt,nht,irule)
	         if (nvalid.eq.0) then
		       nvp(ipl)=0
               iok=0
		       serr=' The computer has no valid moves to do'
		     endif
		   endif
   	     endif
	   endif
	   if (itg.eq.2) then	 ! ie  real players
 	     if (nvp(ipl).eq.1) then   ! If not finished yet?
           CALL texhaust(w,score,sfac,nvalid,ntries,kt,irp,ipi,i1p,j1p,i2p,j2p,ipl,ipr,nrt,nht,irule)
           if (nvalid.eq.0) then
             serr=' You have no valid moves you can do'
		     nvp(ipl)=0
		   else
      	     call tinput(kt,ir,i1,j1,i2,j2,ipl,pna,npl,nx,ny)  ! Accepts a move from the keyboard
		   endif
      	 endif
	   endif
       if (itg.eq.3) then 
 	     if (nvp(ipl).eq.1) then 
  	       call texhaust(w,score,sfac,nvalid,ntries,kt,ir,ipi,i1,j1,i2,j2,ipl,ipr,nrt,nht,irule) ! All computer
	      ! if (iok.eq.2) then
	       if (nvalid.eq.0) then
		     nvp(ipl)=0
		     serr=' You have no valid moves you can do'
		   endif
		 endif
		 iok=0
	   endif
       if (ipr.ge.1) then 
	     CALL SETTEXTPOSITION (INT2(43), INT2(52), rc)
         write(*,'(1x,"ok=",i3," tries=",i2," ipl=",i2," nvi=",4i2)') iok, ntries, ipl,(nvp(k), k=1,npl)      
	   endif
       if (nvp(ipl).gt.0) then 
	     if (ipr.ge.3) then 
	       CALL SETTEXTPOSITION (INT2(42), INT2(52), rc)
           write(*,'(1x,"k=",i3," ir=",i2," i1=",i2," j1=",i2," i2=",i2," j2=",i2," ipl=",i2," nvp=",i2)') kt, ir, i1, j1, i2, j2, ipl,nvp(ipl)      
	     endif
         if (iok.eq.0) CALL tcheckpiece (ir,ipl,ipi,i1,j1,i2,j2,iok,serr,nrt) ! Checks if a new piece fits
	     if (iok.eq.0) CALL tcheckover (iok, serr)  ! Looks for overlap between new and old pieces
         if (iok.eq.0) CALL tlegal (ir, ipl, iok, serr,ig,jg,kt,irule) ! Looks to see if game rules are obeyed
         IF (iok.gt.0) then 	  ! Print error message for not OK
           temp = SETTEXTCOLORRGB(cwa) ! full red + full green
           CALL SETTEXTPOSITION (INT2(8), INT2(2), rc)
           write(*,'(1x,a)') serr      
           temp = SETTEXTCOLORRGB(cte) ! full red + full green
		   nvp(ipl)=1       ! Reset finished
         else
           CALL SETTEXTPOSITION (INT2(8), INT2(2), rc)  ! Clear error line
           call OUTTEXT ('                                    ')
	     ENDIF
	   else
	     iok=0
	   ENDIF
	 !  if (nvp(ipl).gt.0) iok=0
	 END DO	 ! iok not good
						 ! It must be a valid move
     k=0			   ! Look to see if the end of the game
  	 do i=1,npl		
       k=k+nvp(i)		  ! Count total of finished players
     enddo
     if (k.eq.0) then
       serr=' No players have a valid move'
	   CALL SETTEXTPOSITION (INT2(8), INT2(2), rc)
       write(*,'(1x,a)') serr      
       iend=0      !End if no valid moves from either side
     endif
   endIF
   if (iend.gt.0) then 	! If the game continues
	 if (nvp(ipl).gt.0) then ! If the player still in the game
       irb(kt)=ir
  	   i1b(kt)=i1
	   j1b(kt)=j1
	   i2b(kt)=i2
	   j2b(kt)=j2
	   ipb(kt)=ipl  ! Best examples
	   iupd=1.0
 	   call tdraw(iupd,ir,ipi,i1,j1,i2,j2,ipl,kt,ipr,ibpl,nrt,nht)

       call tgate(ig,jg)

       CALL SETTEXTPOSITION (INT2(3), INT2(2), rc)
       write(*,'(1x,a)') serr      
       if (ipr.ge.2) then 
         do i=1,kt
           CALL SETTEXTPOSITION (INT2(5+i), INT2(72), rc)
           write(*,'(1x," Move k=",i2," ipl=",i2," ir=",i2," i1=",i2," j1=",i2," i2=",i2," j2=",i2)') i,ipb(i),irb(i),i1b(i),j1b(i),i2b(i),j2b(i)     
         enddo
	   endif
       if (ipr.ge.1) then 
         CALL SETTEXTPOSITION (INT2(3), INT2(2), rc)
         write (*,*) 'Press Enter to continue'
         read(*,'(a0)') sbu
	   endif
       kt=kt+1
	 endif
  	 ipl=ipl+1
	 if (ipl.gt.npl) ipl=1	   ! Increment players
   endif  ! If not the demo
 enddo			  ! ie if the game continues

 j=0	! Find the maximum score over all the players
 nplo=0	! The total used plots
 do i=1,npl					 ! Loop over players
   nplo=nplo+iba(i)
   if(iba(i).gt.j) then
     ipl=i
     j=iba(i)
   endif  
 enddo
 if(nplo.gt.npmax) npmax=nplo   ! The total plots over all players
 k=0  ! The number of equal winners
 do i=1,npl
   if(iba(i).eq.j) then
     k=k+1
   endif
 enddo

 if (k.gt.1) serr='We have a draw!!!'
 if (k.eq.1) then
   if (ipl.eq.1) serr='The winner is "A"'
   if (ipl.eq.2) serr='The winner is "B"'
   if (ipl.eq.3) serr='The winner is "C"'
   if (ipl.eq.4) serr='The winner is "D"'
 endif
 if (ipr.ge.0) then 
   CALL SETTEXTPOSITION (INT2(3), INT2(2), rc)
   write(*,'(1x,a)') serr      
   write (*,*) 'End: Press Enter to continue'
   read(*,'(a0)') sbu
 endif
 CLOSE(UNIT=1)
 enddo
 STOP 
 END
		 

 SUBROUTINE tdraw(iupd,ir,ipi,i1,j1,i2,j2,ipl,kt,ipr,ibpl,nrt,nht) ! Draws updated board
   COMMON /exams/irb,i1b,j1b,i2b,j2b,ipb,iob,ibb
   COMMON /towns/ npl,nx,ny,itp,npx,npy,npo,ito,itb,itn,itr,its,iot,iba,pna,irm
   integer(2) itp(4,8)		  ! Number of pieces held AR1,AR2,AR3,AH1,AH2.AH3,BR1
   integer(2) npx(8),npy(8),npo(8),ito(4,8) ! x and y piece length
   INTEGER(2) itb(10,10)           ! Board pieces
   INTEGER(2) itn(10,10)           ! New board piece
   INTEGER(2) itr(4,10,10)         ! Board players roads
   INTEGER(2) its(4,24)          ! Player statistics
   INTEGER(2) iot(24),irm(4)            ! Overlap statistics
   INTEGER(2) iba(4)             ! Board area
   integer(2) npl,nx,ny
   integer(2) irb(100),i1b(100),j1b(100),i2b(100),j2b(100),ipb(100),iob(100)  ! board moves
   integer(2) ibb(10,10)         ! Back-up board
   integer(2) iupd			 ! Perspective update
   integer(2) ibpl			! Switch to plot board
   integer(2) ipi            ! piece number
   integer(2) ir,i1,j1,i2,j2,ipl,kt,ipr,nrt,nht,ipp,io
   real(4) w(4,12)               ! Weights for score
   integer(2) ns(4,12)			  ! Statistics for performance

   io=1
   call tupdate(ir,ipl,ipi,i2,j2,kt,ibb)	  ! Update pieces
   call tpieces(nrt,nht)				   ! Display updated piece numbers
   if (ibpl.ge.0) call tadisp(ibb,33,1,'Moves')        ! Display moves array
   if (ibpl.ge.0) call tbdisp(itb,21,1,'Board')        ! Display iboard array
   call tstats(ir,ipp,ipl,w,score,ns,ipr,i2,j2,nrt,nht)		! Get final stats for display
   if (ibpl.ge.2) then  
     if(iupd.gt.0) then 
       call tboardupdate(nx,ny,ir,i1,j1,i2,j2,ipr,ipl,kt)
     else
       if (ir.eq.1) call troad(i1,j1,i2,j2,ipl)
       IF (ir.eq.2) then   ! ie if a building
         if(ipi.eq.nrt+1) then
           if (ipl.eq.1) call tcath(i1,j1,ipl) 
           if (ipl.eq.2) call tcast(i1,j1,ipl)
           if (ipl.eq.3) call thall(i1,j1,ipl) 
           if (ipl.eq.4) call theatre(i1,j1,ipl)
	     else 
	       call thouse(i1,j1,i2,j2,ipl,io,1.0)
	     endif
	   endif
     end if
	 endif
   END


 SUBROUTINE tboardupdate(nx,ny,ir,i1,j1,i2,j2,ipr,ipl,kt)		 ! Updates the perspective board
   USE MSFLIB		 
   COMMON /exams/irb,i1b,j1b,i2b,j2b,ipb,iob,ibb
   integer(2) irb(100),i1b(100),j1b(100),i2b(100),j2b(100),ipb(100),iob(100)  ! board moves
   integer(2) ibb(10,10)         ! Back-up board
   integer(2) kt,ir,i1,j1,i2,j2,ipl,i,j  ! Piece input parameters 
   integer(2) irn,i1n,j1n,i2n,j2n,ipn,ion,ipr   ! New peice parameters 
   integer(2) nx,ny,npn,nps,npe,npw,nqn,nqs,nqe,nqw	  ! North,SEW distances
   integer(2) iused(100)        ! Plots already done for given move
   TYPE (rccoord)  rc
  
   npn=1   ! Set distances over which to update board
   nps=1
   npe=1
   npw=1

   nqw=i1-npw   ! Suggest limits for resetting
   nqe=i1+i2-1+npe
   nqs=j1-nps
   nqn=j1+j2-1+npn

   do i=1,nx*ny   !Set this array to not used
     iused(i)=0
   enddo

   if (nqw.lt.1) nqw=1		! Check to keep within board
   if (nqe.gt.nx) nqe=nx
   if (nqs.lt.1) nqs=1
   if (nqn.gt.ny) nqn=ny

   if (ipr.ge.2) then 
     CALL SETTEXTPOSITION (INT2(40), INT2(52), rc)
     write(*,'(1x," Replot i1=",i2," j1=",i2," kt=",i2," ipl=",i2,)') i1, j1, kt, ipl      
     do i=1,kt
       CALL SETTEXTPOSITION (INT2(5+i), INT2(72), rc)
       write(*,'(1x," Replot kt=",i2," i=",i2," ir=",i2," i1=",i2," j1=",i2," i2=",i2," j2=",i2)') kt,i,irb(i),i1b(i),j1b(i),i2b(i),j2b(i)     
     enddo
     CALL SETTEXTPOSITION (INT2(41), INT2(52), rc)
     write(*,'(1x," Replot nqw=",i2," nqe=",i2," nqs=",i2," nqn=",i2,)') nqw,nqe,nqs,nqn      
   endif

   if (ir.eq.1) call troad(i1,j1,i2,j2,ipl)

   do j=nqn,nqs,-1
     do i=nqw,nqe
	   k=ibb(i,j)    ! Recover details of the kth move
	   if (k.gt.0) then 
	     if(iused(k).eq.0) then 
	       iused(k)=1       !Set to now used
  	       irn=irb(k)
	       i1n=i1b(k)
	       j1n=j1b(k)
	       i2n=i2b(k)
	       j2n=j2b(k)
	       ipn=ipb(k)
	       ion=iob(k)
           IF (irn.eq.2) then 
             if((i2n*j2n).eq.4) then
	           if (ipn.eq.1) call tcath(i1n,j1n,ipn) 
	           if (ipn.eq.2) call tcast(i1n,j1n,ipn)
	           if (ipn.eq.3) call thall(i1n,j1n,ipn) 
	           if (ipl.eq.4) call theatre(i1,j1,ipl) 
	         else 
	           call thouse(i1n,j1n,i2n,j2n,ipn,ion,1.0)
	         endif
		   endif
		 endif
       end if
     enddo
   enddo
 END

 SUBROUTINE tfit(v,w,nrt,nht,irule,ipr,ibpl)	 ! The system v. system game for auto parameter fitting
   USE MSFLIB		 
   COMMON /towns/ npl,nx,ny,itp,npx,npy,npo,ito,itb,itn,itr,its,iot,iba,pna,irm
   COMMON /exams/irb,i1b,j1b,i2b,j2b,ipb,iob,ibb
   integer(2) ibb(10,10)         ! Back-up board
   COMMON /colors/ cw,cr,cb,cgr,cbo,cbg,cte,che,cwa
   integer(4) cw(3),cr(4,3),cb(4,4),cgr,cbo,cbg,cte,che,cwa
   integer(2) irb(100),i1b(100),j1b(100),i2b(100),j2b(100),ipb(100),iob(100)  ! board moves
   integer(2) itp(4,8)		  ! Number of pieces held AR1,AR2,AR3,AH1,AH2.AH3,BR1
   integer(2) npx(8),npy(8),npo(8),ito(4,8) ! x and y piece length
   INTEGER(2) itb(10,10)           ! Board pieces
   INTEGER(2) itn(10,10)           ! New board piece
   INTEGER(2) itr(4,10,10)         ! Board players roads
   INTEGER(2) its(4,24)          ! Player statistics
   INTEGER(2) iot(24),irm(4)            ! Overlap statistics
   INTEGER(2) iba(4)             ! Board area
   integer(2) npl,nx,ny
   CHARACTER(1) pna(4)           !Player names
   integer(2) ir,i1,j1,i2,j2,ipl,ipr ! Piece input parameters 
   integer(2) igame,kt
   integer(2) nvalid,nrt,nht			 ! Number of valid possible positions
   CHARACTER(41) serr 
   TYPE (rccoord)  rc
   real(4) w(4,12)               ! Weights for score
   integer(2) nwins(4)			  ! Number of wins for each game
   integer(2) ndraws			  ! Number of draws for each game
   integer(2) ntries
   integer(2) ngames				! Number of games to play per trial
   integer(2) iok,i,j,k,ipi
   INTEGER(2) nvp(4)             ! Number of valid moves per player
   integer(2) nplo,npmax				  ! Maximum number of used plots
   integer(2) iupd				  ! Update variable
   integer(2) ifile
   real(4) v(0:25)
   integer(2) irule     ! Rule switch
   integer(2) ibpl	   	! Switch to plot board


   
   
   iupd=0	 ! Update?
   ifile=0    !=1 for file output
   do j=1,4		  !A
     w(1,1)=1			  ! The basic house area score
     w(1,1+j)=.24/(j**0.05)		! your net plot gain	0.15	0.2
     w(1,5+j)=.04/(j**0.1)		! your opponents plot loss.005 0.1
   enddo
   do j=1,4		  !B
     w(2,1)=1			  ! The basic house area score
     w(2,1+j)=.24/(j**0.05) 
	 w(2,5+j)=.04/(j**0.1)
   enddo
   do j=1,4		  !C
     w(3,1)=1			  ! The basic house area score
     w(3,1+j)=.04/(j**0.5)
     w(3,5+j)=.005/(j**0.5)
   enddo


   do i=1,npl		
     nwins(i)=0		  ! Initialise number of wins
   enddo

   ndraws=0
   ngames=10					   ! Set no of games
   sfac=v(19)
   do igame=1,ngames
     do i=1,npl		
       nvp(i)=1		  ! initialise number of valid pieces
     enddo
     do i=1,npl			! Set building area
       iba(i)=0
     enddo
     ipl=int(2*int(igame/2)-igame+2) ! Interchange starting players
     kt=1						  ! Initialise go number
     iend=1                ! Not yet finished
     do while (iend.gt.0)  ! Carry on till end of game
	   ntries=0
       if (kt.ge.v(22)) ipr=2    ! switch to change print level
       iok=1
       DO WHILE (iok.gt.0)
         iok=0		! Set to good unless bad
  	     call texhaust(w,score,sfac,nvalid,ntries,kt,ir,ipi,i1,j1,i2,j2,ipl,ipr,nrt,nht,irule) ! Is there a valid move
	     if (nvalid.eq.0) then
		   nvp(ipl)=0
		   serr=' You have no valid moves you can do'
	     else
           if (ipr.ge.3) then 
  	         CALL SETTEXTPOSITION (INT2(47), INT2(2), rc)
             write(*,'(1x,"ok=",i3," ir=",i2," i1=",i2," j1=",i2," i2=",i2," j2=",i2," ipl=",i2)') iok, ir, i1, j1, i2, j2, ipl      
	       endif
		 endif   !nvp=1
		 if (nvp(iok).eq.0) iok=0
  	   END DO	 ! iok not good
       k=0
  	   do i=1,npl		
         k=k+nvp(i)		  ! Count total of finished players
       enddo
       if (ipr.ge.3) then 
	     CALL SETTEXTPOSITION (INT2(45), INT2(52), rc)
         write(*,'(1x,"ok=",i3," tries=",i2," nv1=",i2," nv2=",i2," nv3=",i2," nv4=",i2," ipl=",i2)') iok, ntries, nvp(1), nvp(2), nvp(3), nvp(4), ipl      
	   endif
       if (k.eq.0) then
         iend=0      !End if no valid moves from either side
         iok=0
       endif
	   if (iend.gt.0) then 		 !OK a good piece, not yet ended
         if (nvp(ipl).gt.0) then  ! If this player not yet finished
	       call tdraw(iupd,ir,ipi,i1,j1,i2,j2,ipl,kt,ipr,ibpl,nrt,nht) ! Draws updated board
           irb(kt)=ir
	       i1b(kt)=i1
	       j1b(kt)=j1
	       i2b(kt)=i2
	       j2b(kt)=j2
	       ipb(kt)=ipl  ! Best examples
           if (ipr.ge.0) then 
	         CALL SETTEXTPOSITION (INT2(54), INT2(90), rc)
			 if (npl.eq.2) then 
  		       write (*,'(6h Game:,i3,8h Aplots=,i3,8h Bplots=,i3,7h Total=,i3)') igame, iba(1), iba(2),iba(1)+iba(2)
			 endif
			 if (npl.eq.3) then 
  		       write (*,'(6h Game:,i3,8h Aplots=,i3,8h Bplots=,i3,8h Cplots=,i3)') igame, iba(1), iba(2), iba(3)
			 endif
			 if (npl.eq.4) then 
  		       write (*,'(6h Game:,i3,8h Aplots=,i3,8h Bplots=,i3,8h Cplots=,i3,8h Dplots=,i3)') igame, iba(1), iba(2), iba(3), iba(4)
			 endif
	         if (ipr.ge.2) then 
			   CALL SETTEXTPOSITION (INT2(43), INT2(90), rc)
               write (*,*) 'Press Enter to continue                   '
               read(*,'(a0)') sbu
			 endif
           ENDIF
           kt=kt+1				! Increment move number
 		 endif	 !nvp>0
	   endif	  !iend>0
       ipl=ipl+1
       if (ipl.gt.npl) ipl=1	   ! Increment players
     enddo			! ie not yet ended the game
						  ! The game is now over
     j=0	! The maximum score
	 nplo=0  ! The total used plots
     do i=1,npl
	   nplo=nplo+iba(i)
       if(iba(i).gt.j) then
   	     ipl=i				! The best player
         j=iba(i)		  ! The best score
       endif
     enddo
	 if (nplo.gt.npmax) then
	   npmax=nplo
	   if (ifile.eq.1) then 
	     OPEN(UNIT=1, FILE='goes.txt',STATUS='OLD')
	     do i=1,kt
           write(1,'(1x,7i4)') i,ipb(i),irb(i),i1b(i),j1b(i),i2b(i),j2b(i) ! board moves
	     enddo
	     close(UNIT=1)
	   endif
	 endif
     k=0  ! The number of equal winners
     do i=1,npl
       if(iba(i).eq.j) then
   	     k=k+1
       endif
     enddo
     if (k.gt.1) ndraws=ndraws+1
     if (k.eq.1) then
	   nwins(ipl)=nwins(ipl)+1
     endif
     if (ipr.ge.0) then 
       temp = SETTEXTCOLORRGB(cte) ! full red + full green
       CALL SETTEXTPOSITION (INT2(54), INT2(32), rc)
       if (npl.eq.2) then 
  	     write (*,'(11h Game over:,i3,7h Awins=,i3,7h Bwins=,i3,7h Draws=,i3)') igame, nwins(1),nwins(2),ndraws
  	   endif
       if (npl.eq.3) then 
  	     write (*,'(11h Game over:,i3,7h Awins=,i3,7h Bwins=,i3,7h Cwins=,i3,7h Draws=,i3)') igame, nwins(1),nwins(2),nwins(3),ndraws
  	   endif
       if (npl.eq.4) then 
  	     write (*,'(11h Game over:,i3,7h Awins=,i3,7h Bwins=,i3,7h Cwins=,i3,7h Dwins=,i3,7h Draws=,i3)') igame, nwins(1),nwins(2),nwins(3),nwins(4),ndraws
  	   endif
	   if (ipr.ge.2) write (*,'(7h Plots=,i4,6h Pmax=,i4)') nplo,npmax
       if (ipr.ge.1) read(*,'(a0)') sbu
  	 endif  !iend.ge.0
     call tboardreset(ibb)
     if (ibpl.ge.1) call tbdisp(itb,21,1,'Board')        ! Display iboard array
     call tpieces(nrt,nht)					! Draws a table of pieces
     if (ibpl.eq.2) call tboard()					! Draws the board
     if (ibpl.eq.2) call tbanot()					! Annotates the board
   
   enddo   !To next game
   stop
 END

 SUBROUTINE tcolors()  !Sets all the colour schemes for TOWNS
   USE MSFLIB	
   USE PORTLIB
   COMMON /colors/ cw,cr,cb,cgr,cbo,cbg,cte,che,cwa
   integer(4) cw(3),cr(4,3),cb(4,4),cgr,cbo,cbg,cte,che,cwa,ifil
   INTEGER(2)   x1, y1, x2, y2,ipm,jpm
   INTEGER(4) temp, bcol, bcolor,dummy,lcolor

   cbg = #112205	  ! Dark green
   cte = #FFFFFF      ! White
   che = #00FF00	  ! Green
   cwa = #0000FF	  ! red

   cbo = #00FFFF   ! Plot border yellow
   cgr = #005500   ! Green field Green

   cw(1) = #33AAAA	 ! Wall color 1
   cw(2) = #448888	 ! Wall color 2
   cw(3) = #226666	 ! Wall color 3


   cr(1,1) = #9DDDEE  !Road A 
   cr(1,2) = #999999  !Grey
   cr(1,3) = #444444  !Grey
   cr(2,1) = #6688CC  !Road B 
   cr(2,2) = #888888  !Grey
   cr(2,3) = #666666  !Grey
   cr(3,1) = #3A557A  !Road C 
   cr(3,2) = #333333  !Grey
   cr(3,3) = #222222  !Grey
   cr(4,1) = #222222  !Road D 
   cr(4,2) = #333333  !Grey
   cr(4,3) = #222222  !Grey


   cb(1,1) = #0366BF  !House A side 
   cb(1,2) = #0488FF  !House A roof   0988CC	0448FF
   cb(1,3) = #0155CC  !House A front    ! First player
   cb(1,4) = #0355AA  !House A back roof
   cb(2,1) = #071888  !House B side 
   cb(2,2) = #093899  !House B roof 
   cb(2,3) = #082777  !House B front   ! Second 
   cb(2,4) = #071855
   cb(3,1) = #061155  !House C side 
   cb(3,2) = #0A0266  !House C roof 
   cb(3,3) = #050444  !House C front
   cb(3,4) = #040833
   cb(4,1) = #02080F  !House D side 
   cb(4,2) = #051F3F  !House D roof 
   cb(4,3) = #050722  !House D front
   cb(4,4) = #040611

   ict=0
   if(ict.eq.1) then
     ifil=cb(1,2)
	 icol=cte
     temp = SETTEXTCOLORRGB(cte)  ! Yellow
     bcol = SETBKCOLORRGB(cbg)	  ! Dark blue-gree
     bcol = SETCOLORRGB(cbg)	  ! Dark blue-gree
     bcol = GETCOLORRGB()
     temp = FLOODFILLRGB (INT2(12), INT2(15), bcol)  ! Important to set
     temp = SETTEXTCOLORRGB(cte) ! full red + full green
!     CALL SETTEXTPOSITION (INT2(3), INT2(2), rc)
     write (*,'(7h Color:,i8,4x,z6.6)') ifil,ifil
     write (*,'(7h Color:,i8,4x,z6.6)') icol,icol

     x1 = 80;  y1 = 50
     x2 = 340; y2 = 250
     lcolor = SETCOLORRGB(icol)
     dummy = RECTANGLE( $GBORDER, x1, y1, x2, y2 )
	 ipm=int((x1+x1)/2)
	 jpm=int((y1+y1)/2)
     bcolor = SETCOLORRGB(ifil)
	 dummy = SETPIXELRGB(ipm, jpm, icol)
	 stop
   endif
 END




 SUBROUTINE texhaust (w,score,sfac,nvalid,ntries,kt,ir,ipi,i1,j1,i2,j2,ipl,ipr,nrt,nht,irule)
   USE MSFLIB		 ! Subroutine to fine a new piece by exhaustive weighted search
   COMMON /towns/ npl,nx,ny,itp,npx,npy,npo,ito,itb,itn,itr,its,iot,iba,pna,irm
   COMMON /exams/irb,i1b,j1b,i2b,j2b,ipb,iob,ibb
   integer(2) irb(100),i1b(100),j1b(100),i2b(100),j2b(100),ipb(100),iob(100)  ! board moves
   integer(2) ibb(10,10)         ! Back-up board
   integer(2) itp(4,8)		  ! Number of pieces held AR1,AR2,AR3,AH1,AH2.AH3,BR1
   integer(2) npx(8),npy(8),npo(8),ito(4,8) ! x and y piece length
   INTEGER(2) itb(10,10)           ! Board pieces
   INTEGER(2) itn(10,10)           ! New board piece
   INTEGER(2) itr(4,10,10)         ! Board players roads
   INTEGER(2) its(4,24)          ! Player statistics
   INTEGER(2) iot(24),irm(4)            ! Overlap statistics
   INTEGER(2) iba(4)             ! Board area
   integer(2) npl,nx,ny,ig,jg,iok
   CHARACTER(1) pna(4)           !Player names
   integer(2) ir,ip,i1,j1,i2,j2,ipl,ipr,k,kok ! Piece input parameters 
   integer(2) irx(100),i1x(100),j1x(100),i2m(100),j2m(100),ipx(100),iox(100)  ! Best examples
   real(4) scx(100)   !Maximum scores
   integer(2) iop,iu,ju,kt,ipi
   integer(2) nvalid			 ! Number of valid possible positions
   CHARACTER(40) serr 
   CHARACTER(1) sbv,rbv,tbv              ! String buffer
   TYPE (rccoord)  rc
   real(4) w(4,12)               ! Weights for score
   real(4) score,smax               ! Score from exhaust
   real(4) slim,sfac             ! Score factor and limit
   integer(2) ns(4,12)			  ! Player stats
   integer(2) nbest,ibest,nbx               ! Number of best scores
   integer(2) ntries,nrt,nht
   character(1) slet(10)          !Character of letters
   character(1) srb(2)          !Character for road or building
   integer(2) irule				!rule switch

   slet(1)='A'		
   slet(2)='B'		
   slet(3)='C'		
   slet(4)='D'		
   slet(5)='E'		
   slet(6)='F'		
   slet(7)='G'		
   slet(8)='H'		
   slet(9)='I'		
   slet(10)='J'		
   srb(1)='r'
   srb(2)='b'

   smax=-999.0				     ! Set best score to large negative
   nvalid=0                      ! Zero number of valid possible pieces
   nbx=10						 ! Number of best scores
   nbest=0						 ! Number of good suggestions
   slim=-999.0
   ntries=ntries+1


   if (ipr.ge.3) then  
     CALL SETTEXTPOSITION (INT2(25), INT2(2), rc)
     write(*,'(1x,7hntries:,i4)') ntries
   endif
   
   if (ipr.ge.0) then  
     CALL SETTEXTPOSITION (INT2(2), INT2(2), rc)	   
     write(*,'(1x,5hMove:,i2,21h Builder: The system:,a1,11h!          )') kt,pna(ipl)
   endif
   do ip=1,8                    ! Go over all the piece types of current player
	 if (itp(ipl,ip).gt.0) then ! only bother if there are remaining pieces
       iar = 0                  ! Array index for new piece in new array
       if (ip.le.4) then 
	     ir=1	   ! a road
	   else
	     ir=2	   ! a house
	   endif
       IF (ir.ge.1) iar = iar + ir   ! Add ir for road
       iar = iar + 2*(ipl-1)		 ! Adjust for player
	   i2=npx(ip)                    ! X length of piece
	   j2=npy(ip)	                 ! Y length of piece
	   iop=npo(ip)	                 ! Whether it orientates or not
	   do jp=1,iop+1	             ! Loop over piece orientations
		 if (jp.eq.2) then
           ii=j2			         ! Switch directions
		   j2=i2
		   i2=ii
	     endif 
 		 do iu=1,nx-i2+1	       ! loop over possible x positions
		   do ju=1,ny-j2+1	   ! loop over possible y positions
             iok=0 
             CALL tnewreset()   ! Reset the new piece array
 			 do ki=1,i2
			   iv=iu+ki-1
  			   do kj=1,j2
  				 jv=ju+kj-1
       			 if (itb(iv,jv).gt.0) iok=1       ! ie if the extended space is full
			   enddo
			 enddo
             if (iok.eq.0) then 
 			   do ki=1,i2
			     iv=iu+ki-1
  			     do kj=1,j2
  				   jv=ju+kj-1
  		   	       itn(iv,jv) = iar	 ! if empty add to new
			     enddo
			   enddo
			 endif
	         if(iok.eq.0) CALL tcheckpiece (ir,ipl,ipi,iu,ju,i2,j2,iok,serr,nrt)! Checks if a new piece fits
               if (ipr.ge.3) then
	 	         CALL SETTEXTPOSITION (INT2(35), INT2(60), rc)
			     write(*,'(1x,7hchpiec:,5hMove:,i2,6h Play:,i2,5h iok=,i3,4h iu=,i3,4h ju=,i3)') kt,ipl,iok,iu,ju
                 !read(*,'(a0)') sbu
			   endif
 			 if (iok.eq.0) then
   	           CALL tcheckover (iok, serr)  ! Looks for overlap between new and old pieces
               if (ipr.ge.3) then
	 	         CALL SETTEXTPOSITION (INT2(36), INT2(60), rc)
			     write(*,'(1x,7hchover:,5hMove:,i2,6h Play:,i2,5h iok=,i3,4h iu=,i3,4h ju=,i3)') kt,ipl,iok,iu,ju
                 !read(*,'(a0)') sbu
			   endif
   			   if (iok.eq.0) then
			     call tlegal (ir, ipl, iok, serr,ig,jg,kt,irule) ! Looks to see if game rules are obeyed
   			     if (iok.eq.0) then
			       nvalid=nvalid+1         ! ie a valid possible piece
		           call tstats(ir,ip,ipl,w,score,ns,ipr,i2,j2,nrt,nht) ! Evaluates statistics for current position
                   if (score.ge.smax) then 
  			         smax=score
				   endif
				   slim=smax-sfac
                   if (ipr.ge.3) then
  	 	             CALL SETTEXTPOSITION (INT2(38), INT2(60), rc)
			         write(*,'(1x,6hLLLre=,f6.2,4h sx=,f7.2,4h sm=,f7.2,5h iok=,i3,4h iu=,i3,4h ju=,i3,4h ir=,i3)') score,smax,slim,iok,iu,ju,ir
                     read(*,'(a0)') sbu
			       endif
			       if (score.ge.slim) then
			         if (nbest.le.nbx) then 
		 	           nbest=nbest+1
   			           irx(nbest)=ir
				       i1x(nbest)=iu
				       j1x(nbest)=ju
				       i2m(nbest)=i2
				       j2m(nbest)=j2
					   iox(nbest)=io
					   ipx(nbest)=ipl
					   scx(nbest)=score
					   do k=1,nbest
                           if (ipr.ge.3) then
  	   	                     CALL SETTEXTPOSITION (INT2(34+k), INT2(2), rc)
			                 write(*,'(1x,6h nYYYY,i5,6h scxk=,f7.2,5h  ir=,i3,4h iu=,i3,4h ju=,i3,5h  ir=,i3)') k,scx(k),irx(k),i1x(k),j1x(k),ir
                             if (ipr.ge.3) read(*,'(a0)') sbu
			               endif
					   enddo              ! Cut out moves no longer good enough
                       if (ipr.ge.3) then
  	   	                 CALL SETTEXTPOSITION (INT2(39), INT2(60), rc)
			             write(*,'(1x,7hnbestn=,i5,6h slim=,f7.2,5h iok=,i3,4h ir=,i3,4h iu=,i3,4h ju=,i3)') nbest,smax,iok,ir,iu,ju
                         if (ipr.ge.3) read(*,'(a0)') sbu
			           endif
					   kok=0
					   do k=1,nbest
					     if (scx(k).ge.slim) then  ! ie if still worth keeping
					       kok=kok+1
   				           irx(kok)=irx(k)
				           i1x(kok)=i1x(k)
				           j1x(kok)=j1x(k)
				           i2m(kok)=i2m(k)
				           j2m(kok)=j2m(k)
				           iox(kok)=iox(k)
				           ipx(kok)=ipx(k)
					       scx(kok)=scx(k)
                           if (ipr.ge.3) then
  	   	                     CALL SETTEXTPOSITION (INT2(4+k), INT2(60), rc)
			                 write(*,'(1x,6h kok =,i5,6h scxk=,f7.2,6h slim=,f7.2,4h ir=,i3,5h iro=,i3,4h iu=,i3,4h ju=,i3)') kok,scx(kok),slim,irx(kok),ir,i1x(kok),j1x(kok)
                             if (ipr.ge.3) read(*,'(a0)') sbu
			               endif
						 endif
					   enddo
					   nbest=kok
                       if (ipr.ge.3) then
  	   	                 CALL SETTEXTPOSITION (INT2(40), INT2(60), rc)
			             write(*,'(1x,6hnbest=,i5,6h slim=,f7.2,5h iok=,i3,4h ir=,i3,4h iu=,i3,4h ju=,i3)') nbest,smax,iok,ir,iu,ju
                         if (ipr.ge.3) read(*,'(a0)') sbu
			           endif
				     endif
	 	             if (ipr.ge.2) then 
				       CALL SETTEXTPOSITION (INT2(52), INT2(1), rc)
                       write(*,'(2x,15hPossible move: )')                       
					   sbv=slet(ju)
					   tbv=slet(ju+j2-1)
				       rbv=srb(ir)
				       CALL SETTEXTPOSITION (INT2(53), INT2(1), rc)
                       write(*,'(2x,a1,a1,i1,a1,i1,8h  Score=,f8.3,11h Max score=,f8.3,i3,9h examples)') rbv,sbv,iu-1,tbv,iu+i2-2,score,smax,nbest
                       if (ipr.ge.1) read(*,'(a0)') sbv
				     endif !Print.ge.1
				   endif   ! Score.ge.slim
			     endif	   !iok valid
			   endif		! iok overl
			 endif
		   enddo	  ! x position iu
		 enddo	  ! Y position ju
	   enddo        ! Orientation
     ENDIF			  ! Is there a piece of this type
   enddo             ! Loop over piece types

   if (ipr.ge.3) then 
     CALL SETTEXTPOSITION (INT2(42), INT2(52), rc)
	 write(*,'(1x,9hLoopend: 6hnbest=,i3,5h iok=,i3,8h ntries=,i3,8h nvalid=,i3)') nbest,iok,ntries,nvalid
   endif
!   if (nvalid.gt.0) THEN   !If we have found a valid maximum
   if (nbest.gt.0) THEN   !If we have found a valid maximum
     ibest=nbest*rand(0)+1  ! choose randomly from the best
     ir=irx(ibest)       ! Choose and replace a best values
     i1=i1x(ibest)
     j1=j1x(ibest)
     i2=i2m(ibest)
     j2=j2m(ibest)
	 io=iox(ibest)
     score=scx(ibest)
     if (ipr.ge.3) then 
 	   CALL SETTEXTPOSITION (INT2(19), INT2(51), rc)
	   write(*,'(1x,6hnbest=,i3,7h ibest=,i3,4h ir=,i1,4h i1=,i1,4h j1=,i3,4h i2=,i1,4h j2=,i3, 7h score:,f10.3)') nbest,ibest,ir,i1-1,j1,i2,j2,score
       if (ipr.ge.3) read(*,'(a0)') sbu
	 endif
	 CALL SETTEXTPOSITION (INT2(37), INT2(3), rc)
     if (ipr.ge.2) write (*,'(1x,8h nvalid=,i3,8h ntries=,i3)') nvalid,ntries
     if (ipr.ge.1) then 
	   sbv=slet(j1)
       tbv=slet(j1+j2-1)
	   rbv=srb(ir)
       CALL SETTEXTPOSITION (INT2(59), INT2(1), rc)
       write(*,'(1x,14h Chosen move: ,i3,2x,a1,a1,i1,a1,i1,8h  Score=,f8.3,2x,i3,9h examples)') kt,rbv,sbv,i1-1,tbv,i1+i2-2,score,nbest
	 endif
     CALL tnewreset()   ! Reset the new piece array
     CALL tcheckpiece (ir,ipl,ipi,i1,j1,i2,j2,iok,serr,nrt) ! Checks if a new piece fits
     if (ipr.ge.3) call tbdisp(itn,29,85,'New')        ! Display iboard array
     if (ipr.ge.3) then 
 	   CALL SETTEXTPOSITION (INT2(43), INT2(2), rc)
	   write(*,'(1x,14hFailed nvalid=,i3,6hnbest=,i3)') nvalid,nbest
	 endif
   else
     iok=0    ! Carry on
   endif
 END



 SUBROUTINE tstats(ir,ipp,ipl,w,score,ns,ipr,i2,j2,nrt,nht) 
   USE MSFLIB		                    ! Subroutine to evaluate statistics of any new piece
   COMMON /towns/ npl,nx,ny,itp,npx,npy,npo,ito,itb,itn,itr,its,iot,iba,pna,irm
   COMMON /colors/ cw,cr,cb,cgr,cbo,cbg,cte,che,cwa
   integer(4) cw(3),cr(4,3),cb(4,4),cgr,cbo,cbg,cte,che,cwa
   integer(2) itp(4,8)		  ! Number of pieces held AR1,AR2,AR3,AH1,AH2.AH3,BR1
   integer(2) npx(8),npy(8),npo(8),ito(4,8) ! x and y piece length
   INTEGER(2) itb(10,10)           ! Board pieces
   INTEGER(2) itn(10,10)           ! New board piece
   INTEGER(2) itr(4,10,10)         ! Board players roads
   INTEGER(2) its(4,24)          ! Player statistics
   INTEGER(2) iot(24),irm(4)            ! Overlap statistics
   INTEGER(2) iba(4)             ! Board area
   integer(2) npl,nx,ny,ibu
   CHARACTER(1) pna(4)           !Player names
   integer(2) ns(4,12)			  ! Statistics for performance
   TYPE (rccoord)  rc
   integer(2) ir,ip,jp,iq,jq,i,k,kp,ipa,ipo,ikp,nkp,iok,ipr,ipl,i2,j2,nht,nrt
   real(4) w(4,12)               ! Weights for score
   real(4) score,scoho,scopg,scopl,scool                ! Score from exhaust
   integer(2) ipp  ! Current piece in exhaust

 do i=1,4	   ! Statistics: 1-4 new plots, 5-8 losses 
   do k=1,12
     ns(i,k)=0
   enddo
 enddo
   CALL SETTEXTPOSITION (INT2(15), INT2(30), rc)
   if (ipr.ge.3) write(*,'(1x,5h ipp=,i3)') ipp 
   DO j=1,npl
     irm(j)=0          ! Set maximum size to 0
     do i=1,nrt+nht
       CALL SETTEXTPOSITION (INT2(15+i), INT2(15+20*j), rc)
       if (itp(j,i).gt.0) then 
	     if (i.le.nrt) ibuf=nrt+1-i
	     if (i.gt.nrt) ibuf=nht+5-i
	     if (i.eq.nrt+1) ibuf=2
		 if (i.eq.ipp) then 
		   if (itp(ipl,ipp).eq.1) ibuf=0
		 endif
	   endif
	   if (ibuf.gt.irm(j))irm(j)=ibuf 	   
       if (ipr.ge.2) write(*,'(4i3)') i,itp(j,i),irm(j),ibuf
     enddo
   enddo
 IF (ir.eq.1) THEN            ! ie if a road: Look for new plots
   do jp = 1,ny      ! Look over all plots
     do ip = 1,nx
       IF (itn(ip, jp).gt.0) THEN    ! If it is a new piece square
         iok = 0
         do k = 1,irm(ipl)              ! look over neighbours xxxxxxxxxxxxx
           iq = ip + k            ! look up to k squares on (E)
           IF (iq.le.nx) THEN
             IF (itn(iq, jp).gt.0) iok = 1
	         IF (itb(iq, jp).gt.0) iok = 1
             IF (iok.eq.0) ns(ipl,k) = ns(ipl,k) + 1
           END IF
         enddo
         iok = 0
         do k= 1,irm(ipl)                 ! look over neighbours
           iq = ip - k ! look k squares back	 (W)
           IF (iq.gt.0) THEN
             IF (itn(iq,jp).gt.0)	 iok = 1
		     IF (itb(iq,jp).gt.0)  iok = 1
             IF (iok.eq.0) ns(ipl,k) = ns(ipl,k) + 1
           END IF
         enddo
         iok = 0
         do k= 1,irm(ipl)               ! look over neighbours
           jq = jp + k           ! look k squares up (N)
           IF (jq.le.ny) THEN
             IF (itn(ip,jq).gt.0) iok = 1
		     IF (itb(ip,jq).gt.0) iok = 1
             IF (iok.eq.0) ns(ipl,k) = ns(ipl,k) + 1
           END IF
         enddo
         iok = 0
         do k = 1,irm(ipl)  !look over neighbours
           jq = jp - k ! look k square down  (S)
           IF (jq.gt.0) THEN
             IF (itn(ip,jq).gt.0) iok = 1
		     IF (itb(ip,jq).gt.0) iok = 1
             IF (iok.eq.0) ns(ipl,k) = ns(ipl,k) + 1
           END IF
         ENDDO
       END IF
     ENDDO		 ! end x loop
   ENDDO		! end y loop
 END IF		  ! end if a road

                   ! Evaluate loss of player's accessible plots   
 do jp =1,ny               ! Search for overlap
   do ip = 1,nx
     IF (itn(ip,jp).gt.0) THEN    ! If it is a new piece plot
       iok = 0			! OK unless found otherwise
       ipa = 0			! Not yet found the player's piece
       ipo = 0		   	! not yet found an oppenent's piece
       do k = 1,irm(ipl)  ! look over neighbours
         iq = ip + k ! look up to k squares on (E)
         IF (iq.le.nx) THEN
           if (iok.eq.0) then        ! Dont bother if we've found one
	         ibu=itr(ipl,iq,jp) 
             IF (ibu.gt.0)	then   ! We have his piece
               IF (itn(iq,jp).eq.0) THEN    ! Only bother when not in new
		         ipa = 1			 ! Set the found switch
		         nkp=k                ! Note the k value
  		         do ikp=nkp,irm(ipl)        ! Go backwards to 1	xxxxxxxxxxxxxxxxxxxx
			       ns(ipl,ikp+4)=ns(ipl,ikp+4) + 1  ! Increment the players stats
			     enddo
		       endif
			   iok=1             ! Set iok to ignore further distances
			 endif	 ! ibu>0
	       endif    !iok=0       
           if (iok.eq.0) then        ! Dont bother if we've found one
             do kp=1,npl ! Loop over all players
		       if(kp.ne.ipl) then ! ie only if not the player
		         ibu=itr(kp,iq,jp) 
                 IF (ibu.gt.0)	then   ! We have his piece
                   IF (itn(iq,jp).eq.0) THEN    ! Only bother when not in new
			         ipo = 1			 ! Set the found switch
			         nkp = k                ! Note the k value
  				     do ikp=nkp,irm(ipl)        ! Go backwards to 1	 xxxxxxxxxxxxxxxxxx
				       ns(kp,ikp+4)=ns(kp,ikp+4) + 1  ! Increment the opponents stats
				     enddo
				   endif
				   iok=1             ! Set iok to ignore further distances
			     endif	  !ibu>0
			   endif  ! if not ipl
			 enddo    ! loop over players       
		   endif	! If not ok
		 endif	   ! iq<nx
	   enddo	 ! loop over neighbours	k

       iok = 0
       ipa = 0			! Not yet found the player's piece
       ipo = 0		   	! not yet found an oppenent's piece
       do k = 1,irm(ipl)  ! look over neighbours xxxxxxxxxxxxxxxxxxx
         iq = ip - k ! look back k squares on (W)
         IF (iq.gt.0) THEN
           if (iok.eq.0) then        ! Dont bother if we've found one
             ibu=itr(ipl,iq,jp) 
             IF (ibu.gt.0)	then   ! We have his piece
               IF (itn(iq,jp).eq.0) THEN    ! Only bother when not in new
	  		     ipa = 1			 ! Set the player found switch
				 nkp=k                ! Note the k value
				 do ikp=nkp,irm(ipl)        ! Go backwards to 1xxxxxxxxxxxxxxxxxxxxxxxxxx
				   ns(ipl,ikp+4)=ns(ipl,ikp+4) + 1  ! Increment the players stats
				 enddo
				 iok=1             ! Set iok to ignore further distances
			   endif
		     endif
		   endif           
           if (iok.eq.0) then        ! Dont bother if we've found one
             do kp=1,npl ! Loop over all players
		       if(kp.ne.ipl) then ! ie only if not the player
                 ibu=itr(kp,iq,jp) 
                 IF (ibu.gt.0)	then   ! We have his piece
                   IF (itn(iq,jp).eq.0) THEN    ! Only bother when not in new
			         ipo = 1			 ! Set the oppenent found switch
				     nkp = k                ! Note the k value
				     do ikp=nkp,irm(ipl)        ! Go onwards	xxxxxxxxxxxxxxxxxxxxxxx
				       ns(kp,ikp+4)=ns(kp,ikp+4) + 1  ! Increment the players stats
				     enddo
				     iok=1             ! Set iok to ignore further distances
				   endif
			     endif
			   endif
			 enddo
		   endif           
		 endif
	   enddo
		 
	   iok = 0
       ipa = 0			! Not yet found the player's piece
       ipo = 0		   	! not yet found an oppenent's piece
       do k = 1,irm(ipl)  ! look over neighbours  xxxxxxxxxxxxxxxx
         jq = jp + k ! look up to k squares on (N)
         IF (jq.le.ny) THEN
           if (iok.eq.0) then        ! Dont bother if we've found one
       	     ibu=itr(ipl,ip,jq) 
             IF (ibu.gt.0)	then   ! We have his piece
               IF (itn(ip,jq).eq.0) THEN    ! Only bother when not in new
		  	     ipa = 1			 ! Set the found switch
			     nkp=k                ! Note the k value
			     do ikp=nkp,irm(ipl)        ! Go backwards to 1	 xxxxxxxxxxxxxxxxxxxxxxxxxxxxxx
			       ns(ipl,ikp+4)=ns(ipl,ikp+4) + 1  ! Increment the players stats
			     enddo
				 iok=1             ! Set iok to ignore further distances
			   endif
			 endif
		   endif  
           if (iok.eq.0) then        ! Dont bother if we've found one
             do kp=1,npl ! Loop over all players
		       if(kp.ne.ipl) then ! ie only if not the player
         	     ibu=itr(kp,ip,jq) 
                 IF (ibu.gt.0)	then   ! We have his piece
                   IF (itn(ip,jp).eq.0) THEN    ! Only bother when not in new
			         ipo = 1			 ! Set the found switch
				     nkp = k                ! Note the k value
				     do ikp=nkp,irm(ipl)        ! Go backwards to 1	xxxxxxxxxxxxxxxxxxxxxx
				       ns(kp,ikp+4)=ns(kp,ikp+4) + 1  ! Increment the players stats
				     enddo
				     iok=1             ! Set iok to ignore further distances
				   endif
			     endif
			   endif
			 enddo           
		   endif
		 endif
	   enddo

       iok = 0
       ipa = 0			! Not yet found the player's piece
       ipo = 0		   	! not yet found an oppenent's piece
       do k = 1,irm(ipl)  ! look over neighbours
         jq = jp - k ! look down k squares on (S)
         IF (jq.gt.0) THEN
           if (iok.eq.0) then        ! Dont bother if we've found one
             IF (itr(ipl,ip,jq).gt.0)	then   ! We have his piece
               IF (itn(ip,jq).eq.0) THEN    ! Only bother when not in new
	             ipa = 1			 ! Set the found switch
	    		 nkp=k                ! Note the k value
 				 do ikp=nkp,irm(ipl)        ! Go backwards to 1	xxxxxxxxxxxxxxxxxxxx
				   ns(ipl,ikp+4)=ns(ipl,ikp+4) + 1  ! Increment the players stats
				 enddo
				 iok=1             ! Set iok to ignore further distances
			   endif
			 endif
		   endif           
           if (iok.eq.0) then        ! Dont bother if we've found one
             do kp=1,npl ! Loop over all players
		       if(kp.ne.ipl) then ! ie only if not the player
           	     ibu=itr(kp,ip,jq) 
                 IF (ibu.gt.0)	then   ! We have his piece
                   IF (itn(ip,jp).eq.0) THEN    ! Only bother when not in new
			         ipo = 1			 ! Set the found switch
				     nkp = k                ! Note the k value
				     do ikp=nkp,irm(ipl)        ! Go backwards to 1	xxxxxxxxxxxxxxxxx
				       ns(kp,ikp+4)=ns(kp,ikp+4) + 1  ! Increment the players stats
				     enddo
				     iok=1             ! Set iok to ignore further distances
				   endif
			     endif
			   endif
			 enddo           
		   endif
		 endif
	   enddo


     END IF	   ! if new piece
   enddo	   ! nx loop
 enddo		   ! Ny loop
 score=0.0   	 ! Evaluate net losses gains/losses for each player
 scopg=0.0		 ! Player gain
 scopl=0.0		 ! Player loss
 scool=0.0		 ! Opponent loss
 do i=1,irm(ipl)
   scopg=scopg+ns(ipl,i)*w(ipl,1+i)
   scopl=scopl-ns(ipl,i+4)*w(ipl,1+i)
   do kp=1,npl
     if (kp.ne.ipl) then 
       scool=scool + ns(kp,i+4)*w(kp,5+i)
	 endif
   enddo
 enddo
 if (ir.eq.2) then
   scoho=i2*j2*w(ipl,1) 
 endif
 score=score + scoho + scopg + scopl + scool   ! add house score
 if (ipr.ge.1) then 
   CALL SETTEXTPOSITION (INT2(54), INT2(1), rc)
   write(*,'(2x,21hRoad plot gains Play:,a1,1h:f8.4,5h: n1=,i3,4h n2=,i3,4h n3=,i3,4h n4=,i3)') pna(ipl),scopg,ns(ipl,1),ns(ipl,2),ns(ipl,3),ns(ipl,4)
   write(*,'(2x,21hRoad plot loss  Play:,a1,1h:f8.4,5h: n1=,i3,4h n2=,i3,4h n3=,i3,4h n4=,i3)') pna(ipl),scopl,ns(ipl,1+4),ns(ipl,2+4),ns(ipl,3+4),ns(ipl,4+4)  
   do kp=1,npl
     if (kp.ne.ipl) then 
       write(*,'(2x,21hRoad plot loss  Oppo:,a1,1h:f8.4,5h: n1=,i3,4h n2=,i3,4h n3=,i3,4h n4=,i3)') pna(kp),scool,ns(kp,1+4),ns(kp,2+4),ns(kp,3+4),ns(kp,4+4)
   	 endif
   enddo
   write(*,'(2x,21hHouse area gain Play:,a1,1h:f8.4)') pna(ipl),scoho
 endif
 END




 SUBROUTINE trules(v,itg)
   USE MSFLIB
   COMMON /towns/ npl,nx,ny,itp,npx,npy,npo,ito,itb,itn,itr,its,iot,iba,pna,irm
   integer(2) npl				   ! Number of players
   integer(2) nx,ny			   ! Size of board
   integer(2) itp(4,8)		  ! Number of pieces held AR1,AR2,AR3,AH1,AH2.AH3,BR1
   integer(2) npx(8),npy(8),npo(8),ito(4,8) ! x and y piece length
   INTEGER(2) itb(10,10)           ! Board pieces
   INTEGER(2) itn(10,10)           ! New board piece
   INTEGER(2) itr(4,10,10)         ! Board players roads
   INTEGER(2) its(4,24)          ! Player statistics
   INTEGER(2) iot(24)            ! Overlap statistics
   INTEGER(2) iba(4)             ! Board area
   INTEGER(2) irm(4)             ! Player's largest road
   COMMON /colors/ cw,cr,cb,cgr,cbo,cbg,cte,che,cwa
   integer(4) cw(3),cr(4,3),cb(4,4),cgr,cbo,cbg,cte,che,cwa
   TYPE (rccoord)  rc
   integer(2) itg
   INTEGER(4) temp
   CHARACTER(1) sbu           ! String buffer
   real(4) v(0:25)  
   integer(2) irule           ! Rule index
  
   irule=int(v(0))			 ! Rule switch
   CALL SETTEXTPOSITION (INT2(2), INT2(62), rc)
   temp = SETTEXTCOLORRGB(#00FFFF ) 	! Yellow
   WRITE (*,'(1x,a)') "TOWNS Software  for INVENTIVE: Copyright Colin Windsor: October 2005         " 
   temp = SETTEXTCOLORRGB(che) 
   CALL SETTEXTPOSITION (INT2(4), INT2(2), rc)
   call OUTTEXT ('(0 for a demo; 1 for a builder v. the system [6x8])')
   CALL SETTEXTPOSITION (INT2(5), INT2(2), rc)
   call OUTTEXT ('(2 for 2 players[6x8]; 3 for 3 players [8x9])')
   CALL SETTEXTPOSITION (INT2(6), INT2(2), rc)
   call OUTTEXT ('(4 for 4 players[10x10]); 5 for system v. system)')
   sbu=''
   do while (sbu.eq.'')
     CALL SETTEXTPOSITION (INT2(3), INT2(2), rc)
     temp = SETTEXTCOLORRGB(cte) 
     call OUTTEXT ('Enter number of builders:')
     npl=2		   ! Set default to 2 builders
     itg=2		   ! Game index set to 2
     read(*,'(a0)') sbu
   !sbu='2'
     if (sbu.eq.'0') then	     ! Demo
       itg=0
     endif
     if (sbu.eq.'1') then     ! Play against computer
       itg=1
     endif
     if (sbu.eq.'3') then		! 3 players
	   v(0)=3
	   v(1)=9
	   v(2)=8
	   v(3)=1.75  !Box side length  3'		
       v(4)=37.0  !Scale pix per cm  4'		
       v(5)=500   !x origin in pixels  5'		
       v(6)=700   !y origin in pixels  6'		
       v(7)=15.  !Phi angle  7'				
       v(8)=75.    !Theta angle  8'				
  	   ito(1,3)=1
	   ito(1,5)=5
	   ito(1,6)=3
       npl=3
     endif
     if (sbu.eq.'4') then		! 4 players
	   v(0)=4
	   v(1)=10
	   v(2)=10
	   v(3)=1.75  !Box side length  3'		
       v(4)=32.0  !Scale pix per cm  4'		
       v(5)=500   !x origin in pixels  5'		
       v(6)=700   !y origin in pixels  6'		
       v(7)=15.  !Phi angle  7'				
       v(8)=85.    !Theta angle  8'				
  	   ito(1,3)=1
	   ito(1,5)=5
	   ito(1,6)=4
	   npl=4
     endif
     if (sbu.eq.'5') then		! Computer v computer
	   itg=3
	   npl=2
 !    CALL SETTEXTPOSITION (INT2(7), INT2(2), rc)
 !    call OUTTEXT ('Enter number of players:')
 !    read(*,'(a0)') sbu
 !    if (sbu.eq.'2') npl=2
 !    if (sbu.eq.'3') npl=3
 !    if (sbu.eq.'4') npl=4
     endif
   enddo

   temp = SETTEXTCOLORRGB(che) ! full red + full green
   CALL SETTEXTPOSITION (INT2(4), INT2(50), rc)
   if (npl.eq.2)  call OUTTEXT ('RULES: Builders A and B take it in turns to erect either roads or buildings ')
   if (npl.eq.3)  call OUTTEXT ('RULES: Builders A,B and C take it in turns to erect roads or buildings ')
   if (npl.eq.4)  call OUTTEXT ('RULES: Builders A,B,C and D take it in turns to erect roads or buildings ')
   CALL SETTEXTPOSITION (INT2(5), INT2(57), rc)
   if (irule.eq.0)  call OUTTEXT ('All new roads must adjoin, either the town wall, or any existing road')
   if (irule.eq.1)  call OUTTEXT ('All new roads must adjoin an existing road, (the first to the town wall)')
   CALL SETTEXTPOSITION (INT2(6), INT2(57), rc)
   call OUTTEXT ('All new buildings must adjoin a road belonging to the current builder')
   CALL SETTEXTPOSITION (INT2(7), INT2(57), rc)
   call OUTTEXT ('When no legal building is possible, the greatest building area wins!')
   temp = SETTEXTCOLORRGB(cte) 
 END


 SUBROUTINE tlegal (ir, ipl, iok, serr,ig,jg,kt,irule) ! Looks to see if game rules are obeyed
   USE MSFLIB
   COMMON /colors/ cw,cr,cb,cgr,cbo,cbg,cte,che,cwa
   integer(4) cw(3),cr(4,3),cb(4,4),cgr,cbo,cbg,cte,che,cwa
   COMMON /towns/ npl,nx,ny,itp,npx,npy,npo,ito,itb,itn,itr,its,iot,iba,pna,irm
   integer(2) itp(4,8)		  ! Number of pieces held AR1,AR2,AR3,AH1,AH2.AH3,BR1
   integer(2) npx(8),npy(8),npo(8),ito(4,8) ! x and y piece length
   INTEGER(2) itb(10,10)           ! Board pieces
   INTEGER(2) itn(10,10)           ! New board piece
   INTEGER(2) itr(4,10,10)         ! Board players roads
   INTEGER(2) its(4,24)          ! Player statistics
   INTEGER(2) iot(24),irm(4)            ! Overlap statistics
   INTEGER(2) iba(4)             ! Board area
   INTEGER(2) npl,nx,ny				 ! Board sizes
   CHARACTER(1) pna(4)           !Player names
   integer(2) iar,ir,ipl,iok,ip,jp,iq,jq,ig,jg,j,k
   CHARACTER(40) serr           ! String success buffer
   INTEGER(2) irule
   INTEGER(2) kt

   
!   CALL SETTEXTPOSITION (INT2(42), INT2(1), rc)
!   call OUTTEXT ('Here we are')
!   write(*,'(1x,7h irule=,i5,4h kt=,i5)') irule,kt      
   if(ir.eq.1) then 	   ! Consider roads first
     if(irule.eq.0) then   ! For original rules 
  	   ior = 1
       do jp = 1,ny      ! Search for a board edge
	     if(itn(nx,jp).gt.0) then
	       ior=0
		   ig=nx			 ! Note position of gate
		   jg=jp
	     endif
	     if(itn(int2(1),jp).gt.0) then
	       ior=0
		   ig=1
		   jg=jp
	     endif
	   end do
       do ip = 2,nx-1				 ! Note we have already done corners
	     if(itn(ip,int2(1)).gt.0) then
	       ior=0
		   ig=ip
		   jg=1
	     endif
	     if(itn(ip,ny).gt.0) then
	       ior=0
		   ig=ip
           jg=ny
	     endif
       end do
	   if (ior.eq.1) serr='road is not on the boundary'
	 endif
     if(irule.eq.1) then 
  	   ior = 1
       if (kt.eq.1) then       ! Only if it the first move
         do jp = 1,ny      ! Search for a board edge
	       if(itn(nx,jp).gt.0) then
	         ior=0
		     ig=nx			 ! Note position of gate
		     jg=jp
	       endif
	       if(itn(int2(1),jp).gt.0) then
	         ior=0
		     ig=1
		     jg=jp
	       endif
	     end do
         do ip = 2,nx-1				 ! Note we have already done corners
	       if(itn(ip,int2(1)).gt.0) then
	         ior=0
		     ig=ip
		     jg=1
	       endif
	       if(itn(ip,ny).gt.0) then
	         ior=0
		     ig=ip
             jg=ny
	       endif
         end do
	   endif
       if (ior.eq.1) serr='first road only on boundary'
	 endif
	 iok = 1			 ! look for adjacent road
     iar = 1               ! Not found an adjacent road
     do jp = 1,ny      ! Search for adjacent road
       do ip = 1,nx
        IF (itn(ip, jp).gt.0) THEN     ! ie if we have a new road at this point
          iq = ip - 1
          IF (iq.gt.0) THEN
            do j=1,npl
			  k=2*j-1   ! Look if board has no road for any player
  			  IF (itb(iq,jp).eq.k) iar = 0
			enddo
          END IF
          iq = ip + 1
          IF (iq.le.nx) THEN
            do j=1,npl
			  k=2*j-1   ! Look if board has no road for any player
  			  IF (itb(iq,jp).eq.k) iar = 0
			enddo
          END IF
          jq = jp - 1
          IF (jq.gt.0) THEN
            do j=1,npl
			  k=2*j-1   ! Look if board has no road for any player
  			  IF (itb(ip,jq).eq.k) iar = 0
			enddo
          END IF
          jq = jp + 1
          IF (jq .le. ny) THEN
            do j=1,npl
			  k=2*j-1   ! Look if board has no road for any player
  			  IF (itb(ip,jq).eq.k) iar = 0
			enddo
          END IF
        END IF
      end do 
    end do 
    IF (iar.eq.1) serr = 'Road not adjoining another road'
    IF (iar.eq.0) iok = 0
    IF (ior.eq.0) iok = 0	!Road was on a boundary
    IF (iok.eq.0) serr = '                               ' ! Erase error message
  ELSE              !ie if it is a building
    iob = 1                ! Assume no legal building
    iok = 1					! Assume not there until proved
	iva=2*ipl-1  !iva is the road symbol for the present player
    do jp = 1,ny      ! Search for adjacent road of your player
      do ip =1,nx
        IF (itn(ip, jp).gt.0) THEN     ! ie if we have a new road at this point
          iq = ip - 1
          IF (iq.gt.0) THEN
            IF (itb(iq, jp).eq.iva) iob = 0
          END IF
          iq = ip + 1
          IF (iq.le.nx) THEN
             IF (itb(iq, jp).eq.iva) iob = 0
          END IF
          jq = jp - 1
          IF (jq.gt.0) THEN
            IF (itb(ip, jq).eq.iva) iob = 0
          END IF
          jq = jp + 1
          IF (jq .le. ny) THEN
            IF (itb(ip, jq).eq.iva) iob = 0
          END IF
        END IF
      end do 
    end do 
	IF (iob.gt.0) serr = "House not adjoining your road"
    IF (iob.eq.0) iok = 0
  END IF
  END



 SUBROUTINE tupdate (ir,ipl,ipi,i2,j2,kt,ibb) ! Updates the board
   USE MSFLIB
   COMMON /towns/ npl,nx,ny,itp,npx,npy,npo,ito,itb,itn,itr,its,iot,iba,pna,irm
   integer(2) itp(4,8)		  ! Number of pieces held AR1,AR2,AR3,AH1,AH2.AH3,BR1
   integer(2) npx(8),npy(8),npo(8),ito(4,8) ! x and y piece length
   INTEGER(2) itb(10,10)           ! Board pieces
   INTEGER(2) itn(10,10)           ! New board piece
   INTEGER(2) itr(4,10,10)         ! Board players roads
   INTEGER(2) its(4,24)          ! Player statistics
   INTEGER(2) iot(24),irm(4)            ! Overlap statistics
   INTEGER(2) iba(4)             ! Board area
   integer(2) ir,ipl,i2,j2,npl,nx,ny,ipi,kt
   CHARACTER(1) pna(4)           !Player names
   integer(2) ibb(10,10)         ! Back-up board
 
   itp(ipl,ipi) = itp(ipl,ipi) - 1 ! Decrease the holding list
   
   do jp = 1,ny 
     do ip = 1,nx
	   itb(ip,jp)=itb(ip,jp)+itn(ip,jp)  ! Update board
	   if (ir.eq.1) then  	 ! and update road for each player
	     if	(itn(ip,jp).gt.0) itr(ipl, ip, jp) = itr(ipl, ip, jp) + 1
	   end if
	   if (itn(ip,jp).gt.0) ibb(ip,jp)=kt
     end do
   end do
   if (ir.eq.2) iba(ipl)=iba(ipl)+i2*j2	 ! Update player score
 END

 SUBROUTINE tpieces(nrt,nht)	 ! Prints out the current number of pieces and score for each player 
   USE MSFLIB
   COMMON /towns/ npl,nx,ny,itp,npx,npy,npo,ito,itb,itn,itr,its,iot,iba,pna,irm
   integer(2) itp(4,8)		  ! Number of pieces held AR1,AR2,AR3,AH1,AH2.AH3,BR1
   integer(2) npx(8),npy(8),npo(8),ito(4,8) ! x and y piece length
   INTEGER(2) itb(10,10)           ! Board pieces
   INTEGER(2) itn(10,10)           ! New board piece
   INTEGER(2) itr(4,10,10)         ! Board players roads
   INTEGER(2) its(4,24)          ! Player statistics
   INTEGER(2) iot(24),irm(4)            ! Overlap statistics
   INTEGER(2) iba(4)             ! Board area
   INTEGER(2) npl,nx,ny,nrt,nht
   CHARACTER(1) pna(4)           !Player names
   TYPE (rccoord)  rc


   CALL SETTEXTPOSITION (INT2(9), INT2(1), rc)
   if (npl.eq.2) then 
     WRITE(*,*) ' Builder:  A   B'
     WRITE (*,'(1x,7a)') ' Roads' 
	 do i=1,nrt
       if (ito(1,i).gt.0) WRITE (*,'(4x,i1,1hx,i1,2h: ,2i4)') npx(i),npy(i),itp(1,i),itp(2,i)
	 enddo
     WRITE (*,'(1x,8a)') ' Houses' 
	 do i=1,nht
       if (ito(1,i+nrt).gt.0) WRITE (*,'(4x,i1,1hx,i1,2h: ,2i4)') npx(i+nrt),npy(i+nrt),itp(1,i+nrt),itp(2,i+nrt)
     enddo
	 WRITE(*,*) ' Building area'
     write(*,'(2x,7hTotals:2i4)') iba(1),iba(2)
   endif
   if (npl.eq.3) then 
     WRITE(*,*) ' Builder:  A   B   C'
     WRITE (*,'(1x,7a)') ' Roads' 
	 do i=1,nrt
       if (ito(1,i).gt.0) WRITE (*,'(4x,i1,1hx,i1,2h: ,3i4)') npx(i),npy(i),itp(1,i),itp(2,i),itp(3,i)
     enddo
     WRITE (*,'(1x,8a)') ' Houses' 
	 do i=1,nht
       if (ito(1,i+nrt).gt.0) WRITE (*,'(4x,i1,1hx,i1,2h: ,3i4)') npx(i+nrt),npy(i+nrt),itp(1,i+nrt),itp(2,i+nrt),itp(3,i+nrt)
     enddo
     WRITE(*,*) ' Building area'
     write(*,'(2x,7hTotals:3i4)') iba(1),iba(2),iba(3)
   endif
   if (npl.eq.4) then 
	 WRITE(*,*) ' Builder:  A   B   C   D'
     WRITE (*,'(1x,7a)') ' Roads' 
	 do i=1,nrt
       if (ito(1,i).gt.0) WRITE (*,'(4x,i1,1hx,i1,2h: ,4i4)') npx(i),npy(i),itp(1,i),itp(2,i),itp(3,i),itp(4,i)
     enddo
     WRITE (*,'(1x,8a)') ' Houses' 
	 do i=1,nht
       if (ito(1,i+nrt).gt.0) WRITE (*,'(4x,i1,1hx,i1,2h: ,4i4)') npx(i+nrt),npy(i+nrt),itp(1,i+nrt),itp(2,i+nrt),itp(3,i+nrt),itp(4,i+nrt)
     enddo
     WRITE(*,*) ' Building area'
     write(*,'(2x,7hTotals:4i4)') iba(1),iba(2),iba(3),iba(4)
   endif
 END

 SUBROUTINE tbdisp(itd,idy,idx,stit)        ! Display board array
   USE MSFLIB
   COMMON /towns/ npl,nx,ny,itp,npx,npy,npo,ito,itb,itn,itr,its,iot,iba,pna,irm
   integer(2) npl				   ! Number of players
   integer(2) nx,ny			   ! Size of board
   integer(2) itp(4,8)		  ! Number of pieces held AR1,AR2,AR3,AH1,AH2.AH3,BR1
   integer(2) npx(8),npy(8),npo(8),ito(4,8) ! x and y piece length
   INTEGER(2) itb(10,10)           ! Board pieces
   INTEGER(2) itn(10,10)           ! New board piece
   INTEGER(2) itr(4,10,10)         ! Board players roads
   INTEGER(2) its(4,24)          ! Player statistics
   INTEGER(2) iot(24)            ! Overlap statistics
   INTEGER(2) iba(4)             ! Board area
   INTEGER(2) irm(4)             ! Player's largest road
   TYPE (rccoord)  rc
   INTEGER(2) i,j,k,ip,jp
   INTEGER(2) itd(10,10)           ! New board piece
   CHARACTER(40) stit           ! String title
   CHARACTER(1) cha

   
   CALL SETTEXTPOSITION (INT2(idy), INT2(idx), rc)
   WRITE (*,'(2x,6a)') stit 
   do j = 1,ny 
     jp=idy+ny+1-j
     CALL SETTEXTPOSITION (INT2(jp), INT2(1), rc)
	 if (j.eq.1)cha='A'
	 if (j.eq.2)cha='B'
	 if (j.eq.3)cha='C'
	 if (j.eq.4)cha='D'
	 if (j.eq.5)cha='E'
	 if (j.eq.6)cha='F'
	 if (j.eq.7)cha='G'
	 if (j.eq.8)cha='H'
	 if (j.eq.9)cha='I'
	 if (j.eq.10)cha='J'
     WRITE (*,'(2x,2a)') cha,'|'
     do i = 1,nx
	   ip=idx+2*(i-1)
	   k=itd(i,j)
	   if (k.eq.0) cha='.'
	   if (k.eq.1) cha='A'
	   if (k.eq.2) cha='a'
	   if (k.eq.3) cha='B'
	   if (k.eq.4) cha='b'
	   if (k.eq.5) cha='C'
	   if (k.eq.6) cha='c'
	   if (k.eq.7) cha='D'
	   if (k.eq.8) cha='d'
       CALL SETTEXTPOSITION (INT2(jp), INT2(ip+3), rc)
       WRITE (*,'(2x,a)') cha
     end do
     do i = 1,nx
	   ip=idx+2*(i-1)
       CALL SETTEXTPOSITION (INT2(idy+ny+1), INT2(ip+3), rc)
       WRITE (*,'(2x,a)') '_'  
       CALL SETTEXTPOSITION (INT2(idy+ny+2), INT2(ip+3), rc)
       WRITE (*,'(2x,i1)') i-1  
     enddo
   end do
 END


 SUBROUTINE tadisp(itd,idy,idx,stit)        ! Display board moves
   USE MSFLIB
   COMMON /towns/ npl,nx,ny,itp,npx,npy,npo,ito,itb,itn,itr,its,iot,iba,pna,irm
   integer(2) npl				   ! Number of players
   integer(2) nx,ny			   ! Size of board
   integer(2) itp(4,8)		  ! Number of pieces held AR1,AR2,AR3,AH1,AH2.AH3,BR1
   integer(2) npx(8),npy(8),npo(8),ito(4,8) ! x and y piece length
   INTEGER(2) itb(10,10)           ! Board pieces
   INTEGER(2) itn(10,10)           ! New board piece
   INTEGER(2) itr(4,10,10)         ! Board players roads
   INTEGER(2) its(4,24)          ! Player statistics
   INTEGER(2) iot(24)            ! Overlap statistics
   INTEGER(2) iba(4)             ! Board area
   INTEGER(2) irm(4)             ! Player's largest road
   TYPE (rccoord)  rc
   INTEGER(2) i,j,k,ip,jp
   INTEGER(2) itd(10,10)           ! New board piece
   CHARACTER(40) stit           ! String title

   CALL SETTEXTPOSITION (INT2(idy), INT2(idx), rc)
   WRITE (*,'(2x,6a)') stit 
   do j = 1,ny 
     jp=idy+ny+1-j
     do i = 1,nx
	   ip=idx+3*(i-1)
	   k=itd(i,j)
       CALL SETTEXTPOSITION (INT2(jp), INT2(ip), rc)
       WRITE (*,'(1x,i3)') k
     end do
   end do
 END


 SUBROUTINE tnewreset()   ! Sets the new piece array to blank
   COMMON v,cosph,sinph,costh,sinth,xv,yv,expv
   COMMON /towns/ npl,nx,ny,itp,npx,npy,npo,ito,itb,itn,itr,its,iot,iba,pna,irm
   integer(2) itp(4,8)		  ! Number of pieces held AR1,AR2,AR3,AH1,AH2.AH3,BR1
   integer(2) npx(8),npy(8),npo(8),ito(4,8) ! x and y piece length
   INTEGER(2) itb(10,10)           ! Board pieces
   INTEGER(2) itn(10,10)           ! New board piece
   INTEGER(2) itr(4,10,10)         ! Board players roads
   INTEGER(2) its(4,24)          ! Player statistics
   INTEGER(2) iot(24),irm(4)            ! Overlap statistics
   INTEGER(2) iba(4)             ! Board area
   INTEGER(2) npl,nx,ny				 ! Board sizes

   do jp = 1,ny 
     do ip = 1,nx
       itn(ip,jp)=0		 ! New piece reset
     end do
   end do
 END

 SUBROUTINE tboardreset(ibb)   ! Sets the new piece array to blank
   COMMON v,cosph,sinph,costh,sinth,xv,yv,expv
   COMMON /towns/ npl,nx,ny,itp,npx,npy,npo,ito,itb,itn,itr,its,iot,iba,pna,irm
   integer(2) itp(4,8)		  ! Number of pieces held AR1,AR2,AR3,AH1,AH2.AH3,BR1
   integer(2) npx(8),npy(8),npo(8),ito(4,8) ! x and y piece length
   INTEGER(2) itb(10,10)           ! Board pieces
   INTEGER(2) itn(10,10)           ! New board piece
   INTEGER(2) itr(4,10,10)         ! Board players roads
   INTEGER(2) its(4,24)          ! Player statistics
   INTEGER(2) iot(24),irm(4)            ! Overlap statistics
   INTEGER(2) iba(4)             ! Board area
   INTEGER(2) npl,nx,ny				 ! Board sizes
   integer(2) ibb(10,10)         ! Back-up board


   do jp = 1,ny 
     do ip = 1,nx
       itb(ip,jp)=0		 ! Towns board array
	   ibb(ip,jp)=0		 ! Move array
     end do
   end do

   do i=1,24               ! Reset statistics
     do j=1,4
       its(j,i)=0
	 enddo
   enddo

   DO j=1,npl        ! Retrieve old values for holdings
     DO i = 1,8
       itp(j,i)=ito(1,i)   ! Resets from player 1
     END DO
   END DO
   iba(j)=0          ! Reset building area
 END



 SUBROUTINE tcheckover (iok, serr) ! Looks for overlap between new and old pieces
   COMMON /towns/ npl,nx,ny,itp,npx,npy,npo,ito,itb,itn,itr,its,iot,iba,pna,irm
   integer(2) itp(4,8)		  ! Number of pieces held AR1,AR2,AR3,AH1,AH2.AH3,BR1
   integer(2) npx(8),npy(8),npo(8),ito(4,8) ! x and y piece length
   INTEGER(2) itb(10,10)           ! Board pieces
   INTEGER(2) itn(10,10)           ! New board piece
   INTEGER(2) itr(4,10,10)         ! Board players roads
   INTEGER(2) its(4,24)          ! Player statistics
   INTEGER(2) iot(24),irm(4)            ! Overlap statistics
   INTEGER(2) iba(4)             ! Board area
   integer(2) iok,npl,nx,ny
   CHARACTER(40) serr           ! String error buffer

   do jp = 1,ny 
     do ip = 1,nx
       if (itn(ip,jp).gt.0) then
	     if (itb(ip,jp).gt.0) then
	       serr='Hold on. This piece overlaps an existing'
 		   iok=1
    	 end if
	   end if
     end do
   end do
 END


 SUBROUTINE tcheckpiece (ir,ipl,ipi,i1,j1,i2,j2,iok,serr,nrt)	! Checks if a new piece fits
COMMON /towns/ npl,nx,ny,itp,npx,npy,npo,ito,itb,itn,itr,its,iot,iba,pna,irm
   integer(2) npl				   ! Number of players
   integer(2) nx,ny			   ! Size of board
   integer(2) itp(4,8)		  ! Number of pieces held AR1,AR2,AR3,AH1,AH2.AH3,BR1
   integer(2) npx(8),npy(8),npo(8),ito(4,8) ! x and y piece length
   INTEGER(2) itb(10,10)           ! Board pieces
   INTEGER(2) itn(10,10)           ! New board piece
   INTEGER(2) itr(4,10,10)         ! Board players roads
   INTEGER(2) its(4,24)          ! Player statistics
   INTEGER(2) iot(24)            ! Overlap statistics
   INTEGER(2) iba(4)             ! Board area
   INTEGER(2) irm(4)             ! Player's largest road
   integer(2) iar,ir,ipl,i1,j1,i2,j2,iok,npi,ipi,nrt
   CHARACTER(40) serr           ! String error buffer

   iok=0		 ! A valid input piece
   iar = 0       ! Array index
   IF (ir.ge.1)  iar = iar + ir
   iar = iar + (ipl-1)*2       ! Move on in 2's for each player
   IF (i1.lt.1) then
     serr= 'Piece extends too far W'
	 iok=1
   end if
   IF (i1.gt.nx) then
     serr= 'Piece extends too far E'
	 iok=1
   end if
   IF (i1.lt.1) then
     serr= 'Piece extends too far W'
     iok=1
   end if
   IF (j1.gt.ny) then
     serr= 'Piece extends too far S'
	 iok=1
   end if
   IF (j1.lt.1) then
     serr= 'Piece extends too far N'
	 iok=1
   end if
   if (iok.eq.0) itn(i1, j1) = iar
   IF (i2.gt.1) THEN
     DO j = 2,i2
       i3 = i1 + j - 1
       IF (i3.gt.nx) THEN 
	     serr='Piece extends too far E'
    	 iok=1
	   endif
	   if (i2.gt.4) then
	     serr='No piece more than 4 plots'
		 iok=1
	   endif
	   if (iok.eq.0) itn(i3,j1)=iar
     end do
   END IF
   IF (j2.gt.1) THEN
     DO j = 2,j2
       j3 = j1 + j - 1
       IF (j3.gt.ny) THEN 
	     serr='Piece extends too far N'
    	 iok=1
	   endif			  
	   if (j2.gt.4) then
	     serr='No piece more than 4 plots'
		 iok=1
	   endif
	   if (iok.eq.0) itn(i1,j3)=iar
     end do
   END IF
   IF (i2.gt.1) THEN
     IF (j2.gt.1) THEN 
	   itn(i1 + 1, j1 + 1) = iar
	 END IF
   END IF 
   ipi=0
   

   if (i2.eq.4) then     ! Look for road piece no 1	(4 squares)
     if(j2.eq.1) ipi=1
   endif
   if (i2.eq.1) then
     if(j2.eq.4) ipi=1
   endif
   if (i2.eq.2) then
     if(j2.eq.2) ipi=1
   endif

   if (i2.eq.3) then
     if(j2.eq.1) ipi=2	 ! Look for piece no 2
   endif
   if (i2.eq.1) then
     if(j2.eq.3) ipi=2
   endif

   if (i2.eq.2) then
     if(j2.eq.1) ipi=3	 ! Look for piece no 3
   endif
   if (i2.eq.1) then
     if(j2.eq.2) ipi=3
   endif

   if (i2.eq.1) then
     if(j2.eq.1) ipi=4	! Look for piece no 4
   endif

   if (ir.eq.2) ipi=ipi+nrt	  ! set for roads or buildings
 
   npi=itp(ipl,ipi)
   if (npi.le.0) then
     iok=1
     serr='Oh no you dont! You have not this piece'
   endif
 END
		  

 SUBROUTINE tinput(k,ir,i1,j1,i2,j2,ipl,pna,npl,nx,ny)  ! Accepts a move from the keyboard
   USE MSFLIB
   COMMON /colors/ cw,cr,cb,cgr,cbo,cbg,cte,che,cwa
   integer(4) cw(3),cr(4,3),cb(4,4),cgr,cbo,cbg,cte,che,cwa
   TYPE (rccoord)  rc
   INTEGER(4) temp
   integer(2) ir,i1,j1,i2,j2,ipl,k,ii ! Piece input parameters 
   CHARACTER(1) sbu,sbv,sbw       ! String buffer
   CHARACTER(5) sinpu
   CHARACTER(9) scon 
   CHARACTER(1) pna(4)           !Player names
   integer(2) npl,nx,ny
   CHARACTER(48) serr           ! String error buffer


   call tnewreset()			  ! Resets the new piece array
   CALL SETTEXTPOSITION (INT2(2), INT2(2), rc)
   write(*,'(1x,5hMove:,i2)') k	  
   CALL SETTEXTPOSITION (INT2(2), INT2(9), rc)
   temp = SETTEXTCOLORRGB(cb(ipl,1)) 
   write(*,'(1x,9h Builder:,a,40h                                        )') pna(ipl)
   iok=1
   do while (iok.eq.1)
   	 iok=0
     temp = SETTEXTCOLORRGB(che) 
     CALL SETTEXTPOSITION (INT2(4), INT2(2), rc)
     write(*,*)'Use the format eg "rC4F4"                       '
     write(*,*)' The first letter is r (road) or b (building) '
     write(*,*)' The plot postions are the letter.number pairs    '
     write(*,*)' Final plot position is optional for single plots      '
     sbu=''
     do while (sbu.eq.'')
       CALL SETTEXTPOSITION (INT2(3), INT2(1), rc)
       temp = SETTEXTCOLORRGB(cte) 
       call OUTTEXT (' Enter the new construction type and plot extent:               ')
       CALL SETTEXTPOSITION (INT2(3), INT2(50), rc)
       read(*,*)sinpu
	   sbu=sinpu(1:1)
       if ((sbu.eq.'r').or.(sbu.eq.'R')) then 
 	     ir=1
	     scon=' Road:    '
       else if ((sbu.eq.'b').or.(sbu.eq.'B')) then
         ir=2
	     scon=' Building:'
	   else
         serr=sinpu//': Oh dear!:Choose r or b for the piece type  '
	     iok=1
 	   endif
	   sbu=sinpu(2:2)	 ! Take the second character
       j1=0
	   if ((sbu.eq.'a').or.(sbu.eq.'A')) j1=1	  ! Convert to a letter
       if ((sbu.eq.'b').or.(sbu.eq.'B')) j1=2
       if ((sbu.eq.'c').or.(sbu.eq.'C')) j1=3
       if ((sbu.eq.'d').or.(sbu.eq.'D')) j1=4
       if ((sbu.eq.'e').or.(sbu.eq.'E')) j1=5
       if ((sbu.eq.'f').or.(sbu.eq.'F')) j1=6
	   if (npl.ge.3) then
         if ((sbu.eq.'g').or.(sbu.eq.'G')) j1=7
         if ((sbu.eq.'h').or.(sbu.eq.'H')) j1=8
	   endif
	   if (npl.ge.4) then
         if ((sbu.eq.'i').or.(sbu.eq.'I')) j1=9
         if ((sbu.eq.'j').or.(sbu.eq.'J')) j1=10
	   endif
	   
	   if (j1.eq.0) then			! If not in range
!       temp = SETTEXTCOLORRGB(cwa) 
         serr='Whoops: The initial NS range is illegal'
 !      CALL SETTEXTPOSITION (INT2(7), INT2(2), rc)
  !     WRITE (*,'(1x,31hWhoops: The initial NS range is,i2,1hx,i2)') 1,ny
	     iok=1
       endif
	   sbw=sinpu(3:3)		 !  Take the third character
	   i1=0
       if (sbw.eq.'0') i1=1
       if (sbw.eq.'1') i1=2
       if (sbw.eq.'2') i1=3
       if (sbw.eq.'3') i1=4
       if (sbw.eq.'4') i1=5
       if (sbw.eq.'5') i1=6
       if (sbw.eq.'6') i1=7
       if (sbw.eq.'7') i1=8
	   if (npl.ge.3) then
         if (sbw.eq.'8') i1=9
	   endif
	   if (npl.ge.4) then
         if (sbw.eq.'9') i1=10
	   endif
  	   if (i1.eq.0) then
         temp = SETTEXTCOLORRGB(cwa) 
         CALL SETTEXTPOSITION (INT2(8), INT2(2), rc)
         serr=sinpu//': Whoops: The initial WE range is illegal'
         WRITE (*,'(1x,32hNo good! The initial WE range is,i2,1hx,i2)') 1,nx
	     iok=1
	   endif 
	   sbv=sinpu(4:4)			   !Take the 4th character
       lst=LNBLNK(sinpu) 		   ! Find the length of the string
       if (lst.gt.3) then 	  ! If there is a non-zero extant
         j2=0
	     if ((sbv.eq.'a').or.(sbv.eq.'A')) j2=1	  ! Convert to a letter
         if ((sbv.eq.'b').or.(sbv.eq.'B')) j2=2
         if ((sbv.eq.'c').or.(sbv.eq.'C')) j2=3
         if ((sbv.eq.'d').or.(sbv.eq.'D')) j2=4
         if ((sbv.eq.'e').or.(sbv.eq.'E')) j2=5
         if ((sbv.eq.'f').or.(sbv.eq.'F')) j2=6
	     if (npl.ge.3) then
           if ((sbv.eq.'g').or.(sbv.eq.'G')) j2=7
           if ((sbv.eq.'h').or.(sbv.eq.'H')) j2=8
	     endif
	     if (npl.ge.4) then
           if ((sbv.eq.'i').or.(sbv.eq.'I')) j2=9
           if ((sbv.eq.'j').or.(sbv.eq.'J')) j2=10
	     endif
	     if (j2.eq.0) then
           temp = SETTEXTCOLORRGB(cwa) 
           serr=sinpu//': Oh dear me: The final NS range is illegal'
           CALL SETTEXTPOSITION (INT2(8), INT2(2), rc)
           WRITE (*,'(1x,33hOh dear me: The final NS range is,i2,1hx,i2)') 1,ny
	       iok=1
	     endif
  	     sbw=sinpu(5:5)
	     i2=0
         if (sbw.eq.'0') i2=1
         if (sbw.eq.'1') i2=2
         if (sbw.eq.'2') i2=3
         if (sbw.eq.'3') i2=4
         if (sbw.eq.'4') i2=5
         if (sbw.eq.'5') i2=6
         if (sbw.eq.'6') i2=7
         if (sbw.eq.'7') i2=8
         if (npl.ge.3) then
           if (sbw.eq.'8') i2=9
	     endif
	     if (npl.ge.4) then
           if (sbw.eq.'9') i2=10
	     endif
	     if (i2.eq.0) then
           temp = SETTEXTCOLORRGB(cwa) 
           CALL SETTEXTPOSITION (INT2(8), INT2(2), rc)
           serr=sinpu//': It wont do: The final WE range is illegal'
           WRITE (*,'(1x,33hIt wont do! The final WE range is,i2,1hx,i2)') 1,nx
	       iok=1
         endif
 	   else
 	     j2=j1	  ! Put equal to first plot coordinates for zero extent
	     i2=i1
       endif
	   if (i2.lt.i1) then          ! If the x positions are inverted
	     ii=i1					 ! Swap over: i2>i1
	     i1=i2
	     i2=ii
	   endif
	   if (j2.lt.j1) then          ! If the y positions are inverted
	     ii=j1			   	 ! Swap over: j2>j1
	     j1=j2
	     j2=ii
	   endif		     
	   if (ir.eq.1) then  !if a road 
         if ((i2-i1.gt.0).and.(j2-j1.gt.0)) then
           serr= 'Roads may only be single width'
	       iok=1	   
	     endif
       endif
 !  CALL SETTEXTPOSITION (INT2(2), INT2(30), rc)
 !  write(*,'(1x,10hPosition:(,a1,1h,i1,1h),9h Spread:(,i1,1h,i1,1h))') sbu,i1,j2,i2
 !  pause !XXXXXXXXXXXXXXXXXXXXXXxx


       IF (iok.gt.0) then 	  ! Print error message for not OK
         temp = SETTEXTCOLORRGB(cwa) ! full red + full green
         CALL SETTEXTPOSITION (INT2(8), INT2(2), rc)
         write(*,'(1x,a)') serr      
       endif
     enddo          ! End of iok
   enddo
   CALL SETTEXTPOSITION (INT2(2),INT2(20), rc)
   write(*,'(1x,a)') scon
   i2=i2-i1+1
   j2=j2-j1+1
 END

 
SUBROUTINE tpers(x,y,z,xp,yp)	  ! Draws the perspective xp,yp from 3d x,y,z
  COMMON v,cosph,sinph,costh,sinth,xv,yv,expv
  real(4) v(0:25),cosph,sinph,costh,sinth,xv,yv,expv

  x1= x*cosph + y*sinph
  zz= -y*cosph + x*sinph 
  y1= z*costh - zz*sinth
  z1= z*sinth + zz*costh
  xp=x1-exp(-expv*z1*(xv-x1))
  yp=y1-exp(-expv*z1*(yv-y1))
END



!  SUBROUTINE tpers(x,y,z,xp,yp)	  ! Draws the perspective xp,yp from 3d x,y,z
!  COMMON v,cosph,sinph,costh,sinth,xv,yv,expv
!  real(4) v(0:25),cosph,sinph,costh,sinth,xv,yv,expv
!   x1= x*cosph - y*sinph
!   y1= x*sinph + y*cosph
!   z1= z*costh - y1*sinth
!!   y1= z*sinth + y1*costh
!   xp=x+y*costh
!   yp=z+y*sinth

!END



SUBROUTINE tcos()	! Evaaluates trig values for perspective
   COMMON v,cosph,sinph,costh,sinth,xv,yv,expv
   real(4) v(0:25),cosph,sinph,costh,sinth,xv,yv,expv
 
   cosph=cos(v(7)*3.14159/180)
   sinph=sin(v(7)*3.14159/180)
   costh=cos(v(8)*3.14159/180)
   sinth=sin(v(8)*3.14159/180)
   xv=v(9)
   yv=v(10)
   expv=v(11)
 END


 SUBROUTINE tboard()
   COMMON v,cosph,sinph,costh,sinth,xv,yv,expv
   COMMON /towns/ npl,nx,ny,itp,npx,npy,npo,ito,itb,itn,itr,its,iot,iba,pna,irm
   integer(2) itp(4,8)		  ! Number of pieces held AR1,AR2,AR3,AH1,AH2.AH3,BR1
   integer(2) npx(8),npy(8),npo(8),ito(4,8) ! x and y piece length
   INTEGER(2) itb(10,10)           ! Board pieces
   INTEGER(2) itn(10,10)           ! New board piece
   INTEGER(2) itr(4,10,10)         ! Board players roads
   INTEGER(2) its(4,24)          ! Player statistics
   INTEGER(2) iot(24),irm(4)            ! Overlap statistics
   INTEGER(2) iba(4)             ! Board area
   integer(2) npl,nx,ny
   COMMON /colors/ cw,cr,cb,cgr,cbo,cbg,cte,che,cwa
   integer(4) cw(3),cr(4,3),cb(4,4),cgr,cbo,cbg,cte,che,cwa
   real(4) v(0:25),cosph,sinph,costh,sinth,xv,yv,expv
   integer(2) ica  ! Call for icol

   ica=0
   xm=0
   ym=0
   zm=0
   xx=xm+v(1)*v(3)
   yx=ym+v(2)*v(3)
   zx=zm-v(12)
   icol=#000011
   icol = icol+1
   ifi1 = cw(1)
   ifi3 = cw(2)
   ifi2 = cw(3)
   call tcube(xm-v(17),yx,zm+v(13),xm,yx+v(17),zm-v(12),icol,ifi1,ifi2,ifi3)  ! NW Tower 
   icol = icol+1
   call tcube(xm,yx,zx+v(14),xx,yx+v(17),zm-v(12),icol,ifi1,ifi2,ifi3)  ! N Wall 3
   icol = icol+1
   call tcube(xx,yx,zm+v(13),xx+v(17),yx+v(17),zm-v(12),icol,ifi1,ifi2,ifi3)  ! NE tower 
   icol = icol+1
   call tcube(xm-v(17),ym,zx+v(14),xm,yx,zm-v(12),icol,ifi1,ifi2,ifi3)  ! W Wall 3
   icol = icol+1
   call tcube(xm-v(17),ym-v(17),zm+v(13),xm,ym,zm-v(12),icol,ifi1,ifi2,ifi3)  ! SW Tower 
   icol = icol+1
 
   CALL tcube(xm,ym,zm,xx,yx,zx-v(12),icol,ifi1,ifi2,ifi3)   !under base
   icol = icol+1
   call tcube(xx,ym,zx+v(14),xx+v(17),yx,zm-v(12),icol,ifi1,ifi2,ifi3)  ! E Wall 3
   icol = icol+1
   call tcube(xm,ym-v(17),zx+v(14),xx,yx,zm-v(12),icol,ifi1,ifi2,ifi3)  ! Wall 3
   icol = icol+1
   call tcube(xx,ym-v(17),zm+v(13),xx+v(17),ym,zm-v(12),icol,ifi1,ifi2,ifi3)  ! SE Tower 4

   icol = cbo  ! yellow
   ifi1 = cgr  ! Green
   icol = icol+1
   call tsquare(xm,ym,zm,xx,yx,icol,ifi1)
   icol = icol+1
   call tgrid(xm,ym,zm,xx,yx,icol)
 end


 SUBROUTINE troad(i,j,ie,je,ipl)
   COMMON v,cosph,sinph,costh,sinth,xv,yv,expv
   COMMON /colors/ cw,cr,cb,cgr,cbo,cbg,cte,che,cwa
   integer(4) cw(3),cr(4,3),cb(4,4),cgr,cbo,cbg,cte,che,cwa
   real(4) v(0:25),cosph,sinph,costh,sinth,xv,yv,expv
   INTEGER(2) ipl,i,j,ie,je
   INTEGER(4) icol,ifi1,ifi2,ifi3
   real(4) xm,ym,zm,xx,yx,zx

   
   icol=2+i+256*j	  ! Set unique line colour
   ifi1 = cr(ipl,1)
   ifi2 = cr(ipl,2)
   ifi3 = cr(ipl,3)

   xm=(i-1)*v(3)
   ym=(j-1)*v(3)
   zm=v(16)
   xx=(i+ie-1)*v(3)
   yx=(j+je-1)*v(3)
   zx=0
   call tcube(xm,ym,zm,xx,yx,zx,icol,ifi1,ifi2,ifi3)  ! Wall 3
 END



 SUBROUTINE tbanot()	! Annotates the board
   USE MSFLIB
   COMMON v,cosph,sinph,costh,sinth,xv,yv,expv
   real(4) v(0:25),cosph,sinph,costh,sinth,xv,yv,expv
   TYPE (rccoord)  rc
   real(4) xe,ye,ze,xpe,ype
   integer(2) ix,iy 
   ix=20
   ze=0
   j=1
   DO j = 1,v(2)
     ye=v(3)*(j-0.5)
	 DO i = 0,v(1)-1
	   xe=v(3)*(i+.5)
       call tpers(xe,ye,ze,xpe,ype)
	   iy=(xpe*v(4)+v(5))*160/1280
	   ix=(-ype*v(4)+v(6))*64/1024+1
       CALL SETTEXTPOSITION (ix, iy, rc)
       if (j.eq.1)  WRITE (*,'(1x,a1,i1)') 'A',i 
       if (j.eq.2)  WRITE (*,'(1x,a1,i1)') 'B',i 
       if (j.eq.3)  WRITE (*,'(1x,a1,i1)') 'C',i 
       if (j.eq.4)  WRITE (*,'(1x,a1,i1)') 'D',i
       if (j.eq.5)  WRITE (*,'(1x,a1,i1)') 'E',i 
       if (j.eq.6)  WRITE (*,'(1x,a1,i1)') 'F',i 
       if (j.eq.7)  WRITE (*,'(1x,a1,i1)') 'G',i 
       if (j.eq.8)  WRITE (*,'(1x,a1,i1)') 'H',i 
       if (j.eq.9)  WRITE (*,'(1x,a1,i1)') 'I',i 
       if (j.eq.10)  WRITE (*,'(1x,a1,i1)') 'J',i 
	 END DO   
   END DO   

   ye=(v(2)+3)*v(3)
   xe=0.5*v(1)*v(3)
   call tpers(xe,ye,ze,xpe,ype)
   iy=(xpe*v(4)+v(5))*160/1280
   ix=(-ype*v(4)+v(6))*64/1024+1
   CALL SETTEXTPOSITION (ix, iy, rc)
   WRITE (*,'(1x,a1)') 'N'

   ye=(-1)*v(3)
   call tpers(xe,ye,ze,xpe,ype)
   iy=(xpe*v(4)+v(5))*160/1280
   ix=(-ype*v(4)+v(6))*64/1024+2
   CALL SETTEXTPOSITION (ix, iy, rc)
   WRITE (*,'(1x,a1)') 'S'

   xe=(v(1)+1)*v(3)
   ye=0.5*v(2)*v(3)
   call tpers(xe,ye,ze,xpe,ype)
   iy=(xpe*v(4)+v(5))*160/1280+1
   ix=(-ype*v(4)+v(6))*64/1024+3
   CALL SETTEXTPOSITION (ix, iy, rc)
   WRITE (*,'(1x,a1)') 'E'

   xe=(-1)*v(3)
   call tpers(xe,ye,ze,xpe,ype)
   iy=(xpe*v(4)+v(5))*160/1280 -2
   ix=(-ype*v(4)+v(6))*64/1024-3
   CALL SETTEXTPOSITION (ix, iy, rc)
   WRITE (*,'(1x,a1)') 'W'



 END



 SUBROUTINE tvars(nrt,nht)	   ! Reads in the graphics display parameters
   COMMON v,cosph,sinph,costh,sinth,xv,yv,expv
   COMMON /towns/ npl,nx,ny,itp,npx,npy,npo,ito,itb,itn,itr,its,iot,iba,pna,irm
   integer(2) npl				   ! Number of players
   integer(2) nx,ny			   ! Size of board
   integer(2) itp(4,8)		  ! Number of pieces held AR1,AR2,AR3,AH1,AH2.AH3,BR1
   integer(2) npx(8),npy(8),npo(8),ito(4,8) ! x and y piece length
   INTEGER(2) itb(10,10)           ! Board pieces
   INTEGER(2) itn(10,10)           ! New board piece
   INTEGER(2) itr(4,10,10)         ! Board players roads
   INTEGER(2) its(4,24)          ! Player statistics
   INTEGER(2) iot(24)            ! Overlap statistics
   INTEGER(2) iba(4)             ! Board area
   INTEGER(2) irm(4)             ! Player's largest road
   
   COMMON /exams/irb,i1b,j1b,i2b,j2b,ipb,iob,ibb
   integer(2) irb(100),i1b(100),j1b(100),i2b(100),j2b(100),ipb(100),iob(100)  ! board moves
   integer(2) ibb(10,10)         ! Back-up board
   real(4) v(0:25),cosph,sinph,costh,sinth,xv,yv,expv
   integer(2) ipr,i,j
   integer(2) nrt            ! Number of road types
   integer(2) nht              ! Number of house types
   character*42 vnames(0:25),tbuff
   integer(2) ibuff,ibu(4),irep
   ipr=0
   nvar=23

   OPEN(UNIT=1, FILE='towns.txt',STATUS='OLD')
   DO i = 0,nvar
     READ(1,*) v(i),vnames(i)
     if (ipr.ge.1)  write(*,'(f12.4,3x,a30)') v(i),vnames(i)
   END DO
   
   READ(1,*) nrt, tbuff	  ! Read number of road types
   if (ipr.ge.2)  write(*,'(i3,3x,a30)') nrt,tbuff 
   DO i = 1,nrt	   ! Read pieces from file
     read(1,*) itp(1,i),npx(i),npy(i),npo(i),tbuff
     if (ipr.ge.2)  write(*,'(5i3,3x,a30)') i,itp(1,i),npx(i),npy(i),npo(i),tbuff 
   ENDDO
   READ(1,*) nht, tbuff		! Read number of building types
   if (ipr.ge.2)  write(*,'(i3,3x,a30)') nrt,tbuff 
   DO i = nrt+1,nrt+nht
     read(1,*) itp(1,i),npx(i),npy(i),npo(i),tbuff
     if (ipr.ge.2)  write(*,'(5i3,3x,a30)') i,itp(1,i),npx(i),npy(i),npo(i),tbuff 
   END DO
   if (ipr.ge.4) then  
     DO j=1,npl
       do i=1,nrt+nht
         write(*,'(5i3,3x,a30)') i,itp(j,i),npx(i),npy(i),npo(i),tbuff 
       enddo
     enddo
   endif
   if (ipr.ge.2)  write(*,'(1x,6h npl= ,i3)') npl 
   do i=1,2		 !  Read in extra number of player parameters
     irep=0
	 read(1,*) ibuff,tbuff
	 if (ibuff.eq.npl) then 
	   irep=1
	   v(0)=npl
	 endif
     if (ipr.ge.2)  write(*,'(1x,i3,3x,a30)') ibuff,tbuff  !npl
	 read(1,*) ibuff,tbuff
	 if (irep.eq.1) v(1)=ibuff
     if (ipr.ge.2)  write(*,'(1x,i3,3x,a30)') ibuff,tbuff  !nx
	 read(1,*) ibuff,tbuff
	 if (irep.eq.1) v(2)=ibuff
     if (ipr.ge.2)  write(*,'(1x,i3,3x,a30)') ibuff,tbuff 	!ny
	 read(1,*) ibuff,tbuff
	 if (irep.eq.1) v(4)=ibuff
     if (ipr.ge.2)  write(*,'(1x,i3,3x,a30)') ibuff,tbuff    ! npix 
	 read(1,*) ibuff,tbuff
	 if (irep.eq.1) v(5)=ibuff	 
     if (ipr.ge.2)  write(*,'(1x,i3,3x,a30)') ibuff,tbuff   !off x 
	 read(1,*) ibuff,tbuff
	 if (irep.eq.1) v(6)=ibuff
     if (ipr.ge.2)  write(*,'(1x,i3,3x,a30)') ibuff,tbuff 	! offy
     read(1,*) ibuff,tbuff
	 if (irep.eq.1) v(7)=ibuff							    
	 read(1,*) ibuff,tbuff
     if (ipr.ge.2)  write(*,'(1x,i3,3x,a30)') ibuff,tbuff 
	 if (irep.eq.1) v(8)=ibuff
     read(1,*) ibu(1),ibu(2),ibu(3),ibu(4),tbuff
     if (ipr.ge.2)  write(*,'(1x,4i3,a30)') ibu(1),ibu(2),ibu(3),ibu(4),tbuff 
     if (irep.eq.1) then 
	   do k=1,nrt
	     itp(1,k)=ibu(k)
	   enddo
	 endif
	 read(1,*) ibu(1),ibu(2),ibu(3),ibu(4),tbuff
     if (ipr.ge.2)  write(*,'(1x,4i3,a30)') ibu(1),ibu(2),ibu(3),ibu(4),tbuff 
	 if (irep.eq.1) then 
	   do k=1,nht
	     itp(1,k+nrt)=ibu(k)
	   enddo
	 endif
   enddo

   DO j=2,npl
     DO i = 1,nrt	   ! Extend to other players
       itp(j,i)=itp(1,i)
   	 enddo
   END DO
   DO j=2,npl
     DO i = nrt+1,nrt+nht		! Spread to other players
       itp(j,i)=itp(1,i)
     END DO
   END DO

   do i=1,28
     READ(1,*) k,irb(i),i1b(i),j1b(i),i2b(i),j2b(i),ipb(i),iob(i)
     if (ipr.ge.2)  write(*,'(8i3)') k,irb(i),i1b(i),j1b(i),i2b(i),j2b(i),ipb(i),iob(i) 
   enddo
   close(1)
   do j=1,npl
     DO i = 1,nrt+nht	      ! Copy npo to ito for reset
       ito(j,i)=itp(j,i)
     END DO
   enddo

   if (ipr.ge.1) read(*,'(a0)') sbu

  end


 SUBROUTINE tline(xo,yo,zo,xe,ye,ze,icol)	   ! Draws a [3d] line
   USE MSFLIB
   COMMON v,cosph,sinph,costh,sinth,xv,yv,expv
   real(4) v(0:25),cosph,sinph,costh,sinth,xv,yv,expv
   INTEGER(4)  icol
   real(4) xo,yo,zo,xe,ye,ze
   TYPE (xycoord)  xy

   oldcolor = SETCOLORRGB(icol)    
   call tpers(xo,yo,zo,xpo,ypo)
   call tpers(xe,ye,ze,xpe,ype)
   ipo=v(5)+int(v(4)*xpo)
   jpo=v(6)-int(v(4)*ypo)
   ipe=v(5)+int(v(4)*xpe)
   jpe=v(6)-int(v(4)*ype)
   CALL MOVETO(ipo, jpo, xy )
   status = LINETO(ipe,jpe)
END


 
 SUBROUTINE tsquare(xo,yo,zo,xe,ye,icol,ifi1)
   USE MSFLIB
   COMMON v,cosph,sinph,costh,sinth,xv,yv,expv
   real(4) v(0:25),cosph,sinph,costh,sinth,xv,yv,expv
   INTEGER(4) result, bcolor, lcolor, icol, ifi1
   real(4) xo,yo,zo,xe,ye
   TYPE (xycoord)  poly(5)
  ! xe=xo
   call tpers(xo,yo,zo,xp1,yp1)
   call tpers(xe,yo,zo,xp2,yp2)
   call tpers(xe,ye,zo,xp3,yp3)
   call tpers(xo,ye,zo,xp4,yp4)	!-ye
   ip1=v(5)+int(v(4)*xp1)
   jp1=v(6)-int(v(4)*yp1)
   ip2=v(5)+int(v(4)*xp2)
   jp2=v(6)-int(v(4)*yp2)
   ip3=v(5)+int(v(4)*xp3)
   jp3=v(6)-int(v(4)*yp3)
   ip4=v(5)+int(v(4)*xp4)
   jp4=v(6)-int(v(4)*yp4)
   ipm=(ip1+ip3)/2
   jpm=(jp1+jp3)/2
   poly(1).xcoord = ip1
   poly(1).ycoord = jp1
   poly(2).xcoord = ip2
   poly(2).ycoord = jp2
   poly(3).xcoord = ip3
   poly(3).ycoord = jp3
   poly(4).xcoord = ip4
   poly(4).ycoord = jp4
   poly(5).xcoord = ip1
   poly(5).ycoord = jp1
   lcolor = SETCOLORRGB(icol)   ! White 
   result = POLYGON($GBORDER, poly, INT2(5))
   bcolor = SETCOLORRGB(ifi1)
   if (v(18).gt.0) then 
     if(result.ne.icol) dummy = FLOODFILLRGB (ipm,jpm,bcolor)
   endif
 END


 SUBROUTINE tgrid(xo,yo,zo,xe,ye,icol)
   COMMON v,cosph,sinph,costh,sinth,xv,yv,expv
   INTEGER(4) icol
   real(4) v(0:25)
   real(4) xo,yo,zo,xe,ye
   real(4) x,y


!   ze=zo
   nx=v(1)
   ny=v(2)
   DO i = 1,nx-1
     x=xo+i*(xe-xo)/nx
 	 call tline(x,yo,zo,x,ye,zo,icol)
   END DO   
   
   DO i = 1,ny-1
     y=yo+i*(ye-yo)/ny
	 call tline(xo,y,zo,xe,y,zo,icol)
   END DO   
 END


 
 SUBROUTINE tcube(xo,yo,zo,xe,ye,ze,icol,ifi1,ifi2,ifi3)
   USE MSFLIB			! Three dimensional coloured box
   COMMON v,cosph,sinph,costh,sinth,xv,yv,expv
   real(4) v(0:25),cosph,sinph,costh,sinth,xv,yv,expv
   INTEGER(4) result, bcolor, lcolor, icol, ifi1, ifi2, ifi3
   real(4) xo,yo,zo,xe,ye,ze
   TYPE (xycoord)  poly(5)
 
 
   call tpers(xo,yo,zo,xp1,yp1)   ! front surface
   call tpers(xe,yo,zo,xp2,yp2)
   call tpers(xe,ye,zo,xp3,yp3)
   call tpers(xo,ye,zo,xp4,yp4)
   ip1=v(5)+int(v(4)*xp1)
   jp1=v(6)-int(v(4)*yp1)
   ip2=v(5)+int(v(4)*xp2)
   jp2=v(6)-int(v(4)*yp2)
   ip3=v(5)+int(v(4)*xp3)
   jp3=v(6)-int(v(4)*yp3)
   ip4=v(5)+int(v(4)*xp4)
   jp4=v(6)-int(v(4)*yp4)
   ipm=(ip1+ip3)/2
   jpm=(jp1+jp3)/2
   poly(1).xcoord = ip1
   poly(1).ycoord = jp1
   poly(2).xcoord = ip2
   poly(2).ycoord = jp2
   poly(3).xcoord = ip3
   poly(3).ycoord = jp3
   poly(4).xcoord = ip4
   poly(4).ycoord = jp4
   poly(5).xcoord = ip1
   poly(5).ycoord = jp1
   lcolor = SETCOLORRGB(icol)   ! White 
   result = POLYGON($GBORDER, poly, INT2(5))
   bcolor = SETCOLORRGB(ifi1)
   if (v(18).gt.0) then 
     if(result.ne.icol) dummy = FLOODFILLRGB (ipm,jpm,icol)
   endif


   call tpers(xe,yo,zo,xp1,yp1)		  ! Side surface
   call tpers(xe,ye,zo,xp2,yp2)
   call tpers(xe,ye,ze,xp3,yp3)
   call tpers(xe,yo,ze,xp4,yp4)
   ip1=v(5)+int(v(4)*xp1)
   jp1=v(6)-int(v(4)*yp1)
   ip2=v(5)+int(v(4)*xp2)
   jp2=v(6)-int(v(4)*yp2)
   ip3=v(5)+int(v(4)*xp3)
   jp3=v(6)-int(v(4)*yp3)
   ip4=v(5)+int(v(4)*xp4)
   jp4=v(6)-int(v(4)*yp4)
   ipm=(ip1+ip3)/2
   jpm=(jp1+jp3)/2
   poly(1).xcoord = ip1
   poly(1).ycoord = jp1
   poly(2).xcoord = ip2
   poly(2).ycoord = jp2
   poly(3).xcoord = ip3
   poly(3).ycoord = jp3
   poly(4).xcoord = ip4
   poly(4).ycoord = jp4
   poly(5).xcoord = ip1
   poly(5).ycoord = jp1
   lcolor = SETCOLORRGB(icol)   ! White 
   result = POLYGON($GBORDER, poly, INT2(5))
   bcolor = SETCOLORRGB(ifi3)
   if (v(18).gt.0) then 
     if(result.ne.icol) dummy = FLOODFILLRGB (ipm,jpm,icol)
   endif


   call tpers(xo,yo,zo,xp1,yp1)
   call tpers(xe,yo,zo,xp2,yp2)
   call tpers(xe,yo,ze,xp3,yp3)
   call tpers(xo,yo,ze,xp4,yp4)
   ip1=v(5)+int(v(4)*xp1)
   jp1=v(6)-int(v(4)*yp1)
   ip2=v(5)+int(v(4)*xp2)
   jp2=v(6)-int(v(4)*yp2)
   ip3=v(5)+int(v(4)*xp3)
   jp3=v(6)-int(v(4)*yp3)
   ip4=v(5)+int(v(4)*xp4)
   jp4=v(6)-int(v(4)*yp4)
   ipm=(ip1+ip3)/2
   jpm=(jp1+jp3)/2
   poly(1).xcoord = ip1
   poly(1).ycoord = jp1
   poly(2).xcoord = ip2
   poly(2).ycoord = jp2
   poly(3).xcoord = ip3
   poly(3).ycoord = jp3
   poly(4).xcoord = ip4
   poly(4).ycoord = jp4
   poly(5).xcoord = ip1
   poly(5).ycoord = jp1
   lcolor = SETCOLORRGB(icol)   ! White 
   result = POLYGON($GBORDER, poly, INT2(5))
   bcolor = SETCOLORRGB(ifi2)
   if (v(18).gt.0) then 
     if(result.ne.icol) dummy = FLOODFILLRGB (ipm,jpm,icol)
   endif
 END

 SUBROUTINE tgate(ig,jg)
   USE MSFLIB			! Three dimensional coloured box
   COMMON v,cosph,sinph,costh,sinth,xv,yv,expv
   COMMON /colors/ cw,cr,cb,cgr,cbo,cbg,cte,che,cwa
   integer(4) cw(3),cr(4,3),cb(4,4),cgr,cbo,cbg,cte,che,cwa
   real(4) v(0:25),cosph,sinph,costh,sinth,xv,yv,expv
   INTEGER(2) ig,jg,ip,jp,nx,ny
   INTEGER(4) icol,ifi1,ifi2,ifi3
   real(4) xm,ym,zm,xx,yx,zx

   nx=v(1)
   ny=v(2)
   icol=#123455
   ifi1 = cw(1)
   ifi3 = cw(2)
   ifi2 = cw(3)

   ip=ig
   jp=jg
   if(ig.eq.nx)ip=ig+1 
   if(ig.eq.1)ip=ig-1 
   if(jg.eq.ny)jp=jg+1 
   if(jg.eq.1)jp=jg-1 
   xm=(ip-1)*v(3)
   ym=(jp-1)*v(3)
   zm=v(13)*1.
   xx=(ip)*v(3)
   yx=(jp)*v(3)
   zz=0
   call tcube(xm,ym,zm,xx,yx,zx,icol,ifi1,ifi2,ifi3)  ! Centre
   call tdoor(ig,jg)
 END


 SUBROUTINE tdoor(ig,jg)
   COMMON v,cosph,sinph,costh,sinth,xv,yv,expv
   COMMON /colors/ cw,cr,cb,cgr,cbo,cbg,cte,che,cwa
   integer(4) cw(3),cr(4,3),cb(4,4),cgr,cbo,cbg,cte,che,cwa
    real(4) v(0:25),cosph,sinph,costh,sinth,xv,yv,expv
   real(4) xm,ym,zm,xx,yx,zx,xt,yt,zt
   real(4) xpa(7),ypa(7),zpa(7)
   integer(2) ip,jp,ig,jg

   nx=v(1)
   ny=v(2)
   icol=#126455
   ifil=#010104
   ip=ig
   jp=jg
   zx=v(13)*.75
   zt=v(13)*.5
   zz=0
   zm=0 
   xt=v(3)*0.2
   yt=v(3)*0.2
   zpa(1)=zm
   zpa(2)=zt
   zpa(3)=zx
   zpa(4)=zx
   zpa(5)=zt
   zpa(6)=zm
   if(ig.eq.nx) then     ! East wall
     xm=(ip+1)*v(3)
     ym=(jp-1)*v(3)
     yx=(jp)*v(3)
     xpa(1)=xm		 !'a'
	 xpa(2)=xm
     xpa(3)=xm 
	 xpa(4)=xm
	 xpa(5)=xm
     xpa(6)=xm 
	 ypa(1)=ym+1*yt
	 ypa(2)=ym+1*yt
	 ypa(3)=ym+2*yt
	 ypa(4)=yx-2*yt
	 ypa(5)=yx-1*yt
	 ypa(6)=yx-1*yt
   endif 
   if(ig.eq.1) then	   ! West wall
     xm=(ip-1)*v(3)
     ym=(jp-1)*v(3)
     yx=(jp)*v(3)
     xpa(1)=xm		 !'a'
	 xpa(2)=xm
     xpa(3)=xm 
	 xpa(4)=xm
	 xpa(5)=xm
     xpa(6)=xm 
	 ypa(1)=ym+1*yt
	 ypa(2)=ym+1*yt
	 ypa(3)=ym+2*yt
	 ypa(4)=yx-2*yt
	 ypa(5)=yx-1*yt
	 ypa(6)=yx-1*yt
   endif 
   if(jg.eq.ny) then   !North wall
     ym=(jp)*v(3)
     xm=(ip-1)*v(3)
     xx=(ip)*v(3)
	 xpa(1)=xm+1*xt
	 xpa(2)=xm+1*xt
	 xpa(3)=xm+2*xt
	 xpa(4)=xx-2*xt
	 xpa(5)=xx-1*xt
	 xpa(6)=xx-1*xt
     ypa(1)=ym		 !'a'
	 ypa(2)=ym
     ypa(3)=ym 
	 ypa(4)=ym
	 ypa(5)=ym
     ypa(6)=ym 
   endif
   if(jg.eq.1) then	   ! South wall
     ym=(jp-2)*v(3)
     xm=(ip-1)*v(3)
     xx=(ip)*v(3)
	 xpa(1)=xm+1*xt
	 xpa(2)=xm+1*xt
	 xpa(3)=xm+2*xt
	 xpa(4)=xx-2*xt
	 xpa(5)=xx-1*xt
	 xpa(6)=xx-1*xt
     ypa(1)=ym		 !'a'
	 ypa(2)=ym
     ypa(3)=ym 
	 ypa(4)=ym
	 ypa(5)=ym
     ypa(6)=ym 
   endif 
   CALL tpoly(xpa,ypa,zpa,icol,ifil,INT2(7))
 END

 SUBROUTINE thall(i,j,ipl)  ! Draw the town hall
   USE MSFLIB		
   COMMON v,cosph,sinph,costh,sinth,xv,yv,expv
   COMMON /colors/ cw,cr,cb,cgr,cbo,cbg,cte,che,cwa
   integer(4) cw(3),cr(4,3),cb(4,4),cgr,cbo,cbg,cte,che,cwa
    real(4) v(0:25),cosph,sinph,costh,sinth,xv,yv,expv
   INTEGER(2) ipl,i,j,ip,jp,ie,je,io,jpp
   INTEGER(4) icol,ifi1,ifi2,ifi3
   real(4) xm,ym,zm,xx,yx,zx,xt,yt,zt
   real(4) xpa(7),ypa(7),zpa(7)

   ie=2
   je=1
   icol=2+i+256*j
   ifi1 = cb(ipl,1)
   ifi2 = cb(ipl,2)
   ifi3 = cb(ipl,3)
   ip=i
   jp=j
   io=3
   jpp=jp+1
   call thouse(ip,jpp,ie,je,ipl,io,2.0)		 ! Back of town hall
   
   xm=(i-1)*v(3)		 ! First step
   ym=(j-1)*v(3)
   zm=v(16)*1
   xx=(i+1)*v(3)
   yx=(j)*v(3)
   zx=0
   call tcube(xm,ym,zm,xx,yx,zx,icol,ifi1,ifi2,ifi3)  

   xm=(i-1)*v(3)		 ! Second step
   ym=(j-1)*v(3)+v(16)*2
   zm=v(16)*2
   xx=(i+1)*v(3)
   yx=(j)*v(3)
   zx=v(16)*1
   call tcube(xm,ym,zm,xx,yx,zx,icol,ifi1,ifi2,ifi3)  

   xm=(i-1)*v(3)		 ! Second step
   ym=(j-1)*v(3)+v(16)*4
   zm=v(16)*3
   xx=(i+1)*v(3)
   yx=(j)*v(3)
   zx=v(16)*2
   call tcube(xm,ym,zm,xx,yx,zx,icol,ifi1,ifi2,ifi3)  
  
   zx=v(15)*1.        ! draw door
   zt=v(15)*.75
   zm=v(16)*3	   !16
   xt=v(3)*0.2
   yt=v(3)*0.2
   zpa(1)=zm
   zpa(2)=zt
   zpa(3)=zx
   zpa(4)=zx
   zpa(5)=zt
   zpa(6)=zm
   ym=(j)*v(3)
   xm=(i-.5)*v(3)
   xx=(i+.5)*v(3)
   xpa(1)=xm+1*xt
   xpa(2)=xm+1*xt
   xpa(3)=xm+2*xt
   xpa(4)=xx-2*xt
   xpa(5)=xx-1*xt
   xpa(6)=xx-1*xt
   ypa(1)=ym		 !'a'
   ypa(2)=ym
   ypa(3)=ym 
   ypa(4)=ym
   ypa(5)=ym
   ypa(6)=ym 
   CALL tpoly(xpa,ypa,zpa,icol,ifil,INT2(7))
 END




 SUBROUTINE tcath(i,j,ipl)
   USE MSFLIB			! Three dimensional coloured box
   COMMON v,cosph,sinph,costh,sinth,xv,yv,expv
   COMMON /colors/ cw,cr,cb,cgr,cbo,cbg,cte,che,cwa
   integer(4) cw(3),cr(4,3),cb(4,4),cgr,cbo,cbg,cte,che,cwa
    real(4) v(0:25),cosph,sinph,costh,sinth,xv,yv,expv
   INTEGER(2) ipl,i,j,ip,jp,jjp,ie,je,io
   INTEGER(4) icol,ifi1,ifi2,ifi3
   real(4) xm,ym,zm,xx,yx,zx,xt,yt,zt
   real(4) xpa(7),ypa(7),zpa(7)
   
   icol=2+i+256*j
   ifi1 = cb(ipl,1)
   ifi2 = cb(ipl,2)
   ifi3 = cb(ipl,3)
   ip=i
   jp=j
   jjp=jp+1
   ie=2
   je=1
   io=3
   call thouse(ip,jjp,ie,je,ipl,io,2.0)		 ! Back of cathedral
   
   xm=(i-1)*v(3)
   ym=(j-1)*v(3)
   zm=v(15)*6
   xx=((i-1)+0.666)*v(3)
   yx=(j+1-1)*v(3)
   zx=0
   icol=icol+1
   call tcube(xm,ym,zm,xx,yx,zx,icol,ifi1,ifi2,ifi3)  ! LH tower
   xm=((i-1)+0.666)*v(3)
   zm=v(15)*4
   xx=((i-1)+1.333)*v(3)
   icol=icol+1
   call tcube(xm,ym,zm,xx,yx,zx,icol,ifi1,ifi2,ifi3)  ! Centre
   xm=((i-1)+1.333)*v(3)
   zm=v(15)*6
   xx=((i-1)+2)*v(3)
   icol=icol+1
   call tcube(xm,ym,zm,xx,yx,zx,icol,ifi1,ifi2,ifi3)  ! RH tower

   zx=v(15)*1.5
   zt=v(15)*.75
   zm=0
   xt=v(3)*0.2
   yt=v(3)*0.2
   zpa(1)=zm
   zpa(2)=zt
   zpa(3)=zx
   zpa(4)=zx
   zpa(5)=zt
   zpa(6)=zm
     ym=(j-1)*v(3)	 ! Draw door
     xm=(i-.5)*v(3)
     xx=(i+.5)*v(3)
	 xpa(1)=xm+1*xt
	 xpa(2)=xm+1*xt
	 xpa(3)=xm+2*xt
	 xpa(4)=xx-2*xt
	 xpa(5)=xx-1*xt
	 xpa(6)=xx-1*xt
     ypa(1)=ym		 !'a'
	 ypa(2)=ym
     ypa(3)=ym 
	 ypa(4)=ym
	 ypa(5)=ym
     ypa(6)=ym 
   CALL tpoly(xpa,ypa,zpa,icol,ifil,INT2(7))


 END

 SUBROUTINE theatre(i,j,ipl)
   USE MSFLIB			! Three dimensional coloured box
   COMMON v,cosph,sinph,costh,sinth,xv,yv,expv
   COMMON /colors/ cw,cr,cb,cgr,cbo,cbg,cte,che,cwa
   integer(4) cw(3),cr(4,3),cb(4,4),cgr,cbo,cbg,cte,che,cwa
    real(4) v(0:25),cosph,sinph,costh,sinth,xv,yv,expv
   INTEGER(2) ipl,i,j,ip,jp,ie,je,io,jpp
   INTEGER(4) icol,ifi1,ifi2,ifi3
   real(4) xm,ym,zm,xx,yx,zx,xt,yt,zt
   real(4) xpa(7),ypa(7),zpa(7)

   
   icol=2+i+256*j
   ifi1 = cb(ipl,1)
   ifi2 = cb(ipl,2)
   ifi3 = cb(ipl,3)
   ip=i
   jp=j
   ie=2
   je=1
   io=3
   jpp=jp+1
   call thouse(ip,jpp,ie,je,ipl,io,2.0)		 ! Back of house
   
   xm=((i-1))*v(3)
   ym=(j-1)*v(3)
   zm=v(15)*4
   xx=((i-1)+2)*v(3)
   yx=(j+1)*v(3)
   icol=icol+1
   call tcube(xm,ym,zm,xx,yx,zx,icol,ifi1,ifi2,ifi3)  ! Centre

   xm=(i-0.333)*v(3)
   ym=(j-1)*v(3)
   zm=v(15)*6
   xx=(i+0.333)*v(3)
   yx=(j+1-1)*v(3)
   zx=0
   icol=icol+1
   call tcube(xm,ym,zm,xx,yx,zx,icol,ifi1,ifi2,ifi3)  !  tower
   zx=v(13)*1.
   zt=v(13)*.75
   zm=0
   xt=v(3)*0.2
   yt=v(3)*0.2
   zpa(1)=zm
   zpa(2)=zt
   zpa(3)=zx
   zpa(4)=zx
   zpa(5)=zt
   zpa(6)=zm
     ym=(j-1)*v(3)	 ! Draw door
     xm=(i-.5)*v(3)
     xx=(i+.5)*v(3)
	 xpa(1)=xm+1*xt
	 xpa(2)=xm+1*xt
	 xpa(3)=xm+2*xt
	 xpa(4)=xx-2*xt
	 xpa(5)=xx-1*xt
	 xpa(6)=xx-1*xt
     ypa(1)=ym		 !'a'
	 ypa(2)=ym
     ypa(3)=ym 
	 ypa(4)=ym
	 ypa(5)=ym
     ypa(6)=ym 
   CALL tpoly(xpa,ypa,zpa,icol,ifil,INT2(7))
 END


 SUBROUTINE tcast(i,j,ipl)
   USE MSFLIB			! Three dimensional coloured box
   COMMON v,cosph,sinph,costh,sinth,xv,yv,expv
   COMMON /colors/ cw,cr,cb,cgr,cbo,cbg,cte,che,cwa
   integer(4) cw(3),cr(4,3),cb(4,4),cgr,cbo,cbg,cte,che,cwa
   real(4) v(0:25),cosph,sinph,costh,sinth,xv,yv,expv
   INTEGER(2) i,j,ie,je,ipl
   INTEGER(4) icol,ifi1,ifi2,ifi3
   real(4) xm,ym,zm,xx,yx,zx,xt,yt,zt
   real(4) xpa(7),ypa(7),zpa(7)

     
   icol=2+i+256*j
   ifi1 = cb(ipl,1)  !Red-Grey
   ifi2 = cb(ipl,2)  !Red-Grey
   ifi3 = cb(ipl,3)  !Red-Grey


   ie=2	 ! Set castle size
   je=2

   xm=(i-1)*v(3)
   xx=(i+ie-1)*v(3)
   ym=(j-1)*v(3)
   yx=(j+je-1)*v(3)
   zm=v(15)*3.0
   zx=0
   icol=icol+1
   call tcube(xm,ym,zm,xx,yx,zx,icol,ifi1,ifi2,ifi3)  ! Keep


   xm=(i-1)*v(3)
   xx=(i-1+0.4)*v(3)
   ym=(j+je-1-0.4)*v(3)
   yx=(j+je-1)*v(3)
   zm=v(15)*3.
   zx=0
   call tcube(xm,ym,zm,xx,yx,zx,icol,ifi1,ifi2,ifi3)  ! Back L tower


   xm=(i+ie-1-0.4)*v(3)
   xx=(i+ie-1)*v(3)
   ym=(j+je-1-0.4)*v(3)
   yx=(j+je-1)*v(3)
   zm=v(15)*3
   zx=0
   icol=icol+1
   call tcube(xm,ym,zm,xx,yx,zx,icol,ifi1,ifi2,ifi3)  ! Back R tower

   xm=(i-1)*v(3)
   xx=(i-1+0.4)*v(3)
   ym=(j-1)*v(3)
   yx=(j-1+0.4)*v(3)
   zm=v(15)*3.
   zx=0
   icol=icol+1
   call tcube(xm,ym,zm,xx,yx,zx,icol,ifi1,ifi2,ifi3)  ! Front L tower

   xm=(i+ie-1-0.4)*v(3)
   xx=(i+ie-1)*v(3)
   ym=(j-1)*v(3)
   yx=(j-1+0.4)*v(3)
   zm=v(15)*3.
   zx=0
   icol=icol+1
   call tcube(xm,ym,zm,xx,yx,zx,icol,ifi1,ifi2,ifi3)  ! Front R tower
   zx=v(13)*1.
   zt=v(13)*.75
   zm=0
   xt=v(3)*0.2
   yt=v(3)*0.2
   zpa(1)=zm
   zpa(2)=zt
   zpa(3)=zx
   zpa(4)=zx
   zpa(5)=zt
   zpa(6)=zm
     ym=(j-1)*v(3)	 ! Draw door
     xm=(i-.5)*v(3)
     xx=(i+.5)*v(3)
	 xpa(1)=xm+1*xt
	 xpa(2)=xm+1*xt
	 xpa(3)=xm+2*xt
	 xpa(4)=xx-2*xt
	 xpa(5)=xx-1*xt
	 xpa(6)=xx-1*xt
     ypa(1)=ym		 !'a'
	 ypa(2)=ym
     ypa(3)=ym 
	 ypa(4)=ym
	 ypa(5)=ym
     ypa(6)=ym 
   CALL tpoly(xpa,ypa,zpa,icol,ifil,INT2(7))
 END

 SUBROUTINE thouse(ip,jp,ie,je,ipl,io,hmult)
   USE MSFLIB			! Graphics
   COMMON v,cosph,sinph,costh,sinth,xv,yv,expv
   COMMON /colors/ cw,cr,cb,cgr,cbo,cbg,cte,che,cwa
   integer(4) cw(3),cr(4,3),cb(4,4),cgr,cbo,cbg,cte,che,cwa
   real(4) v(0:25),cosph,sinph,costh,sinth,xv,yv,expv
   INTEGER(2) ipl,ip,jp,ie,je,io
   INTEGER(4) icol,ifil,ifi1,ifi2,ifi3
   real(4) xo,yo,zo,xe,ye,ze,hmult,hrand
   real(4) xpa(6),ypa(6),zpa(6)

   icol=2+ip+256*jp
   ifi1=cb(ipl,1)
   ifi2=cb(ipl,2)
   ifi3=cb(ipl,3)
   ifi4=cb(ipl,4)

   if(io.lt.3) then       ! Special for cathedral 
     if(ie.gt.je) io=1
     if(je.gt.ie) io=2
   else
     io=2
   endif

   if (ie*je.eq.1) io=1  !+int(2*rand(0))
     

   hrand=hmult   !*(0.5+rand(0))   ! Increase the house height randomly
   xo=(ip-1)*v(3)
   xe=(ip+ie-1)*v(3)
   yo=(jp-1)*v(3)
   ye=(jp+je-1)*v(3)
   zo=v(15)*ie*je*hrand
   ze=0
   xa=(xo+xe)/2	  ! Apex co-ords
   ya=(yo+ye)/2
   za=zo+v(3)


   if (io.eq.1) then    ! i.e apex line along x
     xpa(1)=xo		 !'a'
	 xpa(2)=xe
     xpa(3)=xe	 
	 xpa(4)=xo
	 ypa(1)=yo
	 ypa(2)=yo
	 ypa(3)=yo
	 ypa(4)=yo
	 zpa(1)=ze
	 zpa(2)=ze
	 zpa(3)=zo
	 zpa(4)=zo
	 ifil=ifi3
	 CALL tpoly(xpa,ypa,zpa,icol,ifil,INT2(5))


     xpa(1)=xo ! 'b'
	 xpa(2)=xe
     xpa(3)=xe	 
	 xpa(4)=xo
	 ypa(1)=yo
	 ypa(2)=yo
	 ypa(3)=ya
	 ypa(4)=ya
	 zpa(1)=zo
	 zpa(2)=zo
	 zpa(3)=za
	 zpa(4)=za
	 ifil=ifi2
	 CALL tpoly(xpa,ypa,zpa,icol,ifil,INT2(5))   ! Front roof S surface	 "b"

     xpa(1)=xo ! 'd'  Roof back side
	 xpa(2)=xe
     xpa(3)=xe	 
	 xpa(4)=xo
	 ypa(1)=ya
	 ypa(2)=ya
	 ypa(3)=ye
	 ypa(4)=ye
	 zpa(1)=za
	 zpa(2)=za
	 zpa(3)=zo
	 zpa(4)=zo
	 ifil=ifi4
	 CALL tpoly(xpa,ypa,zpa,icol,ifil,INT2(5))   ! Back roof S surface	 "b"

     xpa(1)=xe		 !'c'
	 xpa(2)=xe
	 xpa(3)=xe
	 xpa(4)=xe
	 xpa(5)=xe
	 ypa(1)=yo
	 ypa(2)=ye
	 ypa(3)=ye
	 ypa(4)=ya
	 ypa(5)=yo
	 zpa(1)=ze
	 zpa(2)=ze
	 zpa(3)=zo
	 zpa(4)=za
	 zpa(5)=zo
	 ifil=ifi1
	 CALL tpoly(xpa,ypa,zpa,icol,ifil,INT2(6))  ! Apex side surface	 "c"


   else				    ! i.e apex line along y
     xpa(1)=xe		 !'a'
	 xpa(2)=xe
     xpa(3)=xe	 
	 xpa(4)=xe
	 ypa(1)=yo
	 ypa(2)=ye
	 ypa(3)=ye
	 ypa(4)=yo
	 zpa(1)=ze
	 zpa(2)=ze
	 zpa(3)=zo
	 zpa(4)=zo     
	 ifil=ifi3
  	 CALL tpoly(xpa,ypa,zpa,icol,ifil,INT2(5)) ! Front  S surface	 "a"

     xpa(1)=xe      ! 'b' roof front surface
	 xpa(2)=xe
     xpa(3)=xa	 
	 xpa(4)=xa
	 ypa(1)=yo
	 ypa(2)=ye
	 ypa(3)=ye
	 ypa(4)=yo
	 zpa(1)=zo
	 zpa(2)=zo
	 zpa(3)=za
	 zpa(4)=za
	 ifil=ifi2
	 CALL tpoly(xpa,ypa,zpa,icol,ifil,INT2(5))   ! Front roof S surface	 "b"

     xpa(1)=xa      ! 'd back roof side
	 xpa(2)=xa
     xpa(3)=xo	 
	 xpa(4)=xo
	 ypa(1)=yo
	 ypa(2)=ye
	 ypa(3)=ye
	 ypa(4)=yo
	 zpa(1)=za
	 zpa(2)=za
	 zpa(3)=zo
	 zpa(4)=zo
	 ifil=ifi3
	 CALL tpoly(xpa,ypa,zpa,icol,ifil,INT2(5))   ! Back roof S surface	 "b"

     xpa(1)=xo		 !'c'
	 xpa(2)=xe
	 xpa(3)=xe
	 xpa(4)=xa
	 xpa(5)=xo
	 ypa(1)=yo
	 ypa(2)=yo
	 ypa(3)=yo
	 ypa(4)=yo
	 ypa(5)=yo
	 zpa(1)=ze
	 zpa(2)=ze
	 zpa(3)=zo
	 zpa(4)=za
	 zpa(5)=zo
	 ifil=ifi1
	 CALL tpoly(xpa,ypa,zpa,icol,ifil,INT2(6))  ! Apex side surface	 "c"

   endif
 END
  
			  	  
 SUBROUTINE tpoly(xpa,ypa,zpa,icol,ifil,npoly)	 ! Polygon shape drawing
   USE MSFLIB			! Three dimensional coloured box
   COMMON v,cosph,sinph,costh,sinth,xv,yv,expv
   real(4) v(0:25),cosph,sinph,costh,sinth,xv,yv,expv
   INTEGER(2) npoly
   INTEGER(4) result,lcolor,bcolor,dummy
   INTEGER(4) icol,ifil
   INTEGER(2) ip1,ip2,ip3,ip4,ip5,ip6,jp1,jp2,jp3,jp4,jp5,jp6,ipm,jpm
   real(4) xpa(7),ypa(7),zpa(7)
   TYPE (xycoord) poly(7)

   call tpers(xpa(1),ypa(1),zpa(1),xp1,yp1)   ! Get tperspective values
   call tpers(xpa(2),ypa(2),zpa(2),xp2,yp2)
   call tpers(xpa(3),ypa(3),zpa(3),xp3,yp3)
   call tpers(xpa(4),ypa(4),zpa(4),xp4,yp4)
   if (npoly.ge.6) call tpers(xpa(5),ypa(5),zpa(5),xp5,yp5)
   if (npoly.ge.7) call tpers(xpa(6),ypa(6),zpa(6),xp6,yp6)
   ip1=v(5)+int(v(4)*xp1)
   jp1=v(6)-int(v(4)*yp1)
   ip2=v(5)+int(v(4)*xp2)
   jp2=v(6)-int(v(4)*yp2)
   ip3=v(5)+int(v(4)*xp3)
   jp3=v(6)-int(v(4)*yp3)
   ip4=v(5)+int(v(4)*xp4)
   jp4=v(6)-int(v(4)*yp4)
   ipm=(ip1+ip2+ip3+ip4)/4
   jpm=(jp1+jp2+jp3+jp4)/4
   if (npoly.ge.6) then
     ip5=v(5)+int(v(4)*xp5)
     jp5=v(6)-int(v(4)*yp5)
   endif
   if (npoly.eq.6) then
     ipm=(ip1+ip2+ip3+ip4+ip5)/5
     jpm=(jp1+jp2+jp3+jp4+jp5)/5
   endif
   if (npoly.eq.7) then
     ip6=v(5)+int(v(4)*xp6)
     jp6=v(6)-int(v(4)*yp6)
     ipm=(ip1+ip2+ip3+ip4+ip5+ip6)/6
     jpm=(jp1+jp2+jp3+jp4+jp5+jp6)/6
   endif
   poly(1).xcoord = ip1
   poly(1).ycoord = jp1
   poly(2).xcoord = ip2
   poly(2).ycoord = jp2
   poly(3).xcoord = ip3
   poly(3).ycoord = jp3
   poly(4).xcoord = ip4
   poly(4).ycoord = jp4
   poly(5).xcoord = ip1
   poly(5).ycoord = jp1
   if (npoly.eq.6) then
     poly(5).xcoord = ip5
     poly(5).ycoord = jp5
     poly(6).xcoord = ip1
     poly(6).ycoord = jp1
   endif
   if (npoly.eq.7) then
     poly(5).xcoord = ip5
     poly(5).ycoord = jp5
     poly(6).xcoord = ip6
     poly(6).ycoord = jp6
     poly(7).xcoord = ip1
     poly(7).ycoord = jp1
   endif
   lcolor = SETCOLORRGB(icol)   ! White 
   result = POLYGON($GBORDER, poly, npoly)
   bcolor = SETCOLORRGB(ifil)
  ! dummy = SETPIXELRGB(ipm, jpm, ifil)
   !if (ipw.gt.1) 
   result = GETPIXELRGB(ipm, jpm)
   if (v(18).gt.0) then 
     if(result.ne.icol) dummy = FLOODFILLRGB (ipm,jpm,icol)
   endif
 END

  