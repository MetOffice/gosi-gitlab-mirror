MODULE zenith_gspc
   !!======================================================================
   !! Solar zenith angle from NOAA General Solar Position Calculations
   !!======================================================================
   USE dom_oce, ONLY : wp, jpi, jpj, gphit, glamt, nsec_year, nyear_len
   USE phycst , ONLY : rpi, rad, rday
   USE iom

   IMPLICIT NONE
   PRIVATE

   PUBLIC :: gen_cos_zenith_angle
   REAL(wp), PUBLIC, ALLOCATABLE, DIMENSION(:,:) :: cos_zenith   !: cosine at ocean T-points

   !!----------------------------------------------------------------------
   !! NEMO/OCE 5.0, NEMO Consortium (2024)
   !! Software governed by the CeCILL license (see ./LICENSE)
   !!----------------------------------------------------------------------
CONTAINS

   SUBROUTINE gen_cos_zenith_angle
      !!-------------------------------------------------------------------
      !! ** Purpose : Compute the solar zenith cosine over the local 2D grid,
      !!              including halos, at the middle of the model timestep.
      !! ** Method  : NOAA fractional-year declination and equation of time.
      !!              Use the model calendar (including fixed-length years).
      !!-------------------------------------------------------------------
      INTEGER  :: ji, jj, days_in_year
      REAL(wp) :: seconds_since_year_start, utc_hour, gamma, decl, eqtime
      REAL(wp) :: tst, hour_angle, lat_rad
      !!-------------------------------------------------------------------
      IF( .NOT. ALLOCATED(cos_zenith) )   ALLOCATE( cos_zenith(jpi,jpj) )

      seconds_since_year_start = REAL( nsec_year, wp )
      days_in_year = nyear_len(1)
      utc_hour = MODULO( seconds_since_year_start, rday ) / 3600._wp
      gamma = 2._wp * rpi * ( seconds_since_year_start / rday ) / REAL( days_in_year, wp )

      decl = 0.006918_wp                                      &
         & - 0.399912_wp * COS( gamma )                       &
         & + 0.070257_wp * SIN( gamma )                       &
         & - 0.006758_wp * COS( 2._wp * gamma )                &
         & + 0.000907_wp * SIN( 2._wp * gamma )                &
         & - 0.002697_wp * COS( 3._wp * gamma )                &
         & + 0.001480_wp * SIN( 3._wp * gamma )

      eqtime = 229.18_wp * ( 0.000075_wp                       &
         &                + 0.001868_wp * COS( gamma )        &
         &                - 0.032077_wp * SIN( gamma )        &
         &                - 0.014615_wp * COS( 2._wp * gamma ) &
         &                - 0.040849_wp * SIN( 2._wp * gamma ) )

      DO jj = 1, jpj
         DO ji = 1, jpi
            tst = MODULO( utc_hour * 60._wp + 4._wp * glamt(ji,jj) + eqtime, 1440._wp )
            hour_angle = rad * ( tst / 4._wp - 180._wp )
            lat_rad = rad * gphit(ji,jj)
            cos_zenith(ji,jj) = SIN( lat_rad ) * SIN( decl ) &
               &             + COS( lat_rad ) * COS( decl ) * COS( hour_angle )
            cos_zenith(ji,jj) = MAX( -1._wp, MIN( 1._wp, cos_zenith(ji,jj) ) )
         END DO
      END DO

      CALL iom_put( 'cos_zenith', cos_zenith )
   END SUBROUTINE gen_cos_zenith_angle

END MODULE zenith_gspc
