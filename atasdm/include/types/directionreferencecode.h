/*!
 * \file directionreferencecode.h
 * \brief The definition of the DirectionReferenceCode enumeration and strings
 * \author Jamie Stevens
 * \version 0.1
 * \copyright GPLv3
 * \date 2023-Mar-14 Initial revision
 */

#ifndef ASDMLIB_TYPES_DIRECTIONREFERENCECODE_H
#define ASDMLIB_TYPES_DIRECTIONREFERENCECODE_H

/*!
 * \brief The direction reference code enumeration
 */
typedef enum {
  /*!
   * \brief Mean equator and equinox at J2000.0
   */
  DIRECTIONREFERENCECODE_J2000 = 0,
  /*!
   * \brief Mean equator and equinox at frame epoch
   */
  DIRECTIONREFERENCECODE_JMEAN,
  /*!
   * \brief True equator and equinox at frame epoch
   */
  DIRECTIONREFERENCECODE_JTRUE,
  /*!
   * \brief Apparent geocentric position
   */
  DIRECTIONREFERENCECODE_APP,
  /*!
   * \brief Mean epoch and ecliptic at B1950.0
   */
  DIRECTIONREFERENCECODE_B1950,
  /*!
   * \brief Mean epoch and ecliptic at B1950.0, specific to VLA
   */
  DIRECTIONREFERENCECODE_B1950_VLA,
  /*!
   * \brief Mean equator and equinox at frame epoch, B1950
   */
  DIRECTIONREFERENCECODE_BMEAN,
  /*!
   * \brief True equator and equinox at frame epoch, B1950
   */
  DIRECTIONREFERENCECODE_BTRUE,
  /*!
   * \brief Galactic coordinates
   */
  DIRECTIONREFERENCECODE_GALACTIC,
  /*!
   * \brief Topocentric HA and declination
   */
  DIRECTIONREFERENCECODE_HADEC,
  /*!
   * \brief Topocentric Azimuth and Elevation (N through E)
   */
  DIRECTIONREFERENCECODE_AZELSW,
  /*!
   * \brief Geocentric Azimuth and Elevation (N through E)
   */
  DIRECTIONREFERENCECODE_AZELSWGEO,
  /*!
   * \brief Equivalent definition for topocentric Azimuth and Elevation (N
   *        through E)
   */
  DIRECTIONREFERENCECODE_AZELNE,
  /*!
   * \brief Equivalent definition for Geocentric Azimuth and Elevation (N
   *        through E)
   */
  DIRECTIONREFERENCECODE_AZELNEGEO,
  /*!
   * \brief Geocentric natural frame
   */
  DIRECTIONREFERENCECODE_JNAT,
  /*!
   * \brief Ecliptic for J2000.0 equator, equinox
   */
  DIRECTIONREFERENCECODE_ECLIPTIC,
  /*!
   * \brief Ecliptic for mean equator of date
   */
  DIRECTIONREFERENCECODE_MECLIPTIC,
  /*!
   * \brief Ecliptic for true equator of date
   */
  DIRECTIONREFERENCECODE_TECLIPTIC,
  /*!
   * \brief Supergalactic coordinates
   */
  DIRECTIONREFERENCECODE_SUPERGAL,
  /*!
   * \brief Coordinates wrt ITRF Earth frame
   */
  DIRECTIONREFERENCECODE_ITRF,
  /*!
   * \brief Apparent topocentric position
   */
  DIRECTIONREFERENCECODE_TOPO,
  /*!
   * \brief International Celestial Reference System coordinates
   */
  DIRECTIONREFERENCECODE_ICRS,
  /*!
   * \brief Coordinates for Mercury from JPL DE table
   */
  DIRECTIONREFERENCECODE_MERCURY,
  /*!
   * \brief Coordinates for Venus from JPL DE table
   */
  DIRECTIONREFERENCECODE_VENUS,
  /*!
   * \brief Coordinates for Mars from JPL DE table
   */
  DIRECTIONREFERENCECODE_MARS,
  /*!
   * \brief Coordinates for Jupiter from JPL DE table
   */
  DIRECTIONREFERENCECODE_JUPITER,
  /*!
   * \brief Coordinates for Saturn from JPL DE table
   */
  DIRECTIONREFERENCECODE_SATURN,
  /*!
   * \brief Coordinates for Uranus from JPL DE table
   */
  DIRECTIONREFERENCECODE_URANUS,
  /*!
   * \brief Coordinates for Neptune from JPL DE table
   */
  DIRECTIONREFERENCECODE_NEPTUNE,
  /*!
   * \brief Coordinates for Pluto from JPL DE table
   */
  DIRECTIONREFERENCECODE_PLUTO,
  /*!
   * \brief Coordinates for Sol from JPL DE table
   */
  DIRECTIONREFERENCECODE_SUN,
  /*!
   * \brief Coordinates for Earth's Moon from JPL DE table
   */
  DIRECTIONREFERENCECODE_MOON,
  /*!
   * \brief The count of direction reference codes
   */
  DIRECTIONREFERENCECODE_COUNT
} DirectionReferenceCode;

/*!
 * \brief The string array for the direction reference codes
 */
#define DIRECTIONREFERENCECODE_STRINGS                                         \
  {                                                                            \
    "J2000", "JMEAN", "JTRUE", "APP", "B1950", "B1950_VLA", "BMEAN", "BTRUE",  \
        "GALACTIC", "HADEC", "AZELSW", "AZELSWGEO", "AZELNE", "AZELNEGEO",     \
        "JNAT", "ECLIPTIC", "MECLIPTIC", "TECLIPTIC", "SUPERGAL", "ITRF",      \
        "TOPO", "ICRS", "MERCURY", "VENUS", "MARS", "JUPITER", "SATURN",       \
        "URANUS", "NEPTUNE", "PLUTO", "SUN", "MOON"                            \
  }

#endif
