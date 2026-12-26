/*!
 * \file antennatype.h
 * \brief The definition of the AntennaType enumeration and strings
 * \author Jamie Stevens
 * \version 0.1
 * \copyright GPLv3
 * \date 2023-Mar-14 Initial revision
 */

#ifndef ASDMLIB_TYPES_ANTENNATYPE_H
#define ASDMLIB_TYPES_ANTENNATYPE_H

/*!
 * \brief The different types of antenna
 */
typedef enum {
  /*!
   * \brief Ground-based antenna
   */
  ANTENNATYPE_GROUND_BASED = 0,
  /*!
   * \brief Antenna in a spacecraft
   */
  ANTENNATYPE_SPACE_BASED,
  /*!
   * \brief Space-tracking station antenna
   */
  ANTENNATYPE_TRACKING_STN,
  /*!
   * \brief The count of antenna types
   */
  ANTENNATYPE_COUNT
} AntennaType;

/*!
 * \brief The string array for the AntennaType enumeration
 */
#define ANTENNATYPE_STRINGS                                                    \
  { "GROUND_BASED", "SPACE_BASED", "TRACKING_STN" }

#endif
