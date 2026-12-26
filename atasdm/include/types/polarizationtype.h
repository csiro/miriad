/*!
 * \file polarizationtype.h
 * \brief The definition of the PolarizationType enumeration and strings
 * \author Jamie Stevens
 * \version 0.1
 * \copyright GPLv3
 * \date 2023-Mar-17 Initial revision
 */

#ifndef ASDMLIB_TYPES_POLARIZATIONTYPE_H
#define ASDMLIB_TYPES_POLARIZATIONTYPE_H

/*!
 * \brief The polarization type enumeration
 */
typedef enum {
  /*!
   * \brief Right-handed Circular
   */
  POLARIZATIONTYPE_R = 0,
  /*!
   * \brief Left-handed Circular
   */
  POLARIZATIONTYPE_L,
  /*!
   * \brief X linear
   */
  POLARIZATIONTYPE_X,
  /*!
   * \brief Y linear
   */
  POLARIZATIONTYPE_Y,
  /*!
   * \brief The receptor responds to both polarizations
   */
  POLARIZATIONTYPE_BOTH,
  /*!
   * \brief The count of polarization types
   */
  POLARIZATIONTYPE_COUNT
} PolarizationType;

/*!
 * \brief The string array for the polarization types
 */
#define POLARIZATIONTYPE_STRINGS                                               \
  { "R", "L", "X", "Y", "BOTH" }


#endif
