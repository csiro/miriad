/*!
 * \file sbtype.h
 * \brief The definition of the SBType enumeration and strings
 * \author Jamie Stevens
 * \version 0.1
 * \copyright GPLv3
 * \date 2023-Mar-14 Initial revision
 */

#ifndef ASDMLIB_TYPES_SBTYPE_H
#define ASDMLIB_TYPES_SBTYPE_H

/*!
 * \brief The scheduling block type enumeration
 */
typedef enum {
  /*!
   * \brief Observatory mode scheduling block
   */
  SBTYPE_OBSERVATORY = 0,
  /*!
   * \brief Observer mode scheudling block
   */
  SBTYPE_OBSERVER,
  /*!
   * \brief Expert mode scheduling block
   */
  SBTYPE_EXPERT,
  /*!
   * \brief The count of scheduling block types
   */
  SBTYPE_COUNT
} SBType;

/*!
 * \brief The string array for the SBType enumeration
 */
#define SBTYPE_STRINGS                                                         \
  { "OBSERVATORY", "OBSERVER", "EXPERT" }


#endif
