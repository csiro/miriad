/*!
 * \file correlatortype.h
 * \brief The definition of the CorrelatorType enumeration and strings
 * \author Jamie Stevens
 * \version 0.1
 * \copyright GPLv3
 * \date 2023-Jul-12 Initial revision
 */

#ifndef ASDMLIB_TYPES_CORRELATORTYPE_H
#define ASDMLIB_TYPES_CORRELATORTYPE_H

/*!
 * \brief The correlator type enumeration
 */
typedef enum {
  /*!
   * \brief Identifies a digital correlator of type FX
   */
  CORRELATORTYPE_FX = 0,
  /*!
   * \brief Identifies a digital correlator of type XF
   */
  CORRELATORTYPE_XF,
  /*!
   * \brief Identifies a correlator of type FXF
   */
  CORRELATORTYPE_FXF,
  /*!
   * \brief The count of correlator types
   */
  CORRELATORTYPE_COUNT
} CorrelatorType;

/*!
 * \brief The string array for the correlator types
 */
#define CORRELATORTYPE_STRINGS                                                 \
  { "FX", "XF", "FXF" }


#endif
