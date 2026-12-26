/*!
 * \file datatypes.h
 * \brief Enumeration of the possible datatypes for the cross-correlation data
 * \author Jamie Stevens
 * \version 0.1
 * \copyright GPLv3
 * \date 2023-Jul-10 Initial revision
 */

#ifndef ASDMLIB_TYPES_DATATYPES_H
#define ASDMLIB_TYPES_DATATYPES_H

/*!
 * \brief The possible cross-correlation data types
 */
typedef enum {
  /*!
   * \brief Floating point data
   */
  CROSSDATATYPES_FLOAT = 0,
  /*!
   * \brief Scaled short integer
   */
  CROSSDATATYPES_SCALED_SHORT,
  /*!
   * \brief Scaled long integer
   */
  CROSSDATATYPES_SCALED_LONG,
  /*!
   * \brief The count of cross-correlation data types
   */
  CROSSDATATYPES_COUNT
} CrossDataTypes;

/*!
 * \brief The strings corresponding to each cross-correlation data type
 */
#define CROSSDATATYPES_STRINGS                                                 \
  { "FLOAT32_TYPE", "INT16_TYPE", "INT32_TYPE" }


#endif
