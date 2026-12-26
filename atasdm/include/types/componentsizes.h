/*!
 * \file componentsizes.h
 * \brief The enumeration of the size magic numbers, used to specify what type
 *        of size to calculate
 * \author Jamie Stevens
 * \version 0.1
 * \copyright GPLv3
 * \date 2023-Jul-10 Initial revision
 */

#ifndef ASDMLIB_TYPES_COMPONENTSIZES_H
#define ASDMLIB_TYPES_COMPONENTSIZES_H

/*!
 * \brief The sizes enumeration
 */
typedef enum {
  /*!
   * \brief Calculate the size of the flags component
   */
  COMPONENTSIZES_FLAGS = 0,
  /*!
   * \brief Calculate the size of the actual times component
   */
  COMPONENTSIZES_ACTUAL_TIMES,
  /*!
   * \brief Calculate the size of the actual durations component
   */
  COMPONENTSIZES_ACTUAL_DURATIONS,
  /*!
   * \brief Calculate the size of the zero lags component
   */
  COMPONENTSIZES_ZERO_LAGS,
  /*!
   * \brief Calculate the size of the cross data component
   */
  COMPONENTSIZES_CROSS_DATA,
  /*!
   * \brief Calculate the size of the auto data component
   */
  COMPONENTSIZES_AUTO_DATA,
  /*!
   * \brief The number of different components
   */
  COMPONENTSIZES_COUNT
} ComponentSizes;

#endif
