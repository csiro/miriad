/*!
 * \file integration.h
 * \brief The definition of the subscan and integration number structure
 * \author Jamie Stevens
 * \version 0.1
 * \copyright GPLv3
 * \date 2023-Jun-30 Initial revision
 */

#ifndef ASDMLIB_TYPES_INTEGRATION_H
#define ASDMLIB_TYPES_INTEGRATION_H

#include "include/types/times.h"

/*!
 * \brief The integration number structure
 */
typedef struct {
  /*!
   * \brief The execution block number
   */
  int execution_block;
  /*!
   * \brief The scan number
   */
  int scan;
  /*!
   * \brief The subscan number
   */
  int subscan;
  /*!
   * \brief The integration number
   */
  int integration;
  /*!
   * \brief The midpoint of the integration
   */
  ArrayTime midpoint;
  /*!
   * \brief The duration of the integration
   */
  Interval duration;
} asdmlib_integration;

#endif
