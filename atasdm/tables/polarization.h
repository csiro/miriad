/*!
 * \file polarization.h
 * \brief Structure that describes a polarization set in a dataset
 * \author Jamie Stevens
 * \version 0.1
 * \copyright GPLv3
 * \date 2023-Mar-22 Initial revision
 */

#ifndef ASDMLIB_TABLE_POLARIZATION_H
#define ASDMLIB_TABLE_POLARIZATION_H

#include "include/types.h"

/*!
 * \brief Our type definition for the PolarizationTable structure
 */
typedef struct polarization_table_s PolarizationTable;

/*!
 * \brief Structure for the (A)SDM polarization table
 */
struct polarization_table_s {
  /*!
   * \brief The ID for the polarization set
   */
  PolarizationTag polarizationId;
  /*!
   * \brief The number of correlation products
   */
  int numCorr;
  /*!
   * \brief The type of correlation for each product
   *
   * This 1D array has length numCorr.
   */
  StokesParameter *corrType;
  /*!
   * \brief The type of polarization products required for each
   *        correlation product
   *
   * This 2D array has size numCorr x 2.
   */
  PolarizationType **corrProduct;
  /*!
   * \brief This is a linked list
   */
  PolarizationTable *next;
};

// Routines we have to deal with this table, in polarization.c.
PolarizationTable *new_PolarizationTable_row(PolarizationTable **head,
                                             int num_corr,
                                             StokesParameter *corr_type,
                                             PolarizationType **corr_product);
PolarizationTable *find_PolarizationTable_row(PolarizationTable **head,
                                              PolarizationTag id);
void free_PolarizationTable_row(PolarizationTable *row);
void free_PolarizationTable(PolarizationTable **head);
CorrelationMode polarization_entry_type(PolarizationTable *entry);

#endif
