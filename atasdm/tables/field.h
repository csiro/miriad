/*!
 * \file field.h
 * \brief Structure that describes a field
 * \author Jamie Stevens
 * \version 0.1
 * \copyright GPLv3
 * \date 2023-Apr-4 Initial revision
 */

#ifndef ASDMLIB_TABLE_FIELD_H
#define ASDMLIB_TABLE_FIELD_H

#include "include/types.h"

/*!
 * \brief Our type definition for the FieldTable structure
 */
typedef struct field_table_s FieldTable;

/*!
 * \brief Structure for the (A)SDM Field table
 */
struct field_table_s {
  /*!
   * \brief The ID tag for this field entry
   */
  FieldTag fieldId;
  /*!
   * \brief The name of the field
   */
  char fieldName[TAG_LENGTH];
  /*!
   * \brief The number of coefficients used for polynomial expansion of
   *        the tracked directions
   */
  int numPoly;
  /*!
   * \brief The delay tracking direction
   *
   * This 2D array has size numPoly * 2.
   */
  double **delayDir;
  /*!
   * \brief The phase tracking direction
   *
   * This 2D array has size numPoly * 2.
   */
  double **phaseDir;
  /*!
   * \brief The reference direction
   *
   * This 2D array has size numPoly * 2.
   */
  double **referenceDir;
  /*!
   * \brief The time used as the origin for the polynomials
   */
  ArrayTime time;
  /*!
   * \brief The function of the field
   */
  char code[TAG_LENGTH];
  /*!
   * \brief The direction reference code for this field
   */
  DirectionReferenceCode directionCode;
  /*!
   * \brief The direction reference equinox for this field
   */
  ArrayTime directionEquinox;
  /*!
   * \brief The source being observed in this field
   */
  int sourceId;
  /*!
   * \brief This is a linked list
   */
  FieldTable *next;
};

// Routines we have to deal with this table, in field.c.
FieldTable *new_FieldTable_row(FieldTable **head, char *field_name,
                               char *field_code, int num_poly,
                               double **delay_dir, double **phase_dir,
                               double **reference_dir,
                               DirectionReferenceCode direction_code,
                               ArrayTime direction_equinox, ArrayTime time,
                               int source_id);
FieldTable* find_FieldTable_row_byName(FieldTable** head, const char* name);
void free_FieldTable_row(FieldTable *row);
void free_FieldTable(FieldTable **head);

#endif
