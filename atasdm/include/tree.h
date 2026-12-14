/*!
 * \file tree.h
 * \brief Code for a tree structure that we will use to determine the shape of
 *        binary objects
 * \author Jamie Stevens
 * \version 0.1
 * \copyright GPLv3
 * \date 2023-Jun-15 Initial revision
 */

#ifndef ASDMLIB_TREE_H
#define ASDMLIB_TREE_H

#include <stdarg.h>
#include "include/types.h"

/*!
 * \brief Type definition for the tree linked list structure
 */
typedef struct asdmlib_tree_node_s asdmlib_tree_node;

/*!
 * \brief Type definition for a routine that picks the correct child
 *        node given some parameters
 */
typedef asdmlib_tree_node (*asdmlib_tree_child_select)(asdmlib_tree_node*, ...);

/*!
 * \brief The tree linked list structure
 */
struct asdmlib_tree_node_s {
  /*!
   * \brief The parent of this node
   */
  asdmlib_tree_node *parent;
  /*!
   * \brief The level of this node (0 is root node with no parents)
   */
  int level;
  /*!
   * \brief The axis name for this node
   */
  AxisName axis_name;
  /*!
   * \brief A value for this node, usually used for nodes with no
   *        children
   */
  int node_value;
  /*!
   * \brief A flexible pointer than can be used to direct to any type
   *        of product
   */
  void *node_reference;
  
  /*!
   * \brief The number of children this node has
   */
  int num_children;
  /*!
   * \brief The links to our children
   */
  asdmlib_tree_node **children;
  /*!
   * \brief The key for each child
   *
   * For example, if this node was for the BAL+ANT axis, then there should
   * be two children branches, one for when the data is a cross-correlation,
   * and another for when the data is an autocorrelation. In this case,
   * the keys would align with the CorrelationMode enumeration.
   */
  int *children_keys;
  /*!
   * \brief The value of this node for each child branch
   *
   * For example, if this node was for the BAL+ANT axis, then there should
   * be two children branches, one for when the data is a cross-correlation,
   * and another for when the data is an autocorrelation. In this case,
   * for ATCA, the value for the cross-correlation branch would be 15, and
   * the value for the autocorrelation branch would be 6.
   */
  int *children_values;
  /*!
   * \brief The child selector routine for this node
   */
  asdmlib_tree_child_select child_select;
};

// The routines in tree.c.
asdmlib_tree_node *asdmlib_tree_node_allocate(int num_children,
                                              asdmlib_tree_node *parent);
void asdmlib_tree_node_reallocate(asdmlib_tree_node *node, int num_children);
void asdmlib_tree_node_free(asdmlib_tree_node *node);
void asdmlib_tree_free(asdmlib_tree_node *node);
asdmlib_tree_node *asdmlib_tree_find_node_axis(asdmlib_tree_node *node,
                                               AxisName axis_name, int *index);
void asdmlib_tree_add_axis(int *num_axes, AxisName **axes_array, AxisName axis);
int asdmlib_tree_size(asdmlib_tree_node *node, ComponentSizes component,
                      int *num_axes, AxisName **axes_order);
unsigned long long int asdmlib_tree_index(asdmlib_tree_node* node,
                                          ComponentSizes component,
                                          int num_axes, AxisName* axes_order,
                                          unsigned long int* index_val);
void asdmlib_tree_print(asdmlib_tree_node *node);
void axes_order_string(int num_axes, AxisName *axes_order, char *axes_str,
                       size_t axes_str_size);

#endif
