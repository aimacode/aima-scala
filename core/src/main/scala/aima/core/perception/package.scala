package aima.core

/** Computer vision: the early image processing operators of section 24.2 (3rd edition; 25.2 in the 4th edition),
  * segmentation, and the pooling of regions of interest of object detection, after aima-python's perception.py.
  */
package object perception {

  /** A gray-scale image, as a vector of rows of pixel values. */
  type Image = Vector[Vector[Double]]
}
