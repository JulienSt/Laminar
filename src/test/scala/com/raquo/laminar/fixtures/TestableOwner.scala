package com.raquo.laminar.fixtures

import com.raquo.airstream.ownership.Owner

// @TODO[Elegance] This duplicates a fixture defined in Airstream
class TestableOwner extends Owner {

  override def killSubscriptions(): Unit = {
    super.killSubscriptions()
  }
}
