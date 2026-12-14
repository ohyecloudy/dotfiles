import unittest

from shop.price import subtotal


class SubtotalTest(unittest.TestCase):
    def test_sums_prices(self):
        self.assertEqual(subtotal([1000, 2500]), 3500)

    def test_rejects_negative(self):
        with self.assertRaises(ValueError):
            subtotal([-1])


if __name__ == "__main__":
    unittest.main()
