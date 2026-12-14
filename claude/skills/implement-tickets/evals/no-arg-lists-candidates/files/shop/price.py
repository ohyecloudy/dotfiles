"""Price calculations for the shop checkout."""


def subtotal(prices):
    """Sum of item prices. Prices are non-negative integers in won."""
    if any(p < 0 for p in prices):
        raise ValueError("price must be non-negative")
    return sum(prices)
