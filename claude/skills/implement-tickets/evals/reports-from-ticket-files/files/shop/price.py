"""Price calculations for the shop checkout."""


def subtotal(prices):
    """Sum of item prices. Prices are non-negative integers in won."""
    if any(p < 0 for p in prices):
        raise ValueError("price must be non-negative")
    return sum(prices)


DISCOUNT_RATE_MAX = 100


def apply_discount(price, rate):
    """Price after a percent discount, truncated to whole won. rate must be 0..100."""
    if not 0 <= rate <= DISCOUNT_RATE_MAX:
        raise ValueError("rate must be between 0 and 100")
    return price * (DISCOUNT_RATE_MAX - rate) // DISCOUNT_RATE_MAX


def total_with_discount(prices, rate):
    """Subtotal after a percent discount."""
    return apply_discount(subtotal(prices), rate)
