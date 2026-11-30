import numpy as np

BEADS = 40

# These are the standard multiplyers
FAN = 3.85
BIGSMALL = 1.95
ODDEVEN = 1.95
NIM = 2.9
KWOK = 1.95
SSH = 1.32


class Fantan:

    def __init__(self, beads = BEADS):
        self.beads = beads
        self.fan = FAN
        self.bigsmall = BIGSMALL
        self.oddeven = ODDEVEN
        self.nim = NIM
        self.kwok = KWOK
        self.ssh = SSH

    def play(self):
        draw = np.random.randint(0, self.beads)
        if draw%4 == 0:
            return Result(self, 4)
        return Result(self, draw%4)


class Result:
    """
    The outcome of one round, with the payout structure.

    Each bet returns the total amount paid back to the player, including
    the original stake. A loss returns 0.
    """

    NUMBERS = (1, 2, 3, 4)

    def __init__(self, game, number):
        self.game = game
        self.number = number

    def __repr__(self):
        return f"Result({self.number})"

    def _check_numbers(self, *numbers):
        if any(n not in self.NUMBERS for n in numbers):
            raise ValueError("numbers must be 1, 2, 3 or 4")
        if len(set(numbers)) != len(numbers):
            raise ValueError("numbers must all be different")

    def _payout(self, amount, won, multiplier):
        return amount * multiplier if won else 0

    def fan_bet(self, amount, number):
        # Wins on a single number
        self._check_numbers(number)
        return self._payout(amount, self.number == number, self.game.fan)

    def bigsmall_bet(self, amount, choice):
        # Small is 1 or 2, big is 3 or 4
        options = {"small": (1, 2), "big": (3, 4)}
        if choice not in options:
            raise ValueError("choice must be 'big' or 'small'")
        return self._payout(amount, self.number in options[choice], self.game.bigsmall)

    def oddeven_bet(self, amount, choice):
        # Odd is 1 or 3, even is 2 or 4
        options = {"odd": (1, 3), "even": (2, 4)}
        if choice not in options:
            raise ValueError("choice must be 'odd' or 'even'")
        return self._payout(amount, self.number in options[choice], self.game.oddeven)

    def nim_bet(self, amount, win, push):
        # Wins on one number, stake is returned on a second number
        self._check_numbers(win, push)
        if self.number == push:
            return amount
        return self._payout(amount, self.number == win, self.game.nim)

    def kwok_bet(self, amount, first, second):
        # Wins on either of two numbers
        self._check_numbers(first, second)
        return self._payout(amount, self.number in (first, second), self.game.kwok)

    def ssh_bet(self, amount, first, second, third):
        # Wins on any of three numbers
        self._check_numbers(first, second, third)
        return self._payout(amount, self.number in (first, second, third), self.game.ssh)
