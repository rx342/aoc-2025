import argparse

import cvxpy as cp
import numpy as np


def parse_line(line: str) -> tuple[list[list[int]], list[int]]:
    elements = line.rstrip().split()[1:]

    def parse(button: str) -> list[int]:
        button = button[1:][:-1]
        return list(map(int, button.split(",")))

    buttons = list(map(parse, elements[:-1]))
    joltage = parse(elements[-1])

    return (buttons, joltage)


def read_file(path: str) -> list[tuple[list[list[int]], list[int]]]:
    with open(path, "r") as f:
        lines = f.readlines()

    return [parse_line(line) for line in lines]


def solve(l_buttons: list[list[int]], joltage: list[int]) -> int:
    num_joltage = len(joltage)
    num_buttons = len(l_buttons)

    def init_matrix() -> np.ndarray:
        mat = np.zeros((num_buttons, num_joltage))
        for ind, buttons in enumerate(l_buttons):
            for button in buttons:
                mat[ind, button] += 1
        return mat

    def init_target() -> np.ndarray:
        return np.array(joltage)

    def init_x() -> cp.Variable:
        return cp.Variable(num_buttons, integer=True)

    x = init_x()
    mat = init_matrix()
    y = init_target()
    objective = cp.Minimize(cp.sum(x))
    constraints = [x >= 0, x @ mat == y]
    prob = cp.Problem(objective, constraints)
    result = prob.solve()

    return int(result)


def part2(machines: list[tuple[list[list[int]], list[int]]]) -> int:
    return sum(solve(buttons, joltage) for buttons, joltage in machines)


if __name__ == "__main__":
    parser = argparse.ArgumentParser()
    parser.add_argument("input", type=str, default=None, help="Input path")
    p_args = parser.parse_args()

    machines = read_file(p_args.input)
    result = part2(machines)
    print(f"Part 2: {result}")
