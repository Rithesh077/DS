"""Single linear unit trained with the delta (LMS) rule, with a plot of the
weight trajectory during training."""

import matplotlib.pyplot as plt
import numpy as np


class SimplePredictor:
    def __init__(self, num_inputs, learning_rate=0.01, epochs=100, seed=0):
        self.num_inputs = num_inputs
        self.learning_rate = learning_rate
        self.epochs = epochs
        self.weights = np.random.default_rng(seed).random(num_inputs)

    def predict(self, inputs):
        return np.dot(inputs, self.weights)

    def train(self, training_inputs, training_outputs):
        """Update the weights after every example; return the weight history."""
        history = [self.weights.copy()]
        for _ in range(self.epochs):
            for x, target in zip(training_inputs, training_outputs, strict=True):
                error = target - self.predict(x)
                self.weights += self.learning_rate * error * x
                history.append(self.weights.copy())
        return np.array(history)


def plot_weight_history(history):
    plt.scatter(
        history[:, 0], history[:, 1], c="blue", alpha=0.5, label="during training"
    )
    plt.scatter(history[-1, 0], history[-1, 1], c="red", label="final")
    plt.xlabel("Weight 1")
    plt.ylabel("Weight 2")
    plt.title("Weight Evolution During Training")
    plt.legend()
    plt.show()


if __name__ == "__main__":
    # XOR is not linearly separable, so a single linear unit can't fit it;
    # swap in other targets to see the rule converge.
    training_inputs = np.array([[0, 0], [0, 1], [1, 0], [1, 1]])
    training_outputs = np.array([0, 1, 1, 0])

    model = SimplePredictor(num_inputs=2, learning_rate=0.1, epochs=10)
    history = model.train(training_inputs, training_outputs)
    print("final weights:", model.weights)
    plot_weight_history(history)

    print("Testing the model:")
    for x, target in zip(training_inputs, training_outputs, strict=True):
        print(
            f"Input: {x}, Predicted Output: {model.predict(x):.3f}, Actual Output: {target}"
        )
