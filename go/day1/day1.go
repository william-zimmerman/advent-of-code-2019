package main

import (
	"fmt"
	"os"
	"strconv"
	"strings"

	"github.com/samber/lo"
)

func main() {
	fmt.Println("Hello world from day1!")
	bytes, error := os.ReadFile("day1.txt")

	if error != nil {
		fmt.Print(error)
		return
	}

	lines := lines(string(bytes))
	fmt.Println("Just read", lines)

	ints, error := stringListToIntList(lines)

	if error != nil {
		fmt.Print(error)
		return
	}

	individualFuelRequirements := lo.Map(ints, recursivelyCalculateFuelRequirement)

	totalFuelRequirements := lo.Reduce(individualFuelRequirements, summingAccumulator, 0)

	fmt.Print(totalFuelRequirements)
}

func lines(input string) []string {
	lines := strings.Split(input, "\n")

	if len(lines) > 0 && lines[len(lines)-1] == "" {
		return lines[:len(lines)-1]
	} else {
		return lines
	}
}

func stringListToIntList(strings []string) ([]int, error) {

	var ints []int

	for _, string := range strings {
		int, error := strconv.Atoi(string)
		if error == nil {
			ints = append(ints, int)
		} else {
			return nil, error
		}
	}

	return ints, nil
}

func calculateFuelRequirement(mass int, _ int) int {
	return (mass / 3) - 2
}

func recursivelyCalculateFuelRequirement(mass int, _ int) int {
	fuelRequirement := calculateFuelRequirement(mass, 0)
	if fuelRequirement > 0 {
		return fuelRequirement + recursivelyCalculateFuelRequirement(fuelRequirement, 0)
	} else {
		return 0
	}
}

func summingAccumulator(runningSum int, value int, _ int) int {
	return runningSum + value
}
