--[[
ElfScript Brigade

Advent Of Code 2026 Day 03
Lua Solution

Day 3: Foggy Forest

https://adventofcode.com/2026/day/3
]]

package.path = "/home/john/code/fireplace/esb_fireplace-lua/src/?.lua;" .. package.path
local fireplace = require("fireplace")

-- 🎅🎄❄️☃️🎁🦌
-- Bright Christmas lights HERE

local TREE = "#"

local function solve_pt1(input_data, args)
	local trees = ParseTrees(input_data)
	return CountSquares(trees)
end

local function solve_pt2(input_data, args)
	local trees = ParseTrees(input_data)
	return CountSquaresRotated(trees)
end

function ParseTrees(input)
	local positions = {}
	local i = 1
	for line in string.gmatch(input, "[^\n]+") do
		positions[i] = {}
		for j = 1, #line do
			positions[i][j] = line:sub(j, j)
		end
		i = i + 1
	end
	return positions
end

function CountSquares(trees)
	local acc = 0
	for i, line in pairs(trees) do
		for j, cell in pairs(line) do
			if cell == TREE then
				acc = acc + CountSquaresAtCell(trees, i, j)
			end
		end
	end
	return acc
end

function CountSquaresRotated(trees)
	local N = #trees
	local pts = {}

	for r = 1, N do
		for c = 1, N do
			if trees[r][c] == "#" then
				pts[#pts + 1] = { r, c }
			end
		end
	end

	local acc = 0
	for i = 1, #pts do
		local r1, c1 = pts[i][1], pts[i][2]
		for j = 1, #pts do
			if i ~= j then
				local r2, c2 = pts[j][1], pts[j][2]
				local dr = r2 - r1
				local dc = c2 - c1

				local r3, c3 = r2 - dc, c2 + dr
				local r4, c4 = r1 - dc, c1 + dr

				local row3 = trees[r3]
				local row4 = trees[r4]
				if row3 ~= nil and row4 ~= nil then
					if row3[c3] == TREE and row4[c4] == TREE then
						acc = acc + 1
					end
				end
			end
		end
	end

	return acc // 4
end

function CountSquaresAtCell(trees, row_idx, col_idx)
	local rows = {}
	for i = row_idx + 1, #trees do
		if trees[i][col_idx] == TREE then
			table.insert(rows, i)
		end
	end

	local cols = {}
	for j = col_idx + 1, #trees[row_idx] do
		if trees[row_idx][j] == TREE then
			table.insert(cols, j)
		end
	end

	local acc = 0
	for i = 1, #rows do
		for j = 1, #cols do
			if rows[i] - row_idx == cols[j] - col_idx and trees[rows[i]][cols[j]] == TREE then
				acc = acc + 1
			end
		end
	end

	return acc
end

fireplace.v1_run(solve_pt1, solve_pt2)
