#!/bin/sh
echo "mkdir disks/$1"
mkdir disks/$1
echo 'printf "cp -c -s *: u:disks/$1" | ./cdm $1'
printf "cp -c -s *: u:disks/$1" | ./cdm $1
