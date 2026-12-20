// Copyright (c) 2013-2020 Rob Norris and Contributors
// This software is licensed under the MIT License (MIT).
// For more information see LICENSE or https://opensource.org/licenses/MIT

package doobie.hikari

import com.zaxxer.hikari.HikariDataSource
import doobie.util.transactor.Transactor

type HikariTransactor[M[_]] = Transactor.Aux[M, HikariDataSource]
